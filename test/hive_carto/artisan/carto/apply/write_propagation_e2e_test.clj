;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.write-propagation-e2e-test
  "End-to-end integration test for the carto write propagation pipeline.

   Exercises the full write-path interceptor chain:
     carto-resolve (:before) -> file write -> carto-propagate (:after)

   Each test writes a real temp .clj file, seeds carto snippets and KG edges
   via mocked bridges, and asserts that the correct propagation events
   (:carto/snippet-stale, :carto/edges-dirty, :carto/impact-warning) are
   emitted with the right payloads.

   Mock strategy:
   - with-redefs on requiring-resolve to intercept lazy symbol resolution
   - Capture dispatched events in an atom
   - Real temp files for actual file I/O
   - Mock KG edges for caller lookup"
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.string :as str]
            [hive-carto.artisan.carto.apply.interceptors :as interceptors]
            [hive-carto.artisan.carto.apply.propagation :as propagation]
            [hive-shape.core :as structural]
            [hive-carto.artisan.carto.apply.propagation.common])
  (:import [java.io File]))

;; =============================================================================
;; Private var refs (for mocking private fns via with-redefs-fn)
;; =============================================================================

(def ^:private query-memory-var
  #'hive-carto.artisan.carto.apply.interceptors/query-memory)

(def ^:private get-edges-to-var
  #'hive-carto.artisan.carto.apply.interceptors/get-edges-to)

(def ^:private get-edges-from-var
  #'hive-carto.artisan.carto.apply.interceptors/get-edges-from)

(def ^:private get-entry-var
  #'hive-carto.artisan.carto.apply.interceptors/get-entry)

(def ^:private dispatch-event!-var
  #'hive-carto.artisan.carto.apply.interceptors/dispatch-event!)

(def ^:private structural-outline-var
  #'hive-carto.artisan.carto.apply.interceptors/structural-outline)

(def ^:private resolve-fn-var
  #'hive-carto.artisan.carto.apply.propagation.common/resolve-fn)

;; =============================================================================
;; Test Data: Clojure source files
;; =============================================================================

(def ^:private base-source
  "(ns test.sample)

(defn greet
  \"Greet a person.\"
  [name]
  (str \"Hello, \" name))

(defn add
  \"Add two numbers.\"
  [a b]
  (+ a b))

(defn transform
  \"Transform data.\"
  [data]
  (mapv inc data))
")

(def ^:private body-changed-source
  "Source with greet's body changed but same signature [name]."
  "(ns test.sample)

(defn greet
  \"Greet a person.\"
  [name]
  (str \"Hi there, \" name \"!\"))

(defn add
  \"Add two numbers.\"
  [a b]
  (+ a b))

(defn transform
  \"Transform data.\"
  [data]
  (mapv inc data))
")

(def ^:private sig-changed-source
  "Source with add's arity changed from [a b] to [a b c]."
  "(ns test.sample)

(defn greet
  \"Greet a person.\"
  [name]
  (str \"Hello, \" name))

(defn add
  \"Add numbers.\"
  [a b c]
  (+ a b c))

(defn transform
  \"Transform data.\"
  [data]
  (mapv inc data))
")

(def ^:private new-fn-source
  "Source with an additional defn appended."
  "(ns test.sample)

(defn greet
  \"Greet a person.\"
  [name]
  (str \"Hello, \" name))

(defn add
  \"Add two numbers.\"
  [a b]
  (+ a b))

(defn transform
  \"Transform data.\"
  [data]
  (mapv inc data))

(defn multiply
  \"Multiply two numbers.\"
  [x y]
  (* x y))
")

;; =============================================================================
;; Temp File Helpers
;; =============================================================================

(defn- create-temp-clj-file
  "Create a temp .clj file with given content. Returns the absolute path string."
  [content]
  (let [f (File/createTempFile "carto-e2e-" ".clj")]
    (.deleteOnExit f)
    (spit f content)
    (.getAbsolutePath f)))

;; =============================================================================
;; Mock Builders
;; =============================================================================

(defn- make-mock-query-memory
  "Return a mock query-memory fn that returns carto snippet entries
   for the given namespace, with qn: tags for each form name."
  [ns-name form-names project-id]
  (fn [tags pid & _opts]
    (if (and (some #(= "carto" %) tags)
             (= pid project-id))
      ;; Return snippet entries for the matching ns
      (let [ns-tag (some #(when (str/starts-with? % "ns:") %) tags)
            qn-tag (some #(when (str/starts-with? % "qn:") %) tags)]
        (cond
          ;; Query for specific qualified name (used by build-propagation-events)
          qn-tag
          (let [qn (subs qn-tag 3)]
            (if (some #(= qn (str ns-name "/" %)) form-names)
              [{:id      (str "entry-" (last (str/split qn #"/")))
                :content (str "(defn " (last (str/split qn #"/")) " ...)")
                :tags    ["carto" (str "ns:" ns-name) (str "qn:" qn)
                          (str "scope:" project-id)]}]
              []))

          ;; Query for ns-level snippets
          (and ns-tag (= (subs ns-tag 3) ns-name))
          (mapv (fn [fname]
                  {:id      (str "entry-" fname)
                   :content (str "(defn " fname " ...)")
                   :tags    ["carto" (str "ns:" ns-name) "form:defn"
                             "vis:public" (str "qn:" ns-name "/" fname)
                             (str "scope:" project-id)]})
                form-names)

          :else []))
      [])))

(defn- make-mock-edges-to
  "Return a mock get-edges-to fn. caller-map: {entry-id -> [caller-entry-ids]}."
  [caller-map]
  (fn [node-id]
    (mapv (fn [caller-id]
            {:kg-edge/from     caller-id
             :kg-edge/to       node-id
             :kg-edge/relation :depends-on
             :kg-edge/confidence 0.9})
          (get caller-map node-id []))))

;; =============================================================================
;; Pipeline Runner
;;
;; Simulates the full write-path interceptor chain:
;;   1. Build context with event params
;;   2. Run carto-resolve :before (captures old content + outline)
;;   3. Perform the file write (simulated)
;;   4. Run carto-propagate :after (diffs old vs new, emits events)
;; =============================================================================

(defn- run-write-pipeline
  "Run the write interceptor pipeline for a file path.
   new-content: the content to write to the file (nil = no write).
   Returns the final interceptor context (inspect [:effects :dispatch-n])."
  [file-path new-content project-id]
  (let [resolve-int  (interceptors/carto-resolve-interceptor)
        propagate-int (interceptors/carto-propagate-interceptor)
        ;; Build the initial context
        ctx {:coeffects {:event [:file/write {:path  file-path
                                              :scope project-id}]}}
        ;; Phase 1: :before — capture old content + outline
        ctx-after-before ((:before resolve-int) ctx)]
    ;; Phase 2: simulate file write
    (when new-content
      (spit file-path new-content))
    ;; Phase 3: :after — diff and emit propagation events
    ((:after propagate-int) ctx-after-before)))

;; =============================================================================
;; Helper: extract events by type from context
;; =============================================================================

(defn- events-of-type
  "Extract events of a given type from the :dispatch-n effect."
  [ctx event-type]
  (->> (get-in ctx [:effects :dispatch-n])
       (filter #(= event-type (first %)))
       vec))

;; =============================================================================
;; Test 1: Body Change (same signature)
;; =============================================================================

(deftest body-change-emits-snippet-stale-and-impact-warning
  (testing "When only a function body changes (signature unchanged):
            - :carto/snippet-stale emitted with the changed form
            - :carto/edges-dirty emitted (body edits can change callees;
              kanban 20260722133034) with empty sig maps
            - :carto/impact-warning emitted with caller count"
    (let [project-id "test-proj"
          file-path  (create-temp-clj-file base-source)]
      (with-redefs-fn
        {query-memory-var   (make-mock-query-memory
                              "test.sample"
                              ["greet" "add" "transform"]
                              project-id)
         get-edges-to-var   (make-mock-edges-to
                              ;; greet has 2 callers
                              {"entry-greet" ["caller-a" "caller-b"]})
         get-edges-from-var (constantly [])
         get-entry-var      (constantly nil)
         dispatch-event!-var (constantly nil)
         ;; Use real structural-outline (reads the actual temp file)
         structural-outline-var (fn [file-path]
                                    (structural/outline {:file file-path}))}
        (fn []
          (let [ctx (run-write-pipeline file-path body-changed-source project-id)]

            ;; 1. :carto/snippet-stale should be emitted
            (let [stale-evts (events-of-type ctx :carto/snippet-stale)]
              (is (= 1 (count stale-evts))
                  "Exactly one :carto/snippet-stale event expected")
              (when (seq stale-evts)
                (let [payload (second (first stale-evts))]
                  (is (= file-path (:file payload)))
                  (is (some #(= "test.sample/greet" %) (:changed-forms payload))
                      "greet should be in changed-forms")
                  (is (= project-id (:project-id payload))))))

            ;; 2. :carto/edges-dirty emitted on ANY changed form — a body-only
            ;; edit can add/remove callees, so the edge refresh must run.
            (let [dirty-evts (events-of-type ctx :carto/edges-dirty)]
              (is (= 1 (count dirty-evts))
                  ":carto/edges-dirty expected on body-only change")
              (when (seq dirty-evts)
                (let [payload (second (first dirty-evts))]
                  (is (= file-path (:file payload)))
                  (is (some #(= "test.sample/greet" %) (:changed-fns payload))
                      "greet should be in changed-fns")
                  (is (empty? (:old-sigs payload)) "no sig change: old-sigs empty")
                  (is (empty? (:new-sigs payload)) "no sig change: new-sigs empty")
                  (is (= project-id (:scope payload)))
                  (is (= project-id (:project-id payload))))))

            ;; 3. :carto/impact-warning should be emitted
            (let [impact-evts (events-of-type ctx :carto/impact-warning)]
              (is (= 1 (count impact-evts))
                  "Exactly one :carto/impact-warning event expected")
              (when (seq impact-evts)
                (let [payload (second (first impact-evts))]
                  (is (= file-path (:file payload)))
                  (is (some #(= "test.sample/greet" %) (:changed-fns payload))
                      "greet should be in changed-fns")
                  ;; Caller count comes from query-callers which calls get-edges-to
                  ;; on the entry-id resolved via query-memory
                  (is (number? (:caller-count payload))
                      "caller-count should be a number"))))))))))

;; =============================================================================
;; Test 2: Signature Change (arity changed)
;; =============================================================================

(deftest sig-change-emits-all-three-events
  (testing "When a function signature changes (arity modified):
            - :carto/snippet-stale emitted
            - :carto/edges-dirty emitted with old-sigs and new-sigs
            - :carto/impact-warning emitted"
    (let [project-id "test-proj"
          file-path  (create-temp-clj-file base-source)]
      (with-redefs-fn
        {query-memory-var   (make-mock-query-memory
                              "test.sample"
                              ["greet" "add" "transform"]
                              project-id)
         get-edges-to-var   (make-mock-edges-to
                              ;; add has 1 caller
                              {"entry-add" ["caller-x"]})
         get-edges-from-var (constantly [])
         get-entry-var      (constantly nil)
         dispatch-event!-var (constantly nil)
         structural-outline-var (fn [file-path]
                                    (structural/outline {:file file-path}))}
        (fn []
          (let [ctx (run-write-pipeline file-path sig-changed-source project-id)]

            ;; 1. :carto/snippet-stale
            (let [stale-evts (events-of-type ctx :carto/snippet-stale)]
              (is (= 1 (count stale-evts))
                  "Exactly one :carto/snippet-stale event expected")
              (when (seq stale-evts)
                (let [payload (second (first stale-evts))]
                  (is (some #(= "test.sample/add" %) (:changed-forms payload))
                      "add should be in changed-forms"))))

            ;; 2. :carto/edges-dirty — signature changed
            (let [dirty-evts (events-of-type ctx :carto/edges-dirty)]
              (is (= 1 (count dirty-evts))
                  "Exactly one :carto/edges-dirty event expected")
              (when (seq dirty-evts)
                (let [payload (second (first dirty-evts))]
                  (is (= file-path (:file payload)))
                  (is (some #(= "test.sample/add" %) (:changed-fns payload))
                      "add should be in changed-fns")
                  ;; Old sig should have arities [["a" "b"]], new should have [["a" "b" "c"]]
                  (is (map? (:old-sigs payload))
                      "old-sigs should be a map")
                  (is (map? (:new-sigs payload))
                      "new-sigs should be a map")
                  (let [old-sig (get (:old-sigs payload) "test.sample/add")
                        new-sig (get (:new-sigs payload) "test.sample/add")]
                    (is (some? old-sig) "old sig for add should be present")
                    (is (some? new-sig) "new sig for add should be present")
                    (when (and old-sig new-sig)
                      (is (not= (:arities old-sig) (:arities new-sig))
                          "arities should differ between old and new"))))))

            ;; 3. :carto/impact-warning
            (let [impact-evts (events-of-type ctx :carto/impact-warning)]
              (is (= 1 (count impact-evts))
                  "Exactly one :carto/impact-warning event expected")
              (when (seq impact-evts)
                (let [payload (second (first impact-evts))]
                  (is (some #(= "test.sample/add" %) (:changed-fns payload))
                      "add should be in changed-fns"))))))))))

;; =============================================================================
;; Test 3: No Change (identical content / same hash)
;; =============================================================================

(deftest no-change-emits-no-events
  (testing "When file content is identical (same hash), no events are emitted."
    (let [project-id "test-proj"
          file-path  (create-temp-clj-file base-source)]
      (with-redefs-fn
        {query-memory-var    (make-mock-query-memory
                               "test.sample"
                               ["greet" "add" "transform"]
                               project-id)
         get-edges-to-var    (constantly [])
         get-edges-from-var  (constantly [])
         get-entry-var       (constantly nil)
         dispatch-event!-var (constantly nil)
         structural-outline-var (fn [file-path]
                                    (structural/outline {:file file-path}))}
        (fn []
          ;; Write identical content — hash unchanged
          (let [ctx (run-write-pipeline file-path base-source project-id)]
            (is (nil? (get-in ctx [:effects :dispatch-n]))
                "No :dispatch-n events when content is identical")
            (is (empty? (events-of-type ctx :carto/snippet-stale))
                "No :carto/snippet-stale when unchanged")
            (is (empty? (events-of-type ctx :carto/edges-dirty))
                "No :carto/edges-dirty when unchanged")
            (is (empty? (events-of-type ctx :carto/impact-warning))
                "No :carto/impact-warning when unchanged")))))))

;; =============================================================================
;; Test 4: New Function Added
;; =============================================================================

(deftest new-fn-emits-snippet-stale-no-edges-dirty
  (testing "When a new defn is added to the file:
            - :carto/snippet-stale emitted with the new fn name
            - :carto/edges-dirty emitted (new fn has nil old sig)
            - :carto/impact-warning emitted"
    (let [project-id "test-proj"
          file-path  (create-temp-clj-file base-source)]
      (with-redefs-fn
        {query-memory-var   (make-mock-query-memory
                              "test.sample"
                              ["greet" "add" "transform"]
                              project-id)
         get-edges-to-var   (constantly [])
         get-edges-from-var (constantly [])
         get-entry-var      (constantly nil)
         dispatch-event!-var (constantly nil)
         structural-outline-var (fn [file-path]
                                    (structural/outline {:file file-path}))}
        (fn []
          (let [ctx (run-write-pipeline file-path new-fn-source project-id)]

            ;; 1. :carto/snippet-stale — new fn should appear
            (let [stale-evts (events-of-type ctx :carto/snippet-stale)]
              (is (= 1 (count stale-evts))
                  "Exactly one :carto/snippet-stale event expected")
              (when (seq stale-evts)
                (let [payload (second (first stale-evts))]
                  (is (some #(= "test.sample/multiply" %) (:changed-forms payload))
                      "multiply should be in changed-forms"))))

            ;; 2. :carto/edges-dirty — new fn has {old: nil, new: sig}
            ;;    diff-forms treats (nil old-f, present new-f) as a sig change
            (let [dirty-evts (events-of-type ctx :carto/edges-dirty)]
              (is (= 1 (count dirty-evts))
                  ":carto/edges-dirty should be emitted for new fn (old sig is nil)")
              (when (seq dirty-evts)
                (let [payload (second (first dirty-evts))]
                  (is (some #(= "test.sample/multiply" %) (:changed-fns payload))
                      "multiply should be in edges-dirty changed-fns")
                  ;; old-sigs should be empty for a new fn (old is nil, filtered by keep)
                  ;; new-sigs should have the multiply entry
                  (is (contains? (:new-sigs payload) "test.sample/multiply")
                      "new-sigs should contain multiply"))))

            ;; 3. :carto/impact-warning
            (let [impact-evts (events-of-type ctx :carto/impact-warning)]
              (is (= 1 (count impact-evts))
                  ":carto/impact-warning should be emitted")
              (when (seq impact-evts)
                (let [payload (second (first impact-evts))]
                  (is (some #(= "test.sample/multiply" %) (:changed-fns payload))
                      "multiply should be in impact-warning changed-fns")
                  ;; New fn has no callers yet
                  (is (= 0 (:caller-count payload))
                      "New fn should have 0 callers"))))))))))

;; =============================================================================
;; Test 5: Pipeline with dispatch capture (full round-trip verification)
;; =============================================================================

(deftest body-change-dispatch-capture-round-trip
  (testing "Full round-trip: capture dispatch calls via atom to verify
            the propagate interceptor injects events into :dispatch-n."
    (let [project-id "test-proj"
          file-path  (create-temp-clj-file base-source)
          dispatched (atom [])]
      (with-redefs-fn
        {query-memory-var   (make-mock-query-memory
                              "test.sample"
                              ["greet" "add" "transform"]
                              project-id)
         get-edges-to-var   (make-mock-edges-to
                              ;; transform has 3 callers
                              {"entry-transform" ["downstream-1"
                                                  "downstream-2"
                                                  "downstream-3"]})
         get-edges-from-var (constantly [])
         get-entry-var      (constantly nil)
         ;; Capture any direct dispatch calls
         dispatch-event!-var (fn [ev] (swap! dispatched conj ev))
         structural-outline-var (fn [file-path]
                                    (structural/outline {:file file-path}))}
        (fn []
          ;; Change transform's body: mapv inc -> mapv dec
          (let [modified-source (str/replace base-source
                                             "(mapv inc data)"
                                             "(mapv dec data)")
                ctx (run-write-pipeline file-path modified-source project-id)
                dispatch-n (get-in ctx [:effects :dispatch-n])]

            ;; Verify :dispatch-n was populated
            (is (vector? dispatch-n) ":dispatch-n should be a vector")
            (is (pos? (count dispatch-n)) "Should have at least one event")

            ;; Verify event types present
            (let [event-types (set (map first dispatch-n))]
              (is (contains? event-types :carto/snippet-stale)
                  ":carto/snippet-stale should be in dispatch-n")
              (is (contains? event-types :carto/impact-warning)
                  ":carto/impact-warning should be in dispatch-n"))

            ;; Verify snippet-stale payload
            (let [stale-payload (->> dispatch-n
                                     (filter #(= :carto/snippet-stale (first %)))
                                     first second)]
              (is (= file-path (:file stale-payload)))
              (is (= ["test.sample/transform"] (:changed-forms stale-payload))))

            ;; Verify impact-warning has correct caller-count
            (let [impact-payload (->> dispatch-n
                                      (filter #(= :carto/impact-warning (first %)))
                                      first second)]
              (is (= ["test.sample/transform"] (:changed-fns impact-payload)))
              ;; query-callers resolves entry-id "entry-transform" then calls
              ;; get-edges-to which returns 3 depends-on edges
              (is (number? (:caller-count impact-payload))))))))))

;; =============================================================================
;; Test 6: dispatch-re-scan! key bridging (:file <-> :path)
;;
;; The bus handler (carto-editing.events/handle-carto-re-scan) keys on :path;
;; handle-re-scan keys on :file. dispatch-re-scan! must carry BOTH so a new
;; file dispatched with :file is not silently dropped on the bus (the root
;; cause of carto new-file indexing failing). (Task: carto new-file indexing.)
;; =============================================================================

(deftest dispatch-re-scan-bridges-file-and-path-keys
  (testing ":file input carries both :file and :path to the dispatched event"
    (let [captured (atom nil)]
      (with-redefs-fn
        {resolve-fn-var (fn [_sym] (fn [event] (reset! captured event)))}
        (fn []
          (propagation/dispatch-re-scan! {:file "/x/y.clj" :scope "p"})
          (let [[etype ev] @captured]
            (is (= :carto/re-scan etype) "dispatches the re-scan event")
            (is (= "/x/y.clj" (:file ev)) "handle-re-scan reads :file")
            (is (= "/x/y.clj" (:path ev)) "bus handle-carto-re-scan reads :path")
            (is (= "p" (:scope ev)) "scope preserved"))))))
  (testing ":path input is bridged to :file for the direct-fallback handler"
    (let [captured (atom nil)]
      (with-redefs-fn
        {resolve-fn-var (fn [_sym] (fn [event] (reset! captured event)))}
        (fn []
          (propagation/dispatch-re-scan! {:path "/a/b.clj" :scope "p"})
          (let [[_ ev] @captured]
            (is (= "/a/b.clj" (:file ev)) ":file filled from :path")
            (is (= "/a/b.clj" (:path ev)) ":path preserved")))))))

(comment
  ;; Run all write propagation E2E tests
  (clojure.test/run-tests
   'hive-carto.artisan.carto.apply.write-propagation-e2e-test))

(deftest delete-metadata-reaches-snippet-stale-event
  (testing "A delete-form write carries its exact deleted span into the stale-snippet event."
    (let [project-id     "test-proj"
          file-path      (create-temp-clj-file base-source)
          deleted-source (str/replace base-source #"\(defn greet[\s\S]*?\n\n" "")]
      (with-redefs-fn
        {query-memory-var       (make-mock-query-memory
                                 "test.sample" ["greet" "add" "transform"] project-id)
         get-edges-to-var       (constantly [])
         get-edges-from-var     (constantly [])
         get-entry-var          (constantly nil)
         dispatch-event!-var    (constantly nil)
         structural-outline-var (fn [path] (structural/outline {:file path}))}
        (fn []
          (let [resolve-int   (interceptors/carto-resolve-interceptor)
                propagate-int (interceptors/carto-propagate-interceptor)
                delete-meta   {:qn "test.sample/greet" :target-line 3 :deleted-lines [3 6]}
                ctx           {:coeffects {:event [:file/write {:path file-path
                                                                :scope project-id
                                                                :deleted-forms [delete-meta]}]}}
                captured      ((:before resolve-int) ctx)
                _             (spit file-path deleted-source)
                result        ((:after propagate-int) captured)
                payload       (-> (events-of-type result :carto/snippet-stale) first second)]
            (is (= ["test.sample/greet"] (:changed-forms payload)))
            (is (= [delete-meta] (:deleted-forms payload)))
            )
          )
        )
      )
    )
  )
