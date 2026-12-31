(ns hive-carto.carto-editing.read-enrichment-e2e-test
  "E2E integration test for the carto read enrichment pipeline.

   Tests the full :file/read interceptor chain:
     carto-freshness (:before) -> handler -> carto-enrich (:after)

   Four phases:
   1. Fresh read   -- carto snippets exist, hash matches disk -> enriched response
   2. Stale read   -- hash mismatch -> :carto-stale? + :carto/re-scan emitted
   3. Enrichment   -- KG edges (callers, callees) attached to each snippet
   4. No carto     -- file has no carto snippets -> passthrough, no enrichment

   Strategy:
   - with-redefs on private bridge fns that call requiring-resolve
   - Atoms track dispatched events and mock data
   - All data is deterministic (fixed hashes, fixed timestamps)"
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-carto.artisan.carto.apply.interceptors :as interceptors]
            [hive-carto.carto-editing.bridges :as bridges]
            [hive-carto.carto-editing.snippet-cache :as snippet-cache])
  (:import [java.security MessageDigest]))

;; =============================================================================
;; Deterministic Constants
;; =============================================================================

(def ^:private test-project "test-carto-project")
(def ^:private test-file "/tmp/test-project/src/my/app/core.clj")
(def ^:private test-ns "my.app.core")
(def ^:private test-file-no-carto "/tmp/test-project/src/my/app/utils.clj")
(def ^:private fixed-grounded-at "2026-03-15T10:00:00Z")

(def ^:private file-content-v1
  "(ns my.app.core)\n\n(defn init! [config]\n  (start config))\n\n(defn handle [req]\n  (process req))\n")

(def ^:private file-content-v2
  "(ns my.app.core)\n\n(defn init! [config opts]\n  (start config opts))\n\n(defn handle [req]\n  (process req))\n")

(defn- sha256
  "Compute SHA-256 hex digest of a string. Mirrors interceptors/sha256."
  [^String s]
  (let [digest (MessageDigest/getInstance "SHA-256")
        bytes  (.digest digest (.getBytes s "UTF-8"))]
    (apply str (map #(format "%02x" %) bytes))))

(def ^:private hash-v1 (sha256 file-content-v1))
(def ^:private hash-v2 (sha256 file-content-v2))

;; =============================================================================
;; Mock Carto Snippets (simulated memory store)
;; =============================================================================

(def ^:private snippet-init
  {:id      "carto-entry-init"
   :content "(defn init! [config]\n  (start config))"
   :tags    ["carto" (str "ns:" test-ns) (str "qn:" test-ns "/init!")
             "form:defn" "vis:public" (str "scope:" test-project)]})

(def ^:private snippet-handle
  {:id      "carto-entry-handle"
   :content "(defn handle [req]\n  (process req))"
   :tags    ["carto" (str "ns:" test-ns) (str "qn:" test-ns "/handle")
             "form:defn" "vis:public" (str "scope:" test-project)]})

(def ^:private hash-store-entry
  "Simulates the carto hash store entry that maps file paths to their SHA-256."
  {:id      "carto-hash-store"
   :content (pr-str {test-file hash-v1})
   :tags    ["carto" "hashes" (str "scope:" test-project)]})

;; =============================================================================
;; Mock KG Edges
;; =============================================================================

(def ^:private mock-edges-to-init
  "Incoming edges to init! -- two callers depend on it."
  [{:kg-edge/from "carto-entry-main-start"
    :kg-edge/to   "carto-entry-init"
    :kg-edge/relation :depends-on
    :kg-edge/confidence 0.95}
   {:kg-edge/from "carto-entry-test-setup"
    :kg-edge/to   "carto-entry-init"
    :kg-edge/relation :depends-on
    :kg-edge/confidence 0.80}])

(def ^:private mock-edges-from-init
  "Outgoing edges from init! -- depends on handle, implements ILifecycle."
  [{:kg-edge/from "carto-entry-init"
    :kg-edge/to   "carto-entry-handle"
    :kg-edge/relation :depends-on
    :kg-edge/confidence 0.90}
   {:kg-edge/from "carto-entry-init"
    :kg-edge/to   "carto-entry-lifecycle"
    :kg-edge/relation :implements
    :kg-edge/confidence 0.85}])

(def ^:private mock-edges-to-handle
  [{:kg-edge/from "carto-entry-init"
    :kg-edge/to   "carto-entry-handle"
    :kg-edge/relation :depends-on
    :kg-edge/confidence 0.90}])

(def ^:private mock-edges-from-handle
  [])

;; =============================================================================
;; Mock Full Entries (for get-entry lookups used in enrichment)
;; =============================================================================

(def ^:private mock-full-entries
  {"carto-entry-init"       (merge snippet-init
                                   {:staleness-alpha 1
                                    :staleness-beta  9
                                    :grounded-at     fixed-grounded-at})
   "carto-entry-handle"     (merge snippet-handle
                                   {:staleness-alpha 2
                                    :staleness-beta  8
                                    :grounded-at     fixed-grounded-at})
   "carto-entry-main-start" {:id   "carto-entry-main-start"
                              :tags ["carto" "qn:my.app.main/start!"]}
   "carto-entry-test-setup" {:id   "carto-entry-test-setup"
                              :tags ["carto" "qn:my.test.setup/setup!"]}
   "carto-entry-lifecycle"  {:id   "carto-entry-lifecycle"
                              :tags ["carto" "qn:my.app.protocols/ILifecycle"]}})

;; =============================================================================
;; Mock Wire-Up Helpers
;; =============================================================================

(defn- make-mock-query-memory
  "Returns a mock query-memory fn backed by the given snippet atom and hash-atom.
   Matches tags [\"carto\" \"ns:...\"] for snippets, [\"carto\" \"hashes\"] for hash store."
  [snippets-atom hash-atom]
  (fn [tags _project-id & _opts]
    (cond
      ;; Hash store query
      (and (some #{"carto"} tags) (some #{"hashes"} tags))
      (when-let [h @hash-atom] [h])

      ;; Namespace-based snippet query
      (some #(str/starts-with? % "ns:") tags)
      @snippets-atom

      ;; Qualified name query (used in enrichment/resolve)
      (some #(str/starts-with? % "qn:") tags)
      (let [qn-tag (first (filter #(str/starts-with? % "qn:") tags))]
        (filterv #(some #{qn-tag} (:tags %)) @snippets-atom))

      :else [])))

(defn- make-mock-get-entry
  "Returns a mock get-entry fn backed by mock-full-entries map."
  []
  (fn [id] (get mock-full-entries id)))

(defn- make-mock-get-edges-to
  "Returns a mock get-edges-to fn."
  []
  (fn [node-id]
    (case node-id
      "carto-entry-init"   mock-edges-to-init
      "carto-entry-handle" mock-edges-to-handle
      [])))

(defn- make-mock-get-edges-from
  "Returns a mock get-edges-from fn."
  []
  (fn [node-id]
    (case node-id
      "carto-entry-init"   mock-edges-from-init
      "carto-entry-handle" mock-edges-from-handle
      [])))

(defn- make-mock-file-content-hash
  "Returns a mock file-content-hash fn backed by an atom of {path -> hash}."
  [file-hashes-atom]
  (fn [file-path]
    (get @file-hashes-atom file-path)))

(defmacro ^:private with-carto-mocks
  "Bind the bridge functions the read path uses to deterministic mocks.

   Bindings:
   - snippets-atom : atom<vec<snippet>> — carto snippets for the file
   - hash-atom     : atom<entry|nil>   — hash store entry
   - file-hashes   : atom<{path->hash}> — actual file hashes (simulates disk)
   - dispatched    : atom<vec<event>>  — collects dispatched events

   Two binding sets are needed. `interceptors` copies the bridge VALUES at load
   time (`(def dispatch-event! bridges/dispatch-event!)`), so its own vars must be
   rebound for anything the interceptor bodies call directly. Everything reached
   through snippet-cache / enrichment resolves `bridges` at call time, including
   the batch edge accessors, which hit the hive-mcp symbol directly whenever the
   host is on the classpath."
  [snippets-atom hash-atom file-hashes dispatched & body]
  `(let [mock-query#    (make-mock-query-memory ~snippets-atom ~hash-atom)
         mock-entry#    (make-mock-get-entry)
         mock-edges-to# (make-mock-get-edges-to)
         mock-edges-fr# (make-mock-get-edges-from)
         mock-hash#     (make-mock-file-content-hash ~file-hashes)
         mock-dispatch# (fn [event#] (swap! ~dispatched conj event#))
         mock-batch-to# (fn [ids#] (into {} (map (fn [id#] [id# (mock-edges-to# id#)])) ids#))
         mock-batch-fr# (fn [ids#] (into {} (map (fn [id#] [id# (mock-edges-fr# id#)])) ids#))]
     (with-redefs [interceptors/query-memory      mock-query#
                   interceptors/get-entry         mock-entry#
                   interceptors/get-edges-to      mock-edges-to#
                   interceptors/get-edges-from    mock-edges-fr#
                   interceptors/file-content-hash mock-hash#
                   interceptors/dispatch-event!   mock-dispatch#
                   bridges/query-memory           mock-query#
                   bridges/get-entry              mock-entry#
                   bridges/get-edges-to           mock-edges-to#
                   bridges/get-edges-from         mock-edges-fr#
                   bridges/batch-get-edges-to     mock-batch-to#
                   bridges/batch-get-edges-from   mock-batch-fr#
                   bridges/file-content-hash      mock-hash#
                   bridges/dispatch-event!        mock-dispatch#]
       ~@body)))

;; =============================================================================
;; Interceptor Chain Runner
;; =============================================================================

(defn- run-read-interceptor-chain
  "Simulate the interceptor chain for :file/read.

   Runs: carto-freshness :before -> (no-op handler) -> carto-enrich :after

   Clears the snippet + hash-store caches first so each phase observes its own
   mocks rather than a previous phase's TTL-cached result. `:mode` defaults to
   :full, the branch that attaches :staleness-score and :last-grounded.

   Returns the final context map after both interceptors have run."
  [file-path & {:keys [scope mode] :or {scope test-project mode :full}}]
  (snippet-cache/invalidate-snippet-cache!)
  (let [freshness (interceptors/carto-freshness-interceptor)
        enrich    (interceptors/carto-enrich-interceptor)
        ;; Initial context mimics what the event system would build
        initial-ctx {:coeffects {:event [:file/read {:path  file-path
                                                     :scope scope
                                                     :mode  mode}]}}
        ;; Run :before phase
        after-before ((:before freshness) initial-ctx)
        ;; Run :after phase (enrichment)
        after-after  ((:after enrich) after-before)]
    after-after))

;; =============================================================================
;; E2E Test
;; =============================================================================

(deftest e2e-carto-read-enrichment-pipeline
  (let [snippets-atom (atom [snippet-init snippet-handle])
        hash-atom     (atom hash-store-entry)
        file-hashes   (atom {test-file hash-v1})
        dispatched    (atom [])]

    ;; ================================================================
    ;; PHASE 1: Fresh read -- carto snippets exist, hash matches disk
    ;; ================================================================

    (testing "Phase 1 -- Fresh read: snippets + outline injected, no re-scan"
      (with-carto-mocks snippets-atom hash-atom file-hashes dispatched
        (let [ctx (run-read-interceptor-chain test-file)]

          ;; :carto-fresh? should be set in coeffects
          (is (true? (get-in ctx [:coeffects :carto-fresh?]))
              "coeffects should have :carto-fresh? true")

          ;; :carto-context should contain snippets and outline
          (let [carto-ctx (get-in ctx [:coeffects :carto-context])]
            (is (some? carto-ctx)
                "coeffects should have :carto-context")
            (is (= test-file (:file carto-ctx))
                "carto-context :file should match requested path")
            (is (= 2 (count (:snippets carto-ctx)))
                "carto-context should contain 2 snippets")

            ;; Outline should map qualified names to form metadata
            (let [outline (:outline carto-ctx)]
              (is (some? outline) "carto-context should have :outline")
              (is (contains? outline (str test-ns "/init!"))
                  "outline should contain my.app.core/init!")
              (is (contains? outline (str test-ns "/handle"))
                  "outline should contain my.app.core/handle")
              (is (= "defn" (get-in outline [(str test-ns "/init!") :type]))
                  "init! outline entry should have type defn")
              (is (= "public" (get-in outline [(str test-ns "/init!") :visibility]))
                  "init! outline entry should have visibility public")))

          ;; :carto-stale? should NOT be set
          (is (nil? (get-in ctx [:coeffects :carto-stale?]))
              "coeffects should NOT have :carto-stale?")

          ;; Enrichment should have been applied (after phase)
          (let [enrichment (get-in ctx [:effects :carto-enrichment])]
            (is (some? enrichment)
                "effects should contain :carto-enrichment")
            (is (= test-file (:file enrichment))
                "enrichment :file should match")
            (is (false? (:stale? enrichment))
                "enrichment :stale? should be false for fresh read")
            (is (= 2 (:form-count enrichment))
                "enrichment should cover 2 forms"))

          ;; No :carto/re-scan should have been dispatched
          (is (empty? @dispatched)
              "no events should be dispatched for a fresh read"))))

    ;; ================================================================
    ;; PHASE 2: Stale read -- file changed, hash mismatch
    ;; ================================================================

    (testing "Phase 2 -- Stale read: hash mismatch triggers :carto/re-scan"
      ;; Simulate file content change: disk now has v2 but carto still records v1
      (reset! file-hashes {test-file hash-v2})
      (reset! dispatched [])

      (with-carto-mocks snippets-atom hash-atom file-hashes dispatched
        (let [ctx (run-read-interceptor-chain test-file)]

          ;; :carto-stale? should be set
          (is (true? (get-in ctx [:coeffects :carto-stale?]))
              "coeffects should have :carto-stale? true")

          ;; :carto-stale-forms should list the qualified names
          (let [stale-forms (get-in ctx [:coeffects :carto-stale-forms])]
            (is (vector? stale-forms)
                ":carto-stale-forms should be a vector")
            (is (= 2 (count stale-forms))
                "should have 2 stale forms")
            (is (some #{(str test-ns "/init!")} stale-forms)
                "stale-forms should include init!")
            (is (some #{(str test-ns "/handle")} stale-forms)
                "stale-forms should include handle"))

          ;; :carto-fresh? should NOT be set
          (is (nil? (get-in ctx [:coeffects :carto-fresh?]))
              "coeffects should NOT have :carto-fresh? for stale read")

          ;; :carto/re-scan event should have been dispatched (via future in :after)
          ;; The dispatch happens in a future; give it a moment
          (Thread/sleep 100)
          (is (= 1 (count @dispatched))
              "exactly one event should be dispatched for stale read")
          (when (seq @dispatched)
            (let [[event-id event-data] (first @dispatched)]
              (is (= :carto/re-scan event-id)
                  "dispatched event should be :carto/re-scan")
              (is (= test-file (:file event-data))
                  ":carto/re-scan event should reference the file")
              (is (= [(str test-ns "/init!") (str test-ns "/handle")]
                     (:stale-forms event-data))
                  ":carto/re-scan should carry the stale form names"))))))

    ;; ================================================================
    ;; PHASE 3: Enrichment -- verify KG context on each form
    ;; ================================================================

    (testing "Phase 3 -- Enrichment: KG edges attached to each snippet"
      ;; Reset to fresh state for clean enrichment test
      (reset! file-hashes {test-file hash-v1})
      (reset! dispatched [])

      (with-carto-mocks snippets-atom hash-atom file-hashes dispatched
        (let [ctx         (run-read-interceptor-chain test-file)
              enrichment  (get-in ctx [:effects :carto-enrichment])
              forms       (:forms enrichment)
              init-form   (first (filter #(= (str test-ns "/init!") (:qn %)) forms))
              handle-form (first (filter #(= (str test-ns "/handle") (:qn %)) forms))]

          ;; init! enrichment
          (is (some? init-form)
              "enriched forms should include init!")

          ;; Callers of init! (incoming depends-on)
          (is (= 2 (count (:callers init-form)))
              "init! should have 2 callers")
          (is (every? #(contains? % :id) (:callers init-form))
              "each caller should have :id")
          (is (every? #(contains? % :name) (:callers init-form))
              "each caller should have :name (resolved via get-entry)")
          (is (every? #(contains? % :confidence) (:callers init-form))
              "each caller should have :confidence")

          ;; Callees of init! (outgoing depends-on)
          (is (= 1 (count (:callees init-form)))
              "init! should have 1 callee (handle)")

          ;; Implements of init! (outgoing implements)
          (is (= 1 (count (:implements init-form)))
              "init! should implement 1 protocol")

          ;; Staleness score: alpha=1, beta=9 -> 1/(1+9) = 0.1
          (is (some? (:staleness-score init-form))
              "init! should have :staleness-score")
          (is (< (Math/abs (- 0.1 (:staleness-score init-form))) 0.001)
              "init! staleness-score should be ~0.1 (alpha=1, beta=9)")

          ;; Last-grounded timestamp
          (is (= fixed-grounded-at (:last-grounded init-form))
              "init! should have :last-grounded timestamp")

          ;; handle enrichment
          (is (some? handle-form)
              "enriched forms should include handle")
          (is (= 1 (count (:callers handle-form)))
              "handle should have 1 caller (init!)")
          (is (= 0 (count (:callees handle-form)))
              "handle should have 0 callees")
          (is (= 0 (count (:implements handle-form)))
              "handle should implement 0 protocols")

          ;; Staleness score: alpha=2, beta=8 -> 2/(2+8) = 0.2
          (is (< (Math/abs (- 0.2 (:staleness-score handle-form))) 0.001)
              "handle staleness-score should be ~0.2 (alpha=2, beta=8)")
          (is (= fixed-grounded-at (:last-grounded handle-form))
              "handle should have :last-grounded timestamp"))))

    ;; ================================================================
    ;; PHASE 4: No carto -- file has no snippets -> passthrough
    ;; ================================================================

    (testing "Phase 4 -- No carto: no enrichment, passthrough"
      (let [empty-snippets (atom [])
            empty-hash     (atom nil)
            no-carto-hashes (atom {test-file-no-carto (sha256 "some content")})
            no-dispatched  (atom [])]

        (with-carto-mocks empty-snippets empty-hash no-carto-hashes no-dispatched
          (let [ctx (run-read-interceptor-chain test-file-no-carto)]

            ;; No carto flags should be set
            (is (nil? (get-in ctx [:coeffects :carto-fresh?]))
                "no :carto-fresh? for file without carto")
            (is (nil? (get-in ctx [:coeffects :carto-stale?]))
                "no :carto-stale? for file without carto")
            (is (empty? (get-in ctx [:coeffects :carto-context :snippets]))
                "empty :carto-context snippets for file without carto")
            (is (nil? (get-in ctx [:coeffects :carto-stale-forms]))
                "no :carto-stale-forms for file without carto")

            ;; No enrichment effects
            (is (nil? (get-in ctx [:effects :carto-enrichment]))
                "no :carto-enrichment for file without carto")

            ;; No events dispatched
            (is (empty? @no-dispatched)
                "no events dispatched for file without carto")))))))

;; =============================================================================
;; Edge Cases
;; =============================================================================

(deftest non-clojure-file-passthrough-test
  (testing "Non-.clj files are passed through without any carto processing"
    (let [snippets-atom (atom [snippet-init])
          hash-atom     (atom hash-store-entry)
          file-hashes   (atom {})
          dispatched    (atom [])]

      (with-carto-mocks snippets-atom hash-atom file-hashes dispatched
        (let [ctx (run-read-interceptor-chain "/tmp/test-project/README.md")]

          ;; Should be completely untouched
          (is (nil? (get-in ctx [:coeffects :carto-fresh?]))
              "non-clj file should not trigger carto-freshness")
          (is (nil? (get-in ctx [:coeffects :carto-stale?]))
              "non-clj file should not trigger carto-stale")
          (is (nil? (get-in ctx [:effects :carto-enrichment]))
              "non-clj file should not get carto-enrichment")
          (is (empty? @dispatched)
              "no events for non-clj file"))))))

(deftest nil-path-passthrough-test
  (testing "Nil/blank path is passed through without any carto processing"
    (let [snippets-atom (atom [])
          hash-atom     (atom nil)
          file-hashes   (atom {})
          dispatched    (atom [])]

      (with-carto-mocks snippets-atom hash-atom file-hashes dispatched
        (let [freshness   (interceptors/carto-freshness-interceptor)
              enrich      (interceptors/carto-enrich-interceptor)
              ;; Event with nil path
              initial-ctx {:coeffects {:event [:file/read {:path nil}]}}
              after-before ((:before freshness) initial-ctx)
              after-after  ((:after enrich) after-before)]

          (is (nil? (get-in after-after [:coeffects :carto-fresh?]))
              "nil path should not trigger carto processing")
          (is (nil? (get-in after-after [:effects :carto-enrichment]))
              "nil path should not produce enrichment"))))))

(deftest stale-enrichment-still-attaches-kg-data-test
  (testing "Even on stale read, the :after enrichment still attaches KG data"
    (let [snippets-atom (atom [snippet-init snippet-handle])
          hash-atom     (atom hash-store-entry)
          ;; File hash differs from stored -> stale
          file-hashes   (atom {test-file hash-v2})
          dispatched    (atom [])]

      (with-carto-mocks snippets-atom hash-atom file-hashes dispatched
        (let [ctx        (run-read-interceptor-chain test-file)
              enrichment (get-in ctx [:effects :carto-enrichment])]

          ;; Stale flag should be true
          (is (true? (get-in ctx [:coeffects :carto-stale?]))
              "should be stale")

          ;; But enrichment should STILL be present (enrich runs regardless)
          (is (some? enrichment)
              "enrichment should still be attached even for stale read")
          (is (true? (:stale? enrichment))
              "enrichment :stale? should reflect staleness")
          (is (= 2 (:form-count enrichment))
              "enrichment should still cover all 2 forms"))))))
