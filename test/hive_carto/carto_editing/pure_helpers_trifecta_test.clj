;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.pure-helpers-trifecta-test
  "Trifecta tests for pure helpers in carto-editing (unit + property + golden
   + budget benchmark).

   Covers helpers that currently lack direct coverage:
   - diff-forms                 (interceptors)
   - collect-edges-by-relation  (interceptors)
   - compress-enrichment        (compression) — all three modes
   - build-propagation-events   (interceptors)
   - qualify-form-names         (interceptors)

   Plus:
   - Golden tests for :auto, :full, and the :truncated? budget-overrun path.
   - Budget enforcement benchmark asserting that the :file/read interceptor
     chain respects snippet-query-budget-ms end-to-end when memory is slow."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.carto-editing.compression :as compression]
            [hive-carto.artisan.carto.apply.interceptors :as interceptors]))

;; =============================================================================
;; Private-symbol reach: resolve once so clj-kondo stays clean
;; =============================================================================

(def ^:private diff-forms*
  (deref (resolve 'hive-carto.artisan.carto.apply.interceptors/diff-forms)))

(def ^:private collect-edges-by-relation*
  (deref (resolve 'hive-carto.artisan.carto.apply.interceptors/collect-edges-by-relation)))

(def ^:private build-propagation-events*
  (deref (resolve 'hive-carto.artisan.carto.apply.interceptors/build-propagation-events)))

(def ^:private qualify-form-names*
  (deref (resolve 'hive-carto.artisan.carto.apply.interceptors/qualify-form-names)))

(def ^:private invalidate-snippet-cache!*
  (deref (resolve 'hive-carto.artisan.carto.apply.interceptors/invalidate-snippet-cache!)))

;; =============================================================================
;; Mock fixtures (deterministic)
;; =============================================================================

(def ^:private mock-snippet-a
  {:id      "entry-carto-001"
   :content "(defn process-order [order]\n  (validate order)\n  (persist! order))"
   :tags    ["carto" "ns:shop.orders" "form:defn" "vis:public"
             "qn:shop.orders/process-order" "scope:budget-project"]})

(def ^:private mock-snippet-b
  {:id      "entry-carto-002"
   :content "(defn validate [order]\n  (when-not (:id order) (throw ...)))"
   :tags    ["carto" "ns:shop.orders" "form:defn" "vis:public"
             "qn:shop.orders/validate" "scope:budget-project"]})

(def ^:private mock-entry-full
  {"entry-carto-001" {:id "entry-carto-001" :staleness-alpha 1 :staleness-beta 9
                      :grounded-at "2026-04-01T10:00:00Z"
                      :tags (:tags mock-snippet-a)}
   "entry-carto-002" {:id "entry-carto-002" :staleness-alpha 3 :staleness-beta 7
                      :grounded-at "2026-03-28T08:00:00Z"
                      :tags (:tags mock-snippet-b)}})

(def ^:private mock-incoming
  {"entry-carto-001" [{:kg-edge/from "entry-carto-999"
                       :kg-edge/to   "entry-carto-001"
                       :kg-edge/relation :depends-on
                       :kg-edge/confidence 0.9}]
   "entry-carto-002" [{:kg-edge/from "entry-carto-001"
                       :kg-edge/to   "entry-carto-002"
                       :kg-edge/relation :depends-on
                       :kg-edge/confidence 0.8}]})

(def ^:private mock-outgoing
  {"entry-carto-001" [{:kg-edge/from "entry-carto-001"
                       :kg-edge/to   "entry-carto-002"
                       :kg-edge/relation :depends-on
                       :kg-edge/confidence 0.8}
                      {:kg-edge/from "entry-carto-001"
                       :kg-edge/to   "proto-001"
                       :kg-edge/relation :implements
                       :kg-edge/confidence 0.95}]
   "entry-carto-002" []})

;; =============================================================================
;; Unit: diff-forms
;; =============================================================================

(def ^:private form-foo-v1
  {:name "foo" :type :defn :arities [["x"]] :body-str "(defn foo [x] x)"})
(def ^:private form-foo-v2-body
  {:name "foo" :type :defn :arities [["x"]] :body-str "(defn foo [x] (inc x))"})
(def ^:private form-foo-v2-sig
  {:name "foo" :type :defn :arities [["x" "y"]] :body-str "(defn foo [x y] x)"})
(def ^:private form-bar
  {:name "bar" :type :defn :arities [[]] :body-str "(defn bar [] 42)"})

(deftest diff-forms-unit
  (testing "no-change returns empty"
    (let [r (diff-forms* {"foo" form-foo-v1} {"foo" form-foo-v1})]
      (is (= [] (:changed-forms r)))
      (is (= {} (:sig-changes r)))))
  (testing "body-only change: changed-forms populated, sig-changes empty"
    (let [r (diff-forms* {"foo" form-foo-v1} {"foo" form-foo-v2-body})]
      (is (= ["foo"] (:changed-forms r)))
      (is (= {} (:sig-changes r)))))
  (testing "signature change: both populated"
    (let [r (diff-forms* {"foo" form-foo-v1} {"foo" form-foo-v2-sig})]
      (is (= ["foo"] (:changed-forms r)))
      (is (contains? (:sig-changes r) "foo"))
      (is (= [["x"]] (get-in r [:sig-changes "foo" :old :arities])))
      (is (= [["x" "y"]] (get-in r [:sig-changes "foo" :new :arities])))))
  (testing "add: new form registered with :old nil"
    (let [r (diff-forms* {} {"bar" form-bar})]
      (is (= ["bar"] (:changed-forms r)))
      (is (nil? (get-in r [:sig-changes "bar" :old])))
      (is (some? (get-in r [:sig-changes "bar" :new])))))
  (testing "remove: old form registered with :new nil"
    (let [r (diff-forms* {"bar" form-bar} {})]
      (is (= ["bar"] (:changed-forms r)))
      (is (some? (get-in r [:sig-changes "bar" :old])))
      (is (nil? (get-in r [:sig-changes "bar" :new]))))))

;; =============================================================================
;; Unit: collect-edges-by-relation
;; =============================================================================

(deftest collect-edges-by-relation-unit
  (testing "minimal mode (empty name-lookup) — edges carry :id + :confidence only"
    (let [r (collect-edges-by-relation*
              "entry-carto-001" mock-incoming mock-outgoing {})]
      (is (= 1 (count (:callers r))))
      (is (= #{:id :confidence} (set (keys (first (:callers r))))))
      (is (= 1 (count (:callees r))))
      (is (= 1 (count (:implements r))))
      (is (not-any? #(contains? % :name) (:callers r)))
      (is (not-any? #(contains? % :name) (:callees r)))
      (is (not-any? #(contains? % :name) (:implements r)))))
  (testing "full mode (populated name-lookup) — edges gain :name"
    (let [lookup {"entry-carto-999" "shop.api/handler"
                  "entry-carto-002" "shop.orders/validate"
                  "proto-001"       "shop.proto/Orderable"}
          r (collect-edges-by-relation*
              "entry-carto-001" mock-incoming mock-outgoing lookup)]
      (is (= "shop.api/handler" (:name (first (:callers r)))))
      (is (= "shop.orders/validate" (:name (first (:callees r)))))
      (is (= "shop.proto/Orderable" (:name (first (:implements r)))))))
  (testing ":implements only pulled from outgoing, never callers"
    (let [r (collect-edges-by-relation*
              "entry-carto-001" mock-incoming mock-outgoing {})]
      (is (every? (fn [e]
                    (not= :implements (get-in e [:kg-edge/relation])))
                  (:callers r))))))

(deftest collect-edges-by-relation-dedups-overlay-duplicates
  (testing "a neighbor reached by several overlay/occurrence edges collapses to
            ONE row per relation, keeping the max :confidence"
    (let [incoming {"n" [{:kg-edge/from "c1" :kg-edge/to "n"
                          :kg-edge/relation :depends-on :kg-edge/confidence 0.85}
                         {:kg-edge/from "c1" :kg-edge/to "n"
                          :kg-edge/relation :depends-on :kg-edge/confidence 0.95}
                         {:kg-edge/from "c1" :kg-edge/to "n"
                          :kg-edge/relation :depends-on :kg-edge/confidence 0.95}
                         {:kg-edge/from "c2" :kg-edge/to "n"
                          :kg-edge/relation :depends-on :kg-edge/confidence 0.9}]}
          outgoing {"n" [{:kg-edge/from "n" :kg-edge/to "d1"
                          :kg-edge/relation :depends-on :kg-edge/confidence 0.85}
                         {:kg-edge/from "n" :kg-edge/to "d1"
                          :kg-edge/relation :depends-on :kg-edge/confidence 0.95}
                         {:kg-edge/from "n" :kg-edge/to "p1"
                          :kg-edge/relation :implements :kg-edge/confidence 0.8}
                         {:kg-edge/from "n" :kg-edge/to "p1"
                          :kg-edge/relation :implements :kg-edge/confidence 0.95}]}
          r (collect-edges-by-relation* "n" incoming outgoing {})]
      (is (= 2 (count (:callers r))) "c1 (×3) + c2 collapse to two caller rows")
      (is (= ["c1" "c2"] (mapv :id (:callers r))) "first-appearance order preserved")
      (is (= 0.95 (:confidence (first (:callers r)))) "max confidence wins for c1")
      (is (= 0.9 (:confidence (second (:callers r)))))
      (is (= 1 (count (:callees r))) "d1 (×2) collapses to one callee row")
      (is (= 0.95 (:confidence (first (:callees r)))))
      (is (= 1 (count (:implements r))) "p1 (×2) collapses to one implements row")
      (is (= 0.95 (:confidence (first (:implements r)))))))
  (testing "the resolved :name survives dedup"
    (let [incoming {"n" [{:kg-edge/from "c1" :kg-edge/to "n"
                          :kg-edge/relation :depends-on :kg-edge/confidence 0.85}
                         {:kg-edge/from "c1" :kg-edge/to "n"
                          :kg-edge/relation :depends-on :kg-edge/confidence 0.95}]}
          r (collect-edges-by-relation* "n" incoming {} {"c1" "shop.api/handler"})]
      (is (= 1 (count (:callers r))))
      (is (= "shop.api/handler" (:name (first (:callers r)))))
      (is (= 0.95 (:confidence (first (:callers r))))))))

;; =============================================================================
;; Unit: compress-enrichment (all three modes)
;; =============================================================================

(def ^:private raw-enrichment
  {:file "/src/shop/orders.clj"
   :stale? false
   :form-count 2
   :forms [{:id "entry-carto-001"
            :qn "shop.orders/process-order"
            :content "(defn process-order [o] ...)"
            :callers [{:id "x" :name "shop.api/handler" :confidence 0.9}]
            :callees [{:id "y" :name "shop.orders/validate" :confidence 0.8}]
            :implements []
            :staleness-score 0.1
            :last-grounded "2026-04-01T10:00:00Z"}
           {:id "entry-carto-002"
            :qn "shop.orders/validate"
            :content "(defn validate [o] ...)"
            :callers []
            :callees []
            :implements []
            :staleness-score 0.75
            :last-grounded "2026-03-28T08:00:00Z"}]})

(deftest compress-enrichment-unit
  (testing ":auto — compact outline with relation-summary, no :content/:callers"
    (let [r (compression/compress-enrichment raw-enrichment :auto)
          f1 (first (:forms r))]
      (is (= :auto (:mode r)))
      (is (= 2 (count (:forms r))))
      (is (contains? f1 :relation-summary))
      (is (string? (:relation-summary f1)))
      (is (contains? f1 :staleness))
      (is (not (contains? f1 :content)))
      (is (not (contains? f1 :callers)))))
  (testing ":full — retains :content, :callers, adds :staleness"
    (let [r (compression/compress-enrichment raw-enrichment :full)
          f1 (first (:forms r))]
      (is (= :full (:mode r)))
      (is (contains? f1 :content))
      (is (contains? f1 :callers))
      (is (contains? f1 :staleness))
      (is (= :fresh (:staleness f1)))))
  (testing ":minimal — only :qn, :id, :staleness; no :content"
    (let [r (compression/compress-enrichment raw-enrichment :minimal)
          f1 (first (:forms r))]
      (is (= :minimal (:mode r)))
      (is (= #{:qn :id :staleness} (set (keys f1))))
      (is (not (contains? f1 :content)))
      (is (= :stale (:staleness (second (:forms r)))))))
  (testing "unknown mode falls back to :auto"
    (let [r (compression/compress-enrichment raw-enrichment :bogus)]
      (is (= :auto (:mode r))))))

;; =============================================================================
;; Unit: build-propagation-events
;; =============================================================================

(defn- with-query-stub
  "Bind query-memory + query-callers so build-propagation-events doesn't hit KG."
  [f]
  (with-redefs [interceptors/query-memory
                (fn [_tags _proj & _] [])]
    (f)))

(deftest build-propagation-events-unit
  (with-query-stub
    (fn []
      ;; Contract: edge reconciliation is NOT gated on signature changes — a
      ;; body-only edit can change the callee set, so :carto/edges-dirty fires
      ;; on ANY changed form, carrying empty sig maps.
      (testing "body-only change: all three events, edges-dirty carries empty sig maps"
        (let [evs (build-propagation-events*
                    "/src/shop/orders.clj"
                    ["shop.orders/process-order"]
                    {}
                    "budget-project")
              types (set (map first evs))]
          (is (contains? types :carto/snippet-stale))
          (is (contains? types :carto/impact-warning))
          (is (contains? types :carto/edges-dirty))
          (let [[_ data] (first (filter #(= :carto/edges-dirty (first %)) evs))]
            (is (= ["shop.orders/process-order"] (:changed-fns data)))
            (is (= {} (:old-sigs data)))
            (is (= {} (:new-sigs data)))
            (is (= "budget-project" (:scope data)))
            (is (= "budget-project" (:project-id data))))))
      (testing "signature change: all three events emitted"
        (let [evs (build-propagation-events*
                    "/src/shop/orders.clj"
                    ["shop.orders/process-order"]
                    {"shop.orders/process-order"
                     {:old {:name "process-order" :type :defn :arities [["o"]]}
                      :new {:name "process-order" :type :defn :arities [["o" "opts"]]}}}
                    "budget-project")
              types (set (map first evs))]
          (is (= #{:carto/snippet-stale :carto/edges-dirty :carto/impact-warning}
                 types))
          (let [[_ data] (first (filter #(= :carto/edges-dirty (first %)) evs))]
            (is (contains? data :old-sigs))
            (is (contains? data :new-sigs))
            (is (= "/src/shop/orders.clj" (:file data))))))
      (testing "empty changed-fns: no events"
        (is (= [] (build-propagation-events*
                    "/src/f.clj" [] {} "budget-project")))))))

;; =============================================================================
;; Property tests — generators
;; =============================================================================

(def ^:private gen-form
  (gen/let [nm       (gen/fmap #(str "fn-" %) gen/nat)
            arities  (gen/vector (gen/vector (gen/elements ["x" "y" "z"]) 0 3) 1 2)
            body     gen/string-alphanumeric]
    {:name    nm
     :type    :defn
     :arities arities
     :body-str body}))

(def ^:private gen-forms-map
  (gen/fmap (fn [forms]
              (into {} (map (fn [f] [(:name f) f])) forms))
            (gen/vector gen-form 0 5)))

(def ^:private gen-outline-forms
  (gen/vector (gen/fmap #(:name %) gen-form) 0 5))

(def ^:private gen-raw-enrichment
  (gen/let [file (gen/fmap #(str "/src/f" % ".clj") gen/nat)
            stale? gen/boolean
            forms (gen/vector
                    (gen/let [id (gen/fmap #(str "e-" %) gen/nat)
                              qn (gen/fmap #(str "ns/fn-" %) gen/nat)
                              content gen/string-alphanumeric
                              callers (gen/vector
                                        (gen/hash-map :id gen/string-alphanumeric
                                                      :name gen/string-alphanumeric
                                                      :confidence (gen/double* {:min 0 :max 1 :NaN? false}))
                                        0 3)
                              callees (gen/vector
                                        (gen/hash-map :id gen/string-alphanumeric
                                                      :name gen/string-alphanumeric
                                                      :confidence (gen/double* {:min 0 :max 1 :NaN? false}))
                                        0 3)
                              score  (gen/double* {:min 0 :max 1 :NaN? false})]
                      {:id id :qn qn :content content
                       :callers callers :callees callees :implements []
                       :staleness-score score :last-grounded "2026-04-01T10:00:00Z"})
                    0 4)]
    {:file file :stale? stale? :form-count (count forms) :forms (vec forms)}))

;; -----------------------------------------------------------------------------
;; Invariant A: diff-forms is symmetric in the no-change case
;;   (= (diff-forms m m) {:changed-forms [] :sig-changes {}})
;; -----------------------------------------------------------------------------

(tc/defspec diff-forms-no-change-symmetric 200
  (prop/for-all [m gen-forms-map]
    (let [r (diff-forms* m m)]
      (and (empty? (:changed-forms r))
           (empty? (:sig-changes r))))))

;; -----------------------------------------------------------------------------
;; Invariant B: build-propagation-events produces a subset of the known keyword
;;   set — no surprise event types ever leak out.
;; -----------------------------------------------------------------------------

(def ^:private valid-event-keys
  #{:carto/snippet-stale :carto/edges-dirty :carto/impact-warning})

(tc/defspec build-propagation-events-key-subset 100
  (prop/for-all [fns   (gen/vector (gen/fmap #(str "ns/fn-" %) gen/nat) 0 5)
                 proj  (gen/fmap #(str "proj-" %) gen/nat)]
    (with-redefs [interceptors/query-memory (fn [_ _ & _] [])]
      (let [evs (build-propagation-events* "/f.clj" fns {} proj)
            event-types (set (map first evs))]
        (set/subset? event-types valid-event-keys)))))

;; -----------------------------------------------------------------------------
;; Invariant C: compress-enrichment :auto never emits edge :name keys
;;   (the whole point of :auto is to skip neighbor-name resolution).
;; -----------------------------------------------------------------------------

(tc/defspec compress-auto-no-edge-names 100
  (prop/for-all [e gen-raw-enrichment]
    (let [r (compression/compress-enrichment e :auto)]
      ;; :auto collapses forms to just qn/id/staleness/relation-summary,
      ;; so no :callers / :callees / :name fields should remain.
      (every? (fn [f]
                (and (not (contains? f :callers))
                     (not (contains? f :callees))
                     (not (contains? f :implements))
                     (not (contains? f :name))))
              (:forms r)))))

;; -----------------------------------------------------------------------------
;; Invariant D: compress-enrichment :minimal never includes :content
;; -----------------------------------------------------------------------------

(tc/defspec compress-minimal-no-content 100
  (prop/for-all [e gen-raw-enrichment]
    (let [r (compression/compress-enrichment e :minimal)]
      (every? #(not (contains? % :content)) (:forms r)))))

;; -----------------------------------------------------------------------------
;; Invariant E: qualify-form-names is idempotent when ns is nil
;;   (qualify-form-names nil names) = (qualify-form-names nil (qualify-form-names nil names))
;; -----------------------------------------------------------------------------

(tc/defspec qualify-form-names-nil-idempotent 100
  (prop/for-all [names gen-outline-forms]
    (let [once (qualify-form-names* nil names)
          twice (qualify-form-names* nil once)]
      (= once twice (vec names)))))

;; =============================================================================
;; Golden tests — :auto, :full, and :truncated? path
;; =============================================================================

(defmacro ^:private with-enrich-mocks
  [& body]
  `(with-redefs
     [interceptors/query-memory
      (fn [tags# _proj# & _opts#]
        (let [qn-tag# (some #(when (str/starts-with? % "qn:") %) tags#)]
          (cond
            qn-tag# (filterv #(some (fn [t#] (= t# qn-tag#)) (:tags %))
                              [mock-snippet-a mock-snippet-b])
            (some #{"carto"} tags#) [mock-snippet-a mock-snippet-b]
            :else [])))

      interceptors/find-carto-snippets-for-file
      (fn [_file# _proj#] [mock-snippet-a mock-snippet-b])

      interceptors/get-entry
      (fn [id#] (get mock-entry-full id#))

      interceptors/get-edges-from
      (fn [id#] (get mock-outgoing id# []))

      interceptors/get-edges-to
      (fn [id#] (get mock-incoming id# []))

      interceptors/dispatch-event!
      (fn [_ev#] nil)]

     ~@body))

(defn- value-type [v]
  (cond
    (nil? v)     :nil
    (string? v)  :string
    (number? v)  :number
    (boolean? v) :boolean
    (keyword? v) :keyword
    (map? v)     :map
    (vector? v)  :vector
    :else        :other))

(defn- run-enrich-after [mode]
  (let [interceptor (interceptors/carto-enrich-interceptor)
        after-fn    (:after interceptor)
        ctx         {:coeffects {:event [nil {:file "/src/shop/orders.clj"
                                              :scope "golden-project"
                                              :mode mode}]
                                 :carto-context {:snippets [mock-snippet-a mock-snippet-b]}}
                     :effects {}}
        result-ctx  (after-fn ctx)]
    (get-in result-ctx [:effects :carto-enrichment])))

(deftest-golden enriched-read-auto-mode
  "test/golden/carto-editing/enriched-read-auto.edn"
  (with-enrich-mocks
    (let [enrichment (run-enrich-after :auto)
          raw-forms  (:forms enrichment)
          compressed (compression/compress-enrichment enrichment :auto)
          form-keys  (when (seq (:forms compressed))
                       (set (mapcat keys (:forms compressed))))]
      {:top-level-keys (set (keys compressed))
       :mode           (:mode compressed)
       :form-count     (:form-count compressed)
       :compressed-form-keys form-keys
       :raw-form-count (count raw-forms)
       :stale-type     (value-type (:stale? compressed))
       :any-edge-names? (boolean
                          (some (fn [f]
                                  (or (contains? f :name)
                                      (contains? f :callers)))
                                (:forms compressed)))})))

(deftest-golden enriched-read-full-mode
  "test/golden/carto-editing/enriched-read-full.edn"
  (with-enrich-mocks
    (let [enrichment (run-enrich-after :full)
          compressed (compression/compress-enrichment enrichment :full)
          f1         (first (:forms compressed))]
      {:top-level-keys   (set (keys compressed))
       :mode             (:mode compressed)
       :form-count       (:form-count compressed)
       :first-form-keys  (when f1 (set (keys f1)))
       :has-content?     (boolean (:content f1))
       :has-staleness?   (contains? (or f1 {}) :staleness)
       :staleness-vals   (set (map :staleness (:forms compressed)))})))

(deftest-golden enriched-read-truncated
  "test/golden/carto-editing/enriched-read-truncated.edn"
  ;; Force the enrichment :after to overrun its budget by making a
  ;; downstream call (batch-get-edges-to) sleep well past enrich-budget-ms.
  ;; The interceptor wraps build-enrichment in a future with ws/deref-safe
  ;; and returns the truncated fallback on timeout.
  (with-enrich-mocks
    (with-redefs [interceptors/get-edges-to
                  (fn [_id]
                    (Thread/sleep 6000)
                    [])
                  interceptors/get-edges-from
                  (fn [_id]
                    (Thread/sleep 6000)
                    [])]
      (let [enrichment (run-enrich-after :auto)]
        {:truncated?     (:truncated? enrichment)
         :file-type      (value-type (:file enrichment))
         :has-forms-key? (contains? (or enrichment {}) :forms)
         :top-level-keys (set (keys (or enrichment {})))}))))

;; =============================================================================
;; Budget enforcement benchmark
;; =============================================================================

(defn- invalidate-all-caches! []
  (try
    (invalidate-snippet-cache!*)
    (catch Exception _ nil)))

(deftest budget-enforcement-benchmark
  (testing "carto-freshness :before phase respects snippet-query-budget-ms
            end-to-end when query-memory blocks indefinitely"
    (invalidate-all-caches!)
    (let [slow-query (fn [_tags _proj & _opts]
                       (Thread/sleep 5000)
                       [])
          freshness (interceptors/carto-freshness-interceptor)
          ctx       {:coeffects {:event [:file/read
                                         {:path "/src/budget/slow.clj"
                                          :scope "budget-project"}]}}
          start     (System/currentTimeMillis)
          result    (with-redefs-fn
                      {(resolve 'hive-carto.artisan.carto.apply.interceptors/query-memory)      slow-query
                       (resolve 'hive-carto.artisan.carto.apply.interceptors/file-content-hash) (fn [_] nil)
                       (resolve 'hive-carto.artisan.carto.apply.interceptors/dispatch-event!)   (fn [_] nil)}
                      (fn [] ((:before freshness) ctx)))
          elapsed   (- (System/currentTimeMillis) start)]
      (is (some? result) "chain returns a context even when memory is slow")
      (is (< elapsed 1700)
          (str "dispatch returned in " elapsed "ms — expected < 1700ms "
               "(snippet-query-budget-ms 1500 + 200ms slack). Proves the "
               "budget is actually enforced end-to-end."))
      ;; Clean up the background warm-up future that's still running
      (invalidate-all-caches!))))
