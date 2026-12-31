;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.golden-test
  "Golden/characterization tests for carto-editing interceptors and propagation.

   Pins the response shapes of:
   1. carto-enrich-interceptor  — enriched read response structure
   2. handle-impact-warning     — warning message format
   3. carto-propagate-interceptor — propagation event vector shape

   Run with UPDATE_GOLDEN=true to regenerate snapshots after intentional changes.

   Golden files: test/golden/carto-editing/"
  (:require [clojure.string :as str]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.artisan.carto.apply.interceptors :as interceptors]
            [hive-carto.artisan.carto.apply.propagation.common :as propagation-common]))

;; =============================================================================
;; Deterministic mock data
;; =============================================================================

(def ^:private mock-snippet-a
  {:id      "entry-carto-001"
   :content "(defn process-order [order]\n  (validate order)\n  (persist! order))"
   :tags    ["carto" "ns:shop.orders" "form:defn" "vis:public"
             "qn:shop.orders/process-order" "scope:golden-project"]})

(def ^:private mock-snippet-b
  {:id      "entry-carto-002"
   :content "(defn validate [order]\n  (when-not (:id order) (throw ...)))"
   :tags    ["carto" "ns:shop.orders" "form:defn" "vis:public"
             "qn:shop.orders/validate" "scope:golden-project"]})

(def ^:private mock-snippet-private
  {:id      "entry-carto-003"
   :content "(defn- helper [x] (inc x))"
   :tags    ["carto" "ns:shop.orders" "form:defn" "vis:private"
             "qn:shop.orders/helper" "scope:golden-project"]})

(def ^:private mock-callers
  [{:id "caller-001" :name "shop.checkout/finalize" :ns "shop.checkout"
    :file "/src/shop/checkout.clj" :line 42 :fn "finalize"}
   {:id "caller-002" :name "shop.api/handle-post" :ns "shop.api"
    :file "/src/shop/api.clj" :line 88 :fn "handle-post"}
   {:id "caller-003" :name "shop.worker/process-batch" :ns "shop.worker"
    :file "/test/shop/worker.clj" :line 15 :fn "process-batch"}])

;; Deterministic edge data keyed by entry-id
(def ^:private mock-edges
  {"entry-carto-001" {:callers    [{:id "caller-001" :name "shop.checkout/finalize" :confidence 0.9}
                                   {:id "caller-002" :name "shop.api/handle-post" :confidence 0.85}]
                      :callees   [{:id "entry-carto-002" :name "shop.orders/validate" :confidence 0.9}]
                      :implements []}
   "entry-carto-002" {:callers    [{:id "entry-carto-001" :name "shop.orders/process-order" :confidence 0.9}]
                      :callees   []
                      :implements []}
   "entry-carto-003" {:callers    []
                      :callees   []
                      :implements []}})

(def ^:private mock-entry-full
  {"entry-carto-001" {:id "entry-carto-001" :staleness-alpha 1 :staleness-beta 9
                      :grounded-at "2026-04-01T10:00:00Z"
                      :tags (:tags mock-snippet-a)}
   "entry-carto-002" {:id "entry-carto-002" :staleness-alpha 3 :staleness-beta 7
                      :grounded-at "2026-03-28T08:00:00Z"
                      :tags (:tags mock-snippet-b)}
   "entry-carto-003" {:id "entry-carto-003" :staleness-alpha 1 :staleness-beta 1
                      :grounded-at nil
                      :tags (:tags mock-snippet-private)}})

;; =============================================================================
;; Mock infrastructure
;; =============================================================================

(defmacro ^:private with-enrich-mocks
  "Bind carto-enrich dependencies to deterministic fakes.
   Intercepts: query-memory, get-entry, get-edges-from, get-edges-to."
  [& body]
  `(with-redefs
     [;; Memory queries return our mock snippets by tag matching
      hive-carto.artisan.carto.apply.interceptors/query-memory
      (fn [tags# _proj# & _opts#]
        (let [qn-tag# (some #(when (str/starts-with? % "qn:") %) tags#)]
          (cond
            qn-tag# (filterv #(some (fn [t#] (= t# qn-tag#)) (:tags %))
                              [mock-snippet-a mock-snippet-b mock-snippet-private])
            (some #{"carto"} tags#)
            [mock-snippet-a mock-snippet-b mock-snippet-private]
            :else [])))

      ;; Find carto snippets for file — returns all mock snippets
      hive-carto.artisan.carto.apply.interceptors/find-carto-snippets-for-file
      (fn [_file# _proj#]
        [mock-snippet-a mock-snippet-b mock-snippet-private])

      ;; get-entry returns full entry with staleness data
      hive-carto.artisan.carto.apply.interceptors/get-entry
      (fn [id#] (get mock-entry-full id#))

      ;; get-edges-from returns outgoing edges
      hive-carto.artisan.carto.apply.interceptors/get-edges-from
      (fn [node-id#]
        (let [edges# (get mock-edges node-id#)]
          (mapv (fn [callee#]
                  {:kg-edge/from node-id#
                   :kg-edge/to (:id callee#)
                   :kg-edge/relation :depends-on
                   :kg-edge/confidence (:confidence callee#)})
                (:callees edges#))))

      ;; get-edges-to returns incoming edges
      hive-carto.artisan.carto.apply.interceptors/get-edges-to
      (fn [node-id#]
        (let [edges# (get mock-edges node-id#)]
          (mapv (fn [caller#]
                  {:kg-edge/from (:id caller#)
                   :kg-edge/to node-id#
                   :kg-edge/relation :depends-on
                   :kg-edge/confidence (:confidence caller#)})
                (:callers edges#))))

      ;; dispatch-event! is a no-op in tests
      hive-carto.artisan.carto.apply.interceptors/dispatch-event!
      (fn [_event#] nil)]

     ~@body))

;; =============================================================================
;; Helper: extract shape from data (key sets and value types)
;; =============================================================================

(defn- value-type
  "Return a keyword representing the type of a value for shape comparison."
  [v]
  (cond
    (nil? v)        :nil
    (string? v)     :string
    (number? v)     :number
    (boolean? v)    :boolean
    (keyword? v)    :keyword
    (map? v)        :map
    (vector? v)     :vector
    (sequential? v) :seq
    :else           :other))

(defn- extract-shape
  "Extract the structural shape of a map: {key -> value-type-keyword}.
   For nested maps, recurses one level."
  [m]
  (when (map? m)
    (into {}
          (map (fn [[k v]]
                 [k (if (map? v)
                      {:type :map :keys (set (keys v))}
                      (value-type v))]))
          m)))

;; =============================================================================
;; Golden 1: Enriched read response shape
;; =============================================================================

(deftest-golden enriched-read-shape
  "test/golden/carto-editing/enriched-read-shape.edn"
  (with-enrich-mocks
    (let [interceptor (interceptors/carto-enrich-interceptor)
          after-fn    (:after interceptor)
          ;; Simulate an :after context with a Clojure file read
          ctx         {:coeffects {:event [nil {:file "/src/shop/orders.clj"
                                                :scope "golden-project"}]}
                       :effects   {}}
          result-ctx  (after-fn ctx)
          enrichment  (get-in result-ctx [:effects :carto-enrichment])]
      ;; Pin the shape: key sets and value types at top level,
      ;; plus the shape of each form in the :forms vector
      {:top-level-keys (set (keys enrichment))
       :file-type      (value-type (:file enrichment))
       :stale-type     (value-type (:stale? enrichment))
       :form-count-type (value-type (:form-count enrichment))
       :form-count     (:form-count enrichment)
       :forms-type     (value-type (:forms enrichment))
       :first-form-shape (when (seq (:forms enrichment))
                           (extract-shape (first (:forms enrichment))))
       :all-form-keys  (when (seq (:forms enrichment))
                         (set (mapcat keys (:forms enrichment))))})))

;; =============================================================================
;; Golden 2: Impact warning format
;; =============================================================================

(deftest-golden impact-warning-format
  "test/golden/carto-editing/impact-warning-format.edn"
  ;; Test the pure formatting function directly with deterministic callers
  (let [warning (#'propagation-common/format-impact-warning
                  "shop.orders/process-order"
                  mock-callers)]
    {:warning-text warning
     :line-count   (count (str/split-lines warning))
     :has-header   (str/includes? warning "may need update:")
     :has-callers  (str/includes? warning "shop/checkout.clj:42")
     :caller-count (count (filter #(str/starts-with? (str/trim %) "-")
                                  (str/split-lines warning)))}))

;; =============================================================================
;; Golden 3: Propagation events shape
;; =============================================================================

(deftest-golden propagation-events-shape
  "test/golden/carto-editing/propagation-events-shape.edn"
  (with-enrich-mocks
    (let [;; Simulate a form diff: process-order changed with signature change
          file-path       "/src/shop/orders.clj"
          changed-fns     ["shop.orders/process-order"]
          sig-changes     {"shop.orders/process-order"
                           {:old {:name "process-order" :type :defn :arities [["order"]]}
                            :new {:name "process-order" :type :defn :arities [["order" "opts"]]}}}
          project-id      "golden-project"
          ;; Call the pure build-propagation-events function
          events          (#'interceptors/build-propagation-events
                            file-path changed-fns sig-changes project-id)]
      ;; Pin the event vector structure
      {:event-count        (count events)
       :event-types        (mapv first events)
       :snippet-stale-keys (when-let [e (first (filter #(= :carto/snippet-stale (first %)) events))]
                             (set (keys (second e))))
       :edges-dirty-keys   (when-let [e (first (filter #(= :carto/edges-dirty (first %)) events))]
                             (set (keys (second e))))
       :impact-warning-keys (when-let [e (first (filter #(= :carto/impact-warning (first %)) events))]
                              (set (keys (second e))))
       ;; Pin individual event data shapes
       :snippet-stale-data (when-let [e (first (filter #(= :carto/snippet-stale (first %)) events))]
                             (let [d (second e)]
                               {:file-type         (value-type (:file d))
                                :changed-forms-type (value-type (:changed-forms d))
                                :changed-forms-count (count (:changed-forms d))
                                :project-id-type   (value-type (:project-id d))}))
       :edges-dirty-data   (when-let [e (first (filter #(= :carto/edges-dirty (first %)) events))]
                             (let [d (second e)]
                               {:file-type        (value-type (:file d))
                                :changed-fns-type (value-type (:changed-fns d))
                                :old-sigs-type    (value-type (:old-sigs d))
                                :new-sigs-type    (value-type (:new-sigs d))
                                :project-id-type  (value-type (:project-id d))}))})))
