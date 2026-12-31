(ns hive-carto.cartography.formulas.emit.qa
  (:require [hive-shape.emit.code :as shape]
            [hive-carto.cartography.formulas.emit.qa.ctx :as ctx]
            [hive-carto.cartography.formulas.emit.qa.facets :as facets]
            [hive-carto.cartography.formulas.emit.names :as names]))

(declare qa-method-suite-forms qa-manifest-forms test-ns-requires)

(defn- checked-facet
  "Facet result whose manifest rows are cross-checked against the test vars its
   form defines. Throws ::facet-manifest-mismatch when they disagree."
  [facet-key method-ctx]
  (let [{:keys [test-vars manifest] :as result} (facets/qa-facet facet-key method-ctx)
        declared (into #{} (map #(str (:test-ns method-ctx) "/" %)) test-vars)
        cited (into #{} (map :test-var) manifest)]
    (if (= declared cited)
      result
      (throw (ex-info "facet manifest does not match its emitted test vars"
                      {::facet-manifest-mismatch facet-key
                       :only-declared (vec (remove cited declared))
                       :only-cited (vec (remove declared cited))})))))

(defn qa-method-suite-forms
  "Emitted QA forms for one method, in facet order."
  [bindings names registry-plan method]
  (let [method-ctx (ctx/method-ctx bindings names registry-plan method)]
    (into []
          (mapcat #(:forms (checked-facet % method-ctx)))
          facets/facet-order)))

(defn lawful-adapters
  "Adapters of `bindings` that declare `:kind :non-throwing`, key-sorted. Only an
   explicit declaration makes an adapter lawful: a missing or unknown :kind is a
   throwing stub, so substitutability is never claimed by default."
  [bindings]
  (->> (:adapters bindings)
       (filter #(= :non-throwing (:kind %)))
       (sort-by :key)
       vec))

(defn throwing-adapters
  "Adapters of `bindings` that are not declared lawful, key-sorted. They keep the
   explicit :test/lsp skip and are listed as needing review."
  [bindings]
  (let [lawful (into #{} (map :key) (lawful-adapters bindings))]
    (->> (:adapters bindings)
         (remove #(contains? lawful (:key %)))
         (sort-by :key)
         vec)))

(defn lsp-plan-rows
  "Planned (never observed) :test/lsp rows: one per method x lawful adapter, in
   method then adapter-key order. The rows name the relation each adapter must
   satisfy against the port contract; they cite no test var until one is emitted."
  [bindings]
  (let [lawful (lawful-adapters bindings)]
    (into []
          (for [method (:methods bindings)
                adapter lawful]
            (array-map :facet :test/lsp
                       :method (names/method-kw method)
                       :adapter (:key adapter)
                       :relation :behavior-argument-result
                       :status :planned)))))

(defn lsp-facet-status
  "Judge one :test/lsp facet from observed per-adapter evidence.
   `reference` is {:result v}, the port-contract oracle; `observations` is a
   seq of {:adapter k :result v} or {:adapter k :threw msg}. Every adapter keeps
   its own evidence row, so one divergent adapter (or one that throws) refutes
   the facet and cannot be averaged away by the others agreeing. A row that
   carries a :threw never agrees, even if it also carries a matching :result.
   No observations is :unobserved, never :confirmed."
  [reference observations]
  (let [rows (mapv (fn [{:keys [adapter] :as obs}]
                     (let [agrees? (and (contains? obs :result)
                                        (not (contains? obs :threw))
                                        (= (:result reference) (:result obs)))]
                       (cond-> (array-map :adapter adapter
                                          :agrees? (boolean agrees?))
                         (contains? obs :result) (assoc :result (:result obs))
                         (contains? obs :threw) (assoc :threw (:threw obs)))))
                   (sort-by :adapter observations))
        divergent (into [] (comp (remove :agrees?) (map :adapter)) rows)]
    (array-map :status (cond (empty? rows) :unobserved
                             (seq divergent) :refuted
                             :else :confirmed)
               :divergent divergent
               :observed rows)))

(defn qa-manifest-forms
  "Closed, compiler-owned plan for emitted target tests; never observed evidence.
   Adapters declared `:kind :non-throwing` get planned :test/lsp rows under
   :lsp-plan (one per method x adapter, carrying :adapter); they are not :tests
   rows because no test var is emitted for them yet. Every other adapter stays
   under the explicit :test/lsp skip."
  [bindings names registry-plan]
  (let [tests (into []
                    (mapcat
                     (fn [method]
                       (let [method-ctx (ctx/method-ctx bindings names
                                                        registry-plan method)]
                         (mapcat #(:manifest (checked-facet % method-ctx))
                                 facets/facet-order))))
                    (:methods bindings))
        adapters (into (sorted-set) (map :key) (throwing-adapters bindings))
        lsp-plan (lsp-plan-rows bindings)
        skip (cond
               (seq adapters) (array-map :reason :throwing-adapter-stubs
                                         :adapters adapters)
               (seq (:adapters bindings)) nil
               :else (array-map :reason :no-production-alternative))
        manifest (cond-> (array-map :version 2
                                    :formula :dip-port
                                    :status :planned
                                    :planned-cases facets/generative-cases
                                    :cover-anchor-kind :materialized-file
                                    :subject-kind :qualified-var
                                    :tests tests)
                   (seq lsp-plan) (assoc :lsp-plan lsp-plan)
                   true (assoc :skips (if skip
                                        (array-map :test/lsp skip)
                                        (array-map))))]
    [(shape/code (def formula-test-manifest ~manifest))]))

(defn- merge-require-specs
  "Union require specs by :ns: first :as wins, :refer sorted-distinct."
  [specs]
  (->> specs
       (group-by :ns)
       (map (fn [[ns-str group]]
              (let [alias (some :as group)
                    refers (vec (sort (distinct (mapcat :refer group))))]
                (cond-> {:ns ns-str}
                  alias (assoc :as alias)
                  (seq refers) (assoc :refer refers)))))
       (sort-by :ns)
       vec))

(def test-ns-requires
  (merge-require-specs (mapcat facets/facet-requires facets/facet-order)))
