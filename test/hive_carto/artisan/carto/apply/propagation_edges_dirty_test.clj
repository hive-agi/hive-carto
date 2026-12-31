(ns hive-carto.artisan.carto.apply.propagation-edges-dirty-test
  "edges-dirty reconcile chain: emit gate, pure callee derivation,
   qualified-name normalization, slot-native edge write dedup
   (an earlier bug report / 20260717193455-64e347a6)."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.carto-editing.write-diff :as wdiff]
            [hive-carto.artisan.carto.apply.propagation :as prop]
            [hive-carto.artisan.carto.apply.propagation.common :as pcommon]
            [hive-carto.artisan.carto.apply.propagation.store :as pstore]
            [hive-carto.cartography.config :as carto-config]
            [hive-carto.runtime.ports :as ports]))

(def ^:private usages
  [{:from 'my.ns :from-var 'f :to 'other.ns :name 'g}
   {:from 'my.ns :from-var 'f :to 'my.ns :name 'helper}
   {:from 'my.ns :from-var 'f :to 'my.ns :name 'f}
   {:from 'my.ns :from-var 'other-fn :to 'x.y :name 'z}
   {:from 'not.my.ns :from-var 'f :to 'a.b :name 'c}])

(deftest emit-gate-fires-on-body-only-change
  (testing "edges-dirty is emitted for changed forms even with NO sig changes"
    (let [evs   (wdiff/build-propagation-events "/x/y.clj" ["my-fn"] {} "pid")
          dirty (some #(when (= :carto/edges-dirty (first %)) (second %)) evs)]
      (is (some? dirty) "body-only edit must reconcile edges (callee set may change)")
      (is (= ["my-fn"] (:changed-fns dirty)))
      (is (= "pid" (:scope dirty)) "handler-compatible :scope key present")
      (is (= "pid" (:project-id dirty)) "legacy :project-id key preserved"))))

(deftest callees-from-usages-filters-and-derives
  (is (= [{:ns "other.ns" :fn "g"} {:ns "my.ns" :fn "helper"}]
         (pcommon/callees-from-usages usages "my.ns" "f"))
      "own-fn rows only; self-recursion and other files' rows dropped"))

(deftest add-carto-edge-dedup-guard
  ;; Installs a PORT rather than redefining `resolve-fn` by symbol: the store
  ;; is reached through `cartography.slots`, and stubbing the old host symbol
  ;; stopped intercepting the moment that reference moved behind the seam.
  (let [txs (atom [])
        tx! (fn [slot tx] (swap! txs conj [slot tx]))]
    (testing "existing (from,to,relation,scope) edge -> :exists, no transact"
      (ports/with-ports {:kg/slot-query     (fn [_ _ & _] [[42]])
                         :kg/slot-transact! tx!}
        (is (= :exists (pstore/add-carto-edge! {:from "a" :to "b"
                                                :relation :depends-on :scope "p"})))
        (is (empty? @txs))))
    (testing "absent edge -> :added, transacts into the :carto slot"
      (ports/with-ports {:kg/slot-query     (fn [_ _ & _] [])
                         :kg/slot-transact! tx!}
        (is (= :added (pstore/add-carto-edge! {:from "a" :to "b"
                                               :relation :depends-on :scope "p"})))
        (is (= :carto (ffirst @txs)))
        (let [row (first (second (first @txs)))]
          (is (= "a" (:kg-edge/from row)))
          (is (= "b" (:kg-edge/to row)))
          (is (= "p" (:kg-edge/scope row))))))))

(deftest handle-edges-dirty-normalizes-qualified-changed-fns
  (let [seen-qns (atom [])
        txs      (atom [])
        entered  (promise)
        release  (promise)
        ids      {"my.ns/f" "eid-f" "other.ns/g" "eid-g" "my.ns/helper" "eid-h"
                  "my.ns/P" "eid-p"}]
    (with-redefs [pcommon/fresh-file-analysis
                  (fn [_] {:var-usages usages :namespace-definitions [{:name 'my.ns}]})
                  hive-carto.cartography.config/resolve-scope-or-pwd (fn [s] (or s "p"))
                  hive-carto.artisan.carto.apply.propagation/resolve-entry-id-for-qname
                  (fn [qn _] (swap! seen-qns conj qn) (get ids qn))
                  hive-carto.artisan.carto.apply.propagation.edges/project-impls
                  (fn [& _] [{:impl-ns 'my.ns :impl-name 'f
                             :protocol-ns 'my.ns :protocol-name 'P}])]
      (ports/with-ports {:kg/slot-query (fn [_ _ [_ rel]]
                                         (case rel :depends-on [[42]] :implements [[43]] []))
                         :kg/slot-transact! (fn [slot tx]
                                              (swap! txs conj [slot tx])
                                              (deliver entered true)
                                              @release)}
        (let [done (prop/handle-edges-dirty {:file "/x/my_ns.clj"
                                            :changed-fns ["my.ns/f"] :scope "p"})]
          (try
            (is (= true (deref entered 5000 ::timeout)))
            (finally (deliver release true)))
          (is (not= ::timeout (deref done 5000 ::timeout)))
          (is (some #{"my.ns/f"} @seen-qns))
          (is (= 1 (count @txs)))
          (let [[slot rows] (first @txs)]
            (is (= :carto slot))
            (is (= #{[:db/retractEntity 42] [:db/retractEntity 43]}
                   (set (filter vector? rows))))
            (is (= #{["eid-g" :depends-on] ["eid-h" :depends-on] ["eid-p" :implements]}
                   (set (map (juxt :kg-edge/to :kg-edge/relation) (filter map? rows)))))
            (is (every? #(= "eid-f" (:kg-edge/from %)) (filter map? rows)))))))))
