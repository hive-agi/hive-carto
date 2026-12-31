(ns hive-carto.cartography.graph-write-health-test
  (:require [clojure.test :refer [deftest is]]
            [hive-carto.artisan.action-algebra.commit :as commit]
            [hive-carto.carto-editing.reprojection-owed :as owed]
            [hive-carto.cartography.slots :as slots]
            [hive-carto.runtime.ports :as ports]))

(defn- write-graph! []
  (slots/transact! :carto [{:kg-edge/id "test-edge"}]))

(defn- edit-project! [file]
  (binding [commit/*scan-files!* (fn [_] (write-graph!) {:edges 1})]
    (commit/refresh-carto-kg! [file] "graph-write-health-test")))

(defn- timeout-test-bindings []
  ;; Also runs red against the old unbounded writer.
  (into {} (keep (fn [[sym value]]
                   (when-let [v (ns-resolve 'hive-carto.cartography.slots sym)]
                     [v value])))
        {'*graph-write-state* (atom {}) '*graph-write-timeout-ms* 500}))

(deftest a-stuck-store-does-not-hold-a-second-edit-and-can-recover
  (let [file "/tmp/graph-write-health-test.clj"
        entered (promise)
        release (promise)
        calls (atom [])]
    (try
      (with-bindings (timeout-test-bindings)
        (ports/with-ports {:kg/slot-transact!
                           (fn [_ tx]
                             (swap! calls conj [tx (.isVirtual (Thread/currentThread))])
                             (deliver entered true)
                             @release)}
          (let [first-edit (future (edit-project! file))]
            (try
              (is (= true (deref entered 3000 ::timeout)))
              (is (seq (:errors (deref first-edit 3000 ::timeout))))
              (let [second-edit (future (edit-project! file))]
                (is (seq (:errors (deref second-edit 900 ::timeout)))))
              (is (= [[[{ :kg-edge/id "test-edge"}] false]] @calls))
              (is (owed/owed? file))
              (finally (deliver release :ok)))
            (when-let [recheck (ns-resolve 'hive-carto.cartography.slots 'probe-graph-write!)]
              (is (= :ready (recheck 3000))))
            (is (= :ok (write-graph!)))
            (is (= 2 (count @calls))))))
      (finally (deliver release :ok) (owed/clear! [file])))))

(deftest status-names-a-stuck-store-and-its-owed-file
  (let [file "/tmp/carto-graph-status.clj"
        entered (promise)
        release (promise)
        status (requiring-resolve 'hive-carto.cartography.handlers.queries/handle-status)
        payload (requiring-resolve 'hive-carto.cartography.handlers.common/result-payload)
        hydrate (requiring-resolve 'hive-carto.cartography.handlers.scan-state/hydrate-scope-bucket!)
        tiers (requiring-resolve 'hive-carto.cartography.api/tracked-by-tier)]
    (binding [slots/*graph-write-state* (atom {}) slots/*graph-write-timeout-ms* 500]
      (ports/with-ports {:kg/slot-transact! (fn [& _] (deliver entered true) @release)}
        (try
          (let [edit (future (edit-project! file))]
            (is (= true (deref entered 3000 ::timeout)))
            (is (seq (:errors (deref edit 3000 ::timeout)))))
          (with-redefs-fn {hydrate (constantly nil) tiers (constantly nil)}
            (fn []
              (let [{:keys [store stuck-since owed-files]}
                    (:graph-store (payload (status {:scope "graph-write-health-test"})))]
                (is (= "carto" store))
                (is (re-matches #".+Z" (or stuck-since "")))
                (is (= [file] (mapv :file owed-files))))))
          (finally (deliver release :ok)
                   (slots/probe-graph-write! 3000)
                   (owed/clear! [file])))))))
