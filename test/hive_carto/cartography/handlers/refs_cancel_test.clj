(ns hive-carto.cartography.handlers.refs-cancel-test
  (:require [clojure.test :refer [deftest is]]
            [hive-carto.cartography.admission :as admission]
            [hive-carto.cartography.handlers.refs :as refs]
            [hive-carto.carto-editing.bridges :as bridges]
            [hive-carto.carto-editing.kondo-cache :as kc]))

(def ^:private own-paths
  "The paths this test analyses."
  ["path-one" "path-two"])

(defn- resolver-for-own-paths
  "A `try-resolve` that answers `run` for a clj-kondo run over `own-paths`.
   Every other symbol and path gets what `real-resolve` answers: the redefined
   var is seen by all threads of the JVM, threads of other tests included."
  [real-resolve run]
  (fn [sym]
    (let [real (real-resolve sym)]
      (if (= 'clj-kondo.core/run! sym)
        (fn [{:keys [lint] :as opts}]
          (if (some #{(first lint)} own-paths)
            (run opts)
            (real opts)))
        real))))

(deftest live-refs-releases-permit-after-cancelled-analysis
  (let [token (admission/new-token)
        analyzed (atom [])
        fake-run (fn [{:keys [lint]}]
                   (swap! analyzed conj (first lint))
                   (when (= 1 (count @analyzed)) (admission/cancel! token))
                   {:analysis {:var-usages [] :var-definitions []
                               :namespace-usages [] :namespace-definitions []}})]
    (binding [admission/*cancel-token* token]
      (with-redefs [bridges/try-resolve (resolver-for-own-paths bridges/try-resolve fake-run)]
        (kc/analyze ["path-of-another-test"])
        (is (= :carto/cancelled
               (try (#'refs/live-report own-paths "foo/bar")
                    (catch clojure.lang.ExceptionInfo e (:tag (ex-data e))))))
        (is (= ["path-one"] @analyzed))))
    (is (= 2 (.availablePermits ^java.util.concurrent.Semaphore
                                @(ns-resolve 'hive-carto.cartography.handlers.refs 'live-bulkhead))))))
