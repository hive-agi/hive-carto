;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.footprint-params-keys-test
  "A detector's footprint :params-keys is its cache identity, so it names
   exactly the params its run-fn reads. Covers every registered detector whose
   run-fn destructures its params map; a run-fn that binds the map whole is out
   of reach of this check."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.detectors.all]
            [hive-carto.cartography.detectors.cache]
            [hive-carto.cartography.detectors.core :as detectors]))

(def ^:private post-run-keys
  @(resolve 'hive-carto.cartography.detectors.cache/post-run-keys))

(defn- run-fn-vars
  "{run-fn-value var} over every loaded detector namespace that defines run-fn."
  []
  (into {}
        (for [n     (all-ns)
              :when (re-find #"^hive-carto\.cartography\.detectors\." (str (ns-name n)))
              :let  [v (ns-resolve n 'run-fn)]
              :when (and v (bound? v))]
          [@v v])))

(defn- destructured-keys
  "Keyword set a run-fn var destructures from its params map, nil when it binds
   the map whole."
  [v]
  (let [arg (-> v meta :arglists first first)]
    (when (map? arg)
      (set (map keyword (:keys arg))))))

(defn- inspectable
  "[{:detector kw :reads #{..} :declared #{..}}] for each registered detector
   whose run-fn destructures its params."
  []
  (let [by-fn (run-fn-vars)]
    (for [{k :key} (detectors/list-detectors)
          :let     [kw    (keyword k)
                    rf    (:run-fn (detectors/get-detector kw))
                    reads (some-> (if (var? rf) rf (get by-fn rf))
                                  destructured-keys)]
          :when    reads]
      {:detector kw
       :reads    (set/difference reads post-run-keys)
       :declared (set (:params-keys (detectors/detector-footprint kw)))})))

(deftest the-walk-is-not-vacuous
  (is (<= 20 (count (inspectable)))))

(deftest a-read-param-separates-cache-keys
  (doseq [{:keys [detector reads]} (inspectable)
          p                        reads]
    (testing (str detector " " p)
      (is (not= (detectors/cache-key detector (assoc {:scope "s"} p ::a))
                (detectors/cache-key detector (assoc {:scope "s"} p ::b)))))))

(deftest every-declared-params-key-is-read
  (doseq [{:keys [detector reads declared]} (inspectable)]
    (testing (str detector)
      (is (empty? (set/difference declared reads))))))
