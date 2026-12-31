;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.cache-code-version-trifecta-test
  "The detector cache key carries the detector's CODE version.

   Before this, the key was detector-id + footprint params + corpus version:
   a reload of a detector namespace re-ran its register! with new code, and
   the cache kept serving the OLD code's rows as a :hit for the TTL. Now every
   register! stamps the entry with a fresh :code-version and build-cache-key
   folds it into :corpus-version, so a re-registration is a different key.

   Subject `rekeys-after-reregistrations`: register a probe detector, take its
   cache key, re-register it `n` more times, and answer how many DISTINCT keys
   were seen. Correct code answers n+1 for every n."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.detectors.cache :as dcache]
            [hive-carto.cartography.detectors.core :as detectors]))

(def ^:private probe-key ::code-version-probe)

(defn- probe-entry []
  {:name        "code-version-probe"
   :description "re-registered to simulate a namespace reload"
   :run-fn      (fn [_] [])
   :footprint   {:params-keys #{:scope}}})

(defn rekeys-after-reregistrations
  "Register the probe, then re-register it `n` times; return the number of
   distinct detector cache keys built for one fixed scope + params along the
   way. The probe is unregistered afterwards."
  [n]
  (try
    (detectors/register! probe-key (probe-entry))
    (let [key-now #(dcache/build-cache-key probe-key "code-version-scope" {:scope "code-version-scope"})
          first-k (key-now)
          later   (doall (for [_ (range n)]
                           (do (detectors/register! probe-key (probe-entry))
                               (key-now))))]
      (count (distinct (cons first-k later))))
    (finally
      (detectors/unregister! probe-key))))

(deftrifecta rekeys-after-reregistrations
  hive-carto.cartography.detectors.cache-code-version-trifecta-test/rekeys-after-reregistrations
  {:golden-path "test/golden/carto/detector-cache-code-version.edn"
   :cases       {:no-reload    0
                 :one-reload   1
                 :many-reloads 5}
   :gen         (gen/choose 0 6)
   :pred        pos-int?
   :num-tests   30
   :mutations
   [["key-ignores-code-version" (fn [_n] 1)]
    ["only-first-reload-rekeys" (fn [n] (min 2 (inc n)))]]})

(deftest a-reregistration-changes-the-code-version
  (try
    (let [v1 (:code-version (detectors/register! probe-key (probe-entry)))
          v2 (:code-version (detectors/register! probe-key (probe-entry)))]
      (testing "every registration stamps a new, increasing code version"
        (is (some? v1))
        (is (< v1 v2))
        (is (= v2 (detectors/detector-code-version probe-key))))
      (testing "the code version rides in the cache key"
        (is (= 2 (rekeys-after-reregistrations 1)))))
    (finally
      (detectors/unregister! probe-key)))
  (testing "an unregistered detector has no code version"
    (is (nil? (detectors/detector-code-version ::never-registered)))))
