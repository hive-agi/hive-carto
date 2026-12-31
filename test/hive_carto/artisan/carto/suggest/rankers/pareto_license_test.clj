(ns hive-carto.artisan.carto.suggest.rankers.pareto-license-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.suggest.protocols :as p]
            [hive-carto.artisan.carto.suggest.rankers.pareto :as pareto]
            [hive-license.core :as license]
            [hive-license.crypto :as crypto]
            [hive-license.derive :as derive]))

(def ^:private weights
  (sorted-map :cohesion 0.25 :coupling-inv 0.25 :size 0.5))

(defn- signed-for [customer-id]
  (let [kp (crypto/generate-keypair)]
    (license/issue
     (:private kp)
     {:license/id (str "license-" customer-id)
      :license/customer-id customer-id
      :license/issued-at "2026-08-08T00:00:00Z"
      :license/expires-at "2027-08-08T00:00:00Z"
      :license/entitles #{"io.github.hive-agi:hive-carto"}
      :license/node-id nil
      :license/key-id "test-key"})))

(defn- stamp [signed]
  {:license/signed signed
   :license/sealed
   {:hive-carto/pareto-default-weights-v1
    (derive/seal signed pareto/pareto-weights-purpose (pr-str weights))}})

(deftest correct-license-unseals-kernel-constant
  (let [signed (signed-for "acme")]
    (is (= weights (pareto/licensed-default-weights (stamp signed))))
    (is (satisfies? p/IClusterRanker
                    (p/make-ranker {:type :pareto
                                    :license-stamp (stamp signed)})))))

(deftest wrong-or-tampered-license-cannot-recover-kernel-constant
  (let [acme (signed-for "acme")
        globex (signed-for "globex")
        acme-stamp (stamp acme)]
    (testing "a different signed license derives a different key"
      (is (thrown-with-msg?
           clojure.lang.ExceptionInfo #"cannot be recovered"
           (pareto/licensed-default-weights
            (assoc acme-stamp :license/signed globex)))))
    (testing "authenticated ciphertext rejects mutation"
      (is (thrown-with-msg?
           clojure.lang.ExceptionInfo #"cannot be recovered"
           (pareto/licensed-default-weights
            (update-in acme-stamp
                       [:license/sealed
                        :hive-carto/pareto-default-weights-v1]
                       #(str "A" %))))))))

(deftest a-build-without-a-stamp-ranks-with-equal-weights
  (is (= pareto/equal-weights (:weights (p/make-ranker {:type :pareto})))))

(deftest explicit-weights-remain-an-internal-test-and-development-seam
  (is (satisfies? p/IClusterRanker
                  (p/make-ranker {:type :pareto :weights weights}))))
