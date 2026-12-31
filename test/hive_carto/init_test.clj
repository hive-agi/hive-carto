(ns hive-carto.init-test
  "W0 contract tests for the hive-carto IAddon. Designed to pass in BOTH
   classpath configurations:
     - plain deps.edn  (hive-knowledge ABSENT) — the cold gate: proves graceful
       degrade (initialize! -> success? false, tools -> [], health :degraded).
     - -Sdeps local.deps.edn combo (hive-knowledge PRESENT) — proves resolution.
   Reachability-dependent assertions branch on init/carto-reachable?."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [hive-addon.protocol :as proto]
            [hive-addon.schema :as asch]
            [hive-dsl.result :as r]
            [hive-carto.init :as init]))

;; Manifest schema composed from hive-addon.schema's value-object registry
;; (:addon/id, :addon/type, :addon/capabilities resolve via asch/registry).
(def manifest-schema
  [:map {:closed false}
   [:addon/id :addon/id]
   [:addon/kind keyword?]
   [:addon/type :addon/type]
   [:addon/init-ns :string]
   [:addon/init-fn :string]
   [:addon/dependencies [:set :addon/id]]
   [:addon/capabilities :addon/capabilities]
   [:addon/description :string]])

(defn- load-manifest []
  (some-> (io/resource "META-INF/hive-addons/hive-carto.edn")
          slurp
          edn/read-string))

(deftest addon-satisfies-iaddon
  (testing "make-addon returns an IAddon-satisfying instance"
    (is (proto/addon? (init/make-addon)))))

(deftest manifest-loads-and-validates
  (testing "manifest resource loads and validates against hive-addon.schema malli"
    (let [m (load-manifest)]
      (is (some? m) "manifest resource is on the classpath")
      (is (asch/validate manifest-schema m)
          (str "manifest violates schema: "
               (pr-str (asch/humanize-errors manifest-schema m))))
      (is (= "hive.carto" (:addon/id m)))
      (is (= #{"hive.knowledge"} (:addon/dependencies m)))
      (is (= "hive-carto.carto-init" (:addon/init-ns m)))
      (is (= "addon-ctor" (:addon/init-fn m))))))

(deftest addon-contract-conforms
  (testing "the reify's pure contract outputs validate (asch/validate-addon)"
    (is (r/ok? (asch/validate-addon (init/make-addon))))))

(deftest initialize-idempotent-and-graceful
  (testing "initialize! never throws; valid InitResult; idempotent/degrades"
    (let [a  (init/make-addon)
          r1 (proto/initialize! a {})
          r2 (proto/initialize! a {})]
      (is (boolean? (:success? r1)))
      (is (boolean? (:success? r2)))
      (if (init/carto-reachable?)
        (do (is (:success? r1) "reachable -> success")
            (is (:already-initialized? r2) "second call is idempotent"))
        (do (is (false? (:success? r1)) "absent -> graceful failure, no throw")
            (is (false? (:success? r2)) "still graceful on re-call"))))))

(deftest tools-returns-seq
  (testing "tools returns a sequence (empty when hive-knowledge absent)"
    (is (sequential? (proto/tools (init/make-addon))))))

(deftest health-reflects-reachability
  (testing "health is a valid report; a fresh (uninitialized) addon is :degraded"
    (let [h (proto/health (init/make-addon))]
      (is (contains? proto/health-statuses (:status h)))
      (is (= :degraded (:status h))))))

(deftest init-as-addon-graceful
  (testing "init-as-addon! never throws; nil when the host registry is absent"
    (let [res (init/init-as-addon!)]
      (is (or (nil? res) (map? res))))))
