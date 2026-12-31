(ns hive-carto.cartography.scan.render.manifest-test
  "The render parser addon is discoverable: its META-INF/hive-addons manifest
   is on the classpath, validates, and its constructor builds an IAddon that
   initializes and reports healthy, the way a host mounter drives it."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [hive-addon.protocol :as proto]
            [hive-addon.schema :as asch]
            [hive-dsl.result :as r]))

(def manifest-path "META-INF/hive-addons/hive-carto-render.edn")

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
  (some-> (io/resource manifest-path) slurp edn/read-string))

(defn- construct [m]
  (let [ctor (requiring-resolve (symbol (:addon/init-ns m) (:addon/init-fn m)))]
    (ctor {:addon/id (:addon/id m)})))

(deftest render-manifest-is-discoverable
  (let [m (load-manifest)]
    (testing "manifest resource is on the classpath and validates"
      (is (some? m))
      (is (asch/validate manifest-schema m)
          (pr-str (asch/humanize-errors manifest-schema m)))
      (is (= "hive.knowledge.render" (:addon/id m))))
    (testing "manifest id does not collide with another hive-addons resource name"
      (is (= 1 (count (enumeration-seq
                       (.getResources (.getContextClassLoader (Thread/currentThread))
                                      manifest-path))))))))

(deftest render-manifest-constructor-builds-a-live-addon
  (let [m     (load-manifest)
        addon (construct m)]
    (testing "constructor returns an IAddon whose id matches the manifest"
      (is (proto/addon? addon))
      (is (= (:addon/id m) (proto/addon-id addon)))
      (is (r/ok? (asch/validate-addon addon))))
    (testing "lifecycle: down before init, ok after, idempotent, down after shutdown"
      (is (= :down (:status (proto/health addon))))
      (is (:success? (proto/initialize! addon {})))
      (is (:already-initialized? (proto/initialize! addon {})))
      (is (= :ok (:status (proto/health addon))))
      (proto/shutdown! addon)
      (is (= :down (:status (proto/health addon)))))))
