(ns hive-carto.init-load-error-test
  "CARTO-ADDON-LOADGUARD: when resolving carto's entry point THROWS (a compile
   error in a cartography ns), the cause is logged and carried by health,
   instead of being swallowed into a bare 'unreachable'.

   The resolver is injected through `make-addon` / `init-as-addon!` opts, so
   no var is redefined."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-addon.protocol :as proto]
            [hive-carto.init :as init]
            [taoensso.timbre :as timbre]))

(def ^:private compile-break
  "A resolver standing in for a cartography ns that fails to compile."
  (fn [_sym]
    (throw (ex-info "Syntax error compiling at (handlers/core.clj:12:3). Unable to resolve symbol: scan"
                    {}))))

(defn- logged-during
  "Every [level message] timbre logged while `f` ran."
  [f]
  (let [logged (atom [])]
    (timbre/with-merged-config
      {:appenders {::capture {:enabled?  true
                              :min-level :warn
                              :fn        (fn [data]
                                           (swap! logged conj [(:level data)
                                                               (force (:msg_ data))]))}}}
      (f))
    @logged))

(deftest init-as-addon-logs-the-namespace-and-the-cause
  (let [warns (->> (logged-during #(init/init-as-addon! {:resolve-fn compile-break}))
                   (filter (comp #{:warn} first))
                   (map second))]
    (is (= 1 (count warns)) "exactly one WARN for the failed load")
    (is (str/includes? (first warns) "hive-carto.cartography.tools")
        "the WARN names the namespace that failed to load")
    (is (str/includes? (first warns) "Unable to resolve symbol: scan")
        "the WARN carries the exception message")))

(deftest health-carries-the-load-error-next-to-the-unreachable-status
  (let [h   (proto/health (init/make-addon {:resolve-fn compile-break}))
        err (get-in h [:details :load-error])]
    (is (= :degraded (:status h)))
    (is (= "hive-knowledge carto entry points unreachable" (get-in h [:details :reason])))
    (is (= "hive-carto.cartography.tools" (:ns err)))
    (is (str/includes? (:message err) "Unable to resolve symbol: scan"))
    (is (= "clojure.lang.ExceptionInfo" (:class err)))))

(deftest initialize-reports-the-cause
  (let [r (proto/initialize! (init/make-addon {:resolve-fn compile-break}) {})]
    (is (false? (:success? r)))
    (is (some #(str/includes? % "Unable to resolve symbol: scan") (:errors r)))))

(deftest an-absent-entry-point-is-unreachable-without-a-load-error
  (testing "a resolver that answers nil (absent, nothing threw) reports no cause"
    (let [h (proto/health (init/make-addon {:resolve-fn (constantly nil)}))]
      (is (= :degraded (:status h)))
      (is (not (contains? (:details h) :load-error))))))

(deftest a-reachable-entry-point-is-healthy-once-initialized
  (let [a (init/make-addon {:resolve-fn (constantly #'clojure.core/vector)})]
    (is (true? (:success? (proto/initialize! a {}))))
    (is (= :ok (:status (proto/health a))))))
