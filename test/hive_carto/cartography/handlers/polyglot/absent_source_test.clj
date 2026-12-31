(ns hive-carto.cartography.handlers.polyglot.absent-source-test
  "FX1-B1 (an earlier bug report, an earlier bug report):
   every polyglot provider answered :absent, yet the scope holds source in a
   language the tier reads. That is an analyzer that did not see the code, not
   an empty repository, so the scan must not finish :done. A scope with no
   such source still does."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.polyglot :as polyglot]
            [hive-carto.cartography.handlers.polyglot.background :as bg]
            [hive-carto.cartography.handlers.polyglot.leg :as leg]
            [hive-carto.cartography.scan.polyglot.absence :as absence]
            [hive-carto.cartography.scan.polyglot.cbm :as cbm]
            [hive-carto.cartography.scan.polyglot.ports :as ports]))

(defrecord Engine []
  ports/IPolyglotAnalyzer
  (-provider-id [_] :engine)
  (-available? [_] true)
  (-row-spec [_] cbm/row-spec)
  (-ensure-index! [_ dir _] {:handle dir :indexed? true})
  (-nodes [_ _] [])
  (-edges [_ _] []))

(def ^:private blind  {:provider :engine :status :absent :forms 0 :source-exts ["py"]})
(def ^:private empty* {:provider :engine :status :absent :forms 0})

(deftest the-leg-records-which-source-languages-are-present
  (let [dir (doto (java.io.File. (System/getProperty "java.io.tmpdir")
                                 (str "carto-absent-source-" (System/nanoTime)))
              (.mkdirs))]
    (spit (java.io.File. dir "app.py") "x = 1\n")
    (let [ctx (leg/plan {:scope (.getAbsolutePath dir) :routing :force
                         :analyzer (->Engine) :tiers []})]
      (is (= :index (:action ctx)))
      (is (= #{"py"} (:present ctx))
          "an engine-only scope still knows what source it holds"))))

(deftest all-absent-over-present-source-is-blind
  (testing "named: the analyzer and the languages it did not see"
    (let [b (absence/blind-absence blind)]
      (is (= [:engine] (:providers b)))
      (is (= ["py"] (:source-exts b)))
      (is (re-find #":engine" (:message b)))
      (is (re-find #"py" (:message b)))))
  (testing "no source of the tier's languages: a legitimately empty read"
    (is (nil? (absence/blind-absence empty*))))
  (testing "a provider that indexed something is not blind"
    (is (nil? (absence/blind-absence (assoc blind :status :ok :forms 3))))))

(deftest the-explicit-scan-errors-and-names-the-analyzer
  (let [r (polyglot/report->result blind)]
    (is (seq (:errors r)))
    (is (some #(re-find #":engine" %) (:errors r))))
  (is (empty? (:errors (polyglot/report->result empty*)))))

(deftest the-background-job-errors-and-names-the-analyzer
  (let [leg-report {:strategy :index :indexed? true :report blind}
        job        {:scan-id "s9" :scope "acme" :project-id "acme" :started-at 0}
        done       (bg/finish-job (bg/start-job {} job) "s9" leg-report 10)
        view       (bg/job-view (get done "s9") 10)]
    (is (= :error (bg/job-outcome leg-report)))
    (is (= "error" (:status view)))
    (is (re-find #":engine" (:note view))))
  (is (= :done (bg/job-outcome {:strategy :index :indexed? true :report empty*}))))
