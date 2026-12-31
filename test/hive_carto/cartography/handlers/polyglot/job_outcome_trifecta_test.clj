(ns hive-carto.cartography.handlers.polyglot.job-outcome-trifecta-test
  "`auto`'s polyglot leg runs in the background and its report lands in the
   job registry that `carto status` reads. A leg whose scan folded its
   providers to :crashed has looked at nothing, so its job must finish as
   :error, never :done."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.handlers.polyglot.background :as bg]
            [hive-test.trifecta :refer [deftrifecta]]))

(def reports
  [{:strategy :none :reason :leg-failed}
   {:strategy :none :reason :lane-full :message "full"}
   {:strategy :off}
   {:strategy :index :indexed? false :reason :analyzer-unavailable}
   {:strategy :index :indexed? true :report {:status :ok :forms 38}}
   {:strategy :index :indexed? true :report {:status :crashed :forms 0}}
   {:strategy :index :indexed? true :report {:status :refused :forms 0}}
   {:strategy :index :indexed? true :report {:status :absent :forms 0}}
   {:strategy :index :indexed? true :report {:status :absent :forms 0 :source-exts ["py"]}}
   {:strategy :index :indexed? true :report {:forms 3}}])

(deftrifecta job-outcome
  hive-carto.cartography.handlers.polyglot.background/job-outcome
  {:golden-path "test/golden/cartography/handlers/polyglot/job-outcome.edn"
   :cases       (into {} (map (fn [r] [(pr-str r) r])) reports)
   :gen         (gen/elements reports)
   :pred        #{:done :error}
   :num-tests   50
   :mutations   [["reason-only"      (fn [r] (if (contains? bg/failed-reasons (:reason r)) :error :done))]
                 ["refused-is-error" (fn [r] (if (or (contains? bg/failed-reasons (:reason r))
                                                     (#{:crashed :refused} (get-in r [:report :status])))
                                               :error :done))]]})

(deftest a-crashed-scan-finishes-its-job-as-error
  (let [job  {:scan-id "s1" :scope "acme" :project-id "acme" :started-at 0}
        jobs (bg/start-job {} job)]
    (testing "a leg that indexed but whose providers all crashed"
      (let [done (bg/finish-job jobs "s1" {:strategy :index :indexed? true
                                           :report {:status :crashed}} 10)]
        (is (= :error (get-in done ["s1" :status])))
        (is (= "error" (:status (bg/job-view (get done "s1") 10))))))
    (testing "a healthy leg still finishes :done"
      (is (= :done (get-in (bg/finish-job jobs "s1" {:strategy :index :indexed? true
                                                     :report {:status :ok}} 10)
                           ["s1" :status]))))))

(deftest an-absent-provider-finishes-done-with-a-visible-note
  (let [job  {:scan-id "s2" :scope "acme" :project-id "acme" :started-at 0}
        done (bg/finish-job (bg/start-job {} job) "s2"
                            {:strategy :index :indexed? true
                             :report {:status :absent :forms 0}} 10)
        view (bg/job-view (get done "s2") 10)]
    (is (= "done" (:status view)))
    (is (re-find #"nothing was indexed" (:note view)))
    (is (nil? (:note (bg/job-view (get (bg/finish-job (bg/start-job {} job) "s2"
                                                      {:strategy :index :indexed? true
                                                       :report {:status :ok :forms 3}} 10)
                                         "s2")
                                  10))))))
