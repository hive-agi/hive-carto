(ns hive-carto.cartography.handlers.polyglot-failure-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.handlers.polyglot :as poly]
            [hive-carto.cartography.handlers.scan-state :as state]))

(defn failing-dispatch
  "Submission and worker paths use only injected ports; retain terminal identity."
  [{:keys [failure skip-terminal?]}]
  (let [live (atom {"p" {:status :queued :scan-id "sid"}})
        durable (atom {:status :queued :scan-id "sid"})
        persist (fn [_ row] (reset! durable row))
        terminal (fn [pid sid message]
                   (when-not skip-terminal?
                     (state/terminalize-failed!* live persist pid sid message)))
        ctx {:action :index :project-id "p" :project-dir "/tmp"}
        worker {:claim-queued! (fn [_ _] {:claimed? true})
                :scan-running? (fn [_] false)
                :seed-running! (fn [_]
                                 (when (= failure :seed)
                                   (throw (ex-info "seed failed" {}))))
                :reset-progress! (fn [_]
                                   (when (= failure :cancel)
                                     (throw (InterruptedException. "cancelled"))))
                :execute! (fn [_] {:report {:forms 1 :files 1}})
                :finalize-scope! (fn [pid _] (swap! live update pid assoc :status :done))
                :terminalize-failed! terminal}
        dispatch {:plan (fn [_] ctx)
                  :claim-if-idle! (fn [_ _] {:scan-id "sid"})
                  :submit! (fn [thunk]
                             (if (= failure :submit)
                               (throw (ex-info "executor rejected" {}))
                               (thunk)))
                  :run-planned-scan! (fn [c sid]
                                       (poly/run-planned-scan!* worker c sid))
                  :execute! (fn [_] nil)
                  :terminalize-failed! terminal}
        result (try (poly/handle-scan-polyglot* dispatch {"scope" "/tmp"})
                    (catch InterruptedException _ {:text "interrupted"})
                    (catch clojure.lang.ExceptionInfo _ {:text "worker failed"}))]
    (Thread/interrupted)
    {:status (:status (get @live "p"))
     :durable-status (:status @durable)
     :scan-id (:scan-id (get @live "p"))
     :response (:text result)}))

(deftrifecta failing-polyglot-worker-terminalizes
  hive-carto.cartography.handlers.polyglot-failure-test/failing-dispatch
  {:golden-path "test/golden/cartography/failing-polyglot-worker-terminalizes.edn"
   :cases {:submit {:failure :submit} :seed {:failure :seed}
           :cancel {:failure :cancel}}
   :pred (fn [{:keys [status durable-status scan-id]}]
           (and (= :error status) (= :error durable-status) (= "sid" scan-id)))
   :property-type :pred
   :gen (gen/elements [{:failure :submit} {:failure :seed} {:failure :cancel}])
   :num-tests 20
   :mutations [["skip-worker-terminal" (fn [_ input]
                                           (failing-dispatch (assoc input :skip-terminal? true)))]]})

(deftest failure-does-not-leave-queue-or-running
  (doseq [failure [:submit :seed :cancel]]
    (let [result (failing-dispatch {:failure failure})]
      (is (= :error (:status result)))
      (is (= :error (:durable-status result))))))
