(ns hive-carto.cartography.coordinate-delete-recife-test
  "Bounded intended-state model for duplicate-safe coordinate delete.
   This verifies the safety law; implementation behavior remains covered by the
   pure structural trifecta and handler transport tests."
  (:require [clojure.test :refer [deftest is]]
            [hive-recife.core :as model-check]
            [recife.core :as r]
            [recife.helpers :as rh]))

(def ^:private initial-state
  {::first-present?  true
   ::second-present? true
   ::deleted?        false
   ::heartbeat       false})

(r/defproc coordinate-delete
  {:procs #{:editor}
   :local {:pc ::step}}
  {[::step {:action #{:delete-first :delete-second :miss}}]
   (fn [{:keys [action] :as db}]
     (if (::deleted? db)
       ;; Keep the bounded model live after an edit; the heartbeat is unrelated
       ;; to content and prevents TLC from treating a completed edit as deadlock.
       (update db ::heartbeat not)
       (case action
         :delete-first  (assoc db ::first-present? false ::deleted? true)
         :delete-second (assoc db ::second-present? false ::deleted? true)
         :miss          db)))})

(rh/definvariant non-target-duplicate-survives
  [db]
  (if (::deleted? db)
    (not= (::first-present? db) (::second-present? db))
    true))

(defn- coordinate-delete-safety-spec []
  {:name       ::coordinate-delete-safety
   :init-state initial-state
   :components [coordinate-delete non-target-duplicate-survives]
   :safety     ["non-target-duplicate-survives"]
   :liveness   []})

(deftest coordinate-delete-model-preserves-the-other-duplicate
  (let [result (model-check/check! (coordinate-delete-safety-spec))]
    (is (= :ok (:status result)) (pr-str result))))
