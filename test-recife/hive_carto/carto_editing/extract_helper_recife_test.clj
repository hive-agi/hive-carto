(ns hive-carto.carto-editing.extract-helper-recife-test
  (:require [clojure.test :refer [deftest is]]
            [hive-recife.core :as model-check]
            [recife.core :as r]
            [recife.helpers :as rh]))

(def ^:private initial-state
  {::phase             :initial
   ::target-present?   false
   ::local-definitions 5
   ::requires          0
   ::rewrites          0
   ::rolled-back?      false
   ::heartbeat         false})

(r/defproc extract-helper-transaction
  {:procs #{:transaction}
   :local {:pc ::step}}
  {[::step {:action #{:stage :commit :fail :heartbeat}}]
   (fn [{:keys [action] :as db}]
     (case action
       :stage
       (if (= :initial (::phase db))
         (assoc db
                ::phase :staged
                ::target-present? true
                ::local-definitions 0
                ::requires 5
                ::rewrites 5)
         db)

       :commit
       (if (= :staged (::phase db))
         (assoc db ::phase :committed)
         db)

       :fail
       (if (= :staged (::phase db))
         (assoc db
                ::phase :rolled-back
                ::target-present? false
                ::local-definitions 5
                ::requires 0
                ::rewrites 0
                ::rolled-back? true)
         db)

       :heartbeat (update db ::heartbeat not)))} )

(rh/definvariant rollback-restores-original-five-files
  [db]
  (if (= :rolled-back (::phase db))
    (and (true? (::rolled-back? db))
         (false? (::target-present? db))
         (= 5 (::local-definitions db))
         (= 0 (::requires db))
         (= 0 (::rewrites db)))
    true))

(rh/definvariant committed-extraction-is-complete
  [db]
  (if (= :committed (::phase db))
    (and (true? (::target-present? db))
         (= 0 (::local-definitions db))
         (= 5 (::requires db))
         (= 5 (::rewrites db)))
    true))

(defn- extraction-safety-spec []
  {:name       ::extract-helper-transaction
   :init-state initial-state
   :components [extract-helper-transaction
                rollback-restores-original-five-files
                committed-extraction-is-complete]
   :safety     ["rollback-restores-original-five-files"
                "committed-extraction-is-complete"]
   :liveness   []})

(deftest extract-helper-transaction-is-atomic
  (let [result (model-check/check! (extraction-safety-spec))]
    (is (= :ok (:status result)) (pr-str result))))
