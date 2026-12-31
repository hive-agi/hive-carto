(ns hive-carto.cartography.handlers.foreign-landed-receipt-test
  "A foreign-tier write publishes its landed receipt BEFORE the re-index
   runs, so a call whose deadline runs out during the re-index answers that
   the file is written, not that the call timed out.
   an earlier bug report, hypothesis 20261020123025-26f9d423."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.edit-outcome :as outcome]
            [hive-carto.carto-editing.edit-progress :as progress]
            [hive-carto.cartography.handlers.foreign-ops :as fops]
            [hive-carto.cartography.lang.ports :as ports]
            [hive-carto.cartography.lang.stub-tier :as stub]))

(def ^:private file "/x/a.toy")

(def ^:private source
  (str/join "\n" ["decl alpha end" "" "decl beta end" "" "decl gamma end" ""]))

(defn- locate [_qn _scope]
  {:qn "toy/beta" :file file :line 3 :end-line 3
   :tier (stub/toy-tier) :scope "toy-scope"})

(defn- observing-workspace
  "The recording workspace, plus a re-index that records what the call
   receipt held when the re-index started."
  [receipt seen]
  (let [inner (stub/workspace {file source})]
    (reify ports/IWorkspace
      (read-source [_ f] (ports/read-source inner f))
      (write-source! [_ f c] (ports/write-source! inner f c))
      (write-source! [_ f c h] (ports/write-source! inner f c h))
      (reindex! [_ scope]
        (reset! seen @receipt)
        (ports/reindex! inner scope)))))

(defn- receipt-at-reindex
  "Run a foreign write-form with a call receipt bound; the receipt as the
   re-index found it."
  []
  (let [receipt (atom nil)
        seen    (atom ::reindex-not-run)]
    (binding [fops/*workspace*     (observing-workspace receipt seen)
              fops/*locate*        locate
              progress/*receipt*   receipt]
      (fops/write-form {:qn "toy/beta" :new-body "decl beta2 end" :scope "s"}))
    @seen))

(deftest the-receipt-is-landed-before-the-reindex-runs
  (let [r (receipt-at-reindex)]
    (is (map? r) (pr-str r))
    (is (true? (:landed? r)))
    (is (= file (:wrote r)))))

(deftest a-deadline-during-the-reindex-answers-written
  (let [answer (outcome/receipt-answer "write-form" (receipt-at-reindex)
                                       "write-form timed out")]
    (testing "the write is reported as landed, the index as pending"
      (is (true? (:ok? answer)) (pr-str answer))
      (is (true? (:applied? answer)))
      (is (false? (:reindexed? answer)))
      (is (true? (:reindex-pending answer))))
    (testing "the caller is told not to write again"
      (is (str/includes? (:note answer) "Do not re-write"))
      (is (nil? (:error answer))))))

(deftest no-receipt-is-touched-when-the-write-is-refused
  (let [receipt (atom nil)]
    (binding [fops/*workspace*   (stub/workspace {file source})
              fops/*locate*      locate
              progress/*receipt* receipt]
      (fops/write-form {:qn "toy/beta" :new-body "decl BAD end" :scope "s"}))
    (is (nil? @receipt))))
