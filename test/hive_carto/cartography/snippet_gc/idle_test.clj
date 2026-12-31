(ns hive-carto.cartography.snippet-gc.idle-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.cartography.snippet-gc :as gc]
            [hive-carto.cartography.snippet-gc.checkouts :as checkouts]
            [hive-carto.cartography.snippet-gc.idle :as idle]
            [hive-carto.cartography.snippet-gc.scheduler :as sched]
            [hive-dsl.result :as r]
            [hive-test.fixtures :as fx]
            [malli.core :as m]))

(def ^:private day 86400000)
(def ^:private now (* 1000 day))

(defn- candidates [ids]
  (reify gc/ICandidateSource (candidate-scope-ids [_] ids)))

(def ^:private all-live
  (reify gc/IBranchLiveness (branch-verdict [_ _ _] :live)))

(defn- activity
  "An activity port over {scope-id epoch-ms}."
  [times]
  (reify idle/IScopeActivity
    (last-active-ms [_ row] (get times (:scope-id row)))))

(defn- sweep
  "A sweep over `times` at `now`, recording what it archives and purges."
  [times opts]
  (let [log (atom [])]
    [log (gc/sweep! (merge {:candidates (candidates (vec (keys times)))
                            :liveness   all-live
                            :activity   (activity times)
                            :idle-ms    (* 7 day)
                            :now-ms     now
                            :archive-fn (fn [s extra]
                                          (swap! log conj [:archive s (:verdict extra) (:reason extra)])
                                          (r/ok {:file (str "/x/" s)}))
                            :purge-fn   (fn [s & _] (swap! log conj [:purge s]) :ok)
                            :clear-state-fn (fn [_] nil)}
                           opts))]))

(def ^:private one-idle-one-used
  {"p@old" (- now (* 8 day)) "p@new" (- now day)})

(deftest idle-scopes-are-reported-and-kept-by-default
  (let [[log report] (sweep one-idle-one-used {:i-mean-it true})]
    (is (= [] @log))
    (is (= {:dead 0 :live 2 :unknown 0 :ignored 0 :idle 1} (:summary report)))
    (is (= [{:scope-id "p@old" :parent-id "p" :branch "old"
             :verdict :idle :reason :idle :idle-ms (* 8 day)}]
           (-> report :plan :idle)))
    (is (m/validate gc/Plan (:plan report)))))

(deftest idle-scopes-are-evicted-archive-first-only-when-told
  (testing "both switches on"
    (let [[log report] (sweep one-idle-one-used {:i-mean-it true :evict-idle? true})]
      (is (= [[:archive "p@old" :idle :idle] [:purge "p@old"]] @log))
      (is (= ["p@old"] (mapv :scope-id (:purged report))))))
  (testing "a dry run evicts nothing whatever :evict-idle? says"
    (is (= [] @(first (sweep one-idle-one-used {:evict-idle? true})))))
  (testing "only the boolean true evicts"
    (is (= [] @(first (sweep one-idle-one-used {:i-mean-it true :evict-idle? "true"}))))))

(deftest no-idle-judgement-without-a-port-or-a-limit
  (doseq [off [{:activity nil} {:idle-ms nil} {:idle-ms 0}]]
    (let [[_ report] (sweep one-idle-one-used off)]
      (is (not (contains? (:summary report) :idle)))
      (is (not (contains? (:plan report) :idle))))))

(deftest an-unreadable-scope-is-kept
  (let [boom (reify idle/IScopeActivity
               (last-active-ms [_ {:keys [scope-id]}]
                 (case scope-id
                   "p@boom" (throw (ex-info "stat failed" {}))
                   "p@nil"  nil
                   "p@old"  0)))
        row  (fn [s] {:scope-id s :parent-id "p" :branch s})]
    (is (= ["p@old"]
           (mapv :scope-id (idle/select [(row "p@boom") (row "p@nil") (row "p@old")]
                                        boom now day))))))

(deftest a-parent-with-worktrees-is-never-a-candidate
  (let [row (fn [id parent v] {:scope-id id :parent-id parent :branch "b" :verdict v})
        ids ["/r/base" "/r/other" "/r/unsure" "/r/gone" "plain" "/r/base@b"]]
    (is (= ["/r/base@b" "/r/other"]
           (mapv :scope-id
                 (idle/candidates ids {:live    [(row "/r/base@b" "/r/base" :live)]
                                       :unknown [(row "/r/unsure@b" "/r/unsure" :unknown)]
                                       :dead    [{:scope-id "/r/gone" :parent-id "/r/gone"
                                                  :branch "" :verdict :dead}]}))))))

(deftest the-cap-spends-itself-on-dead-scopes-then-on-the-longest-idle
  (let [times {"p@dead" 0 "p@a" (- now (* 9 day)) "p@b" (- now (* 30 day)) "p@c" (- now (* 10 day))}
        dead? (reify gc/IBranchLiveness
                (branch-verdict [_ _ b] (if (= "dead" b) :dead :live)))
        [_ report] (sweep times {:i-mean-it true :evict-idle? true :max-scopes 3 :liveness dead?})]
    (is (= ["p@dead" "p@b" "p@c"] (mapv :scope-id (:purged report))))))

(deftest a-scope-used-again-during-the-pass-is-skipped
  (let [reads (atom 0)
        port  (reify idle/IScopeActivity
                (last-active-ms [_ _] (if (= 1 (swap! reads inc)) 0 now)))
        [log report] (sweep {"p@old" 0} {:activity port :i-mean-it true :evict-idle? true})]
    (is (= 1 (-> report :summary :idle)))
    (is (= [] @log))
    (is (= [] (:purged report)))))

(defspec select-never-answers-a-scope-used-within-the-limit 200
  (prop/for-all [ages  (gen/vector (gen/one-of [(gen/return nil) (gen/choose 0 (* 60 day))]) 0 20)
                 limit (gen/choose 1 (* 60 day))]
    (let [times (into {} (map-indexed (fn [i a] [(str "p@" i) (when a (- now a))])) ages)
          rows  (mapv (fn [s] {:scope-id s :parent-id "p" :branch s}) (keys times))
          out   (idle/select rows (activity times) now limit)]
      (and (every? #(>= (:idle-ms %) limit) out)
           (= (set (map :scope-id out))
              (set (keep (fn [[s t]] (when (and t (>= (- now t) limit)) s)) times)))
           (= (map :idle-ms out) (sort > (map :idle-ms out)))))))

(deftest scan-active-ms-reads-the-newest-stamp
  (is (= 9 (idle/scan-active-ms {:started-at 3 :finished-at 9 :files-total 99 :status :done})))
  (is (nil? (idle/scan-active-ms {:status :done})))
  (is (nil? (idle/scan-active-ms nil))))

(deftest an-emptied-facet-value-is-not-a-candidate
  (let [hits [{:value "p@held" :count 4} {:value "p@emptied" :count 0} {:value "p@uncounted"}]
        ids  (fn [opts] (gc/candidate-ids (gc/qdrant-facet-source opts)))]
    (is (= ["p@held" "p@uncounted"]
           (ids {:capable? (constantly true) :distinct! (fn [_ _] hits)})))
    (is (= ["p@held" "p@uncounted"]
           (ids {:capable? (constantly false) :post! (fn [_ _] {:result {:hits hits}})})))))

;; ---------------------------------------------------------------------------
;; Real git
;; ---------------------------------------------------------------------------

(defn- aged-worktree!
  "Commit in `repo`, add a worktree on feat/x at `<ws>/wt` and set its git
   files to `ms`. Answers the worktree dir."
  [ws repo ms]
  (let [wt (io/file ws "wt")]
    (fx/commit-file! repo "a.txt" "a")
    (fx/git! repo "worktree" "add" "-q" "-b" "feat/x" (str wt))
    (doseq [n ["index" "HEAD" "logs/HEAD"]]
      (.setLastModified (io/file repo ".git" "worktrees" "wt" n) ms))
    wt))

(deftest a-worktree-is-dated-by-its-own-git-files
  (fx/call-with-git-repo
   (fn [ws repo]
     (let [old (- (System/currentTimeMillis) (* 30 day))
           wt  (aged-worktree! ws repo old)
           sub (doto (io/file wt "a" "b") .mkdirs)]
       (is (= (quot old 1000) (quot (idle/checkout-active-ms (str wt)) 1000)))
       (is (= (idle/checkout-active-ms (str wt)) (idle/checkout-active-ms (str sub)))
           "a directory inside a checkout is dated by that checkout")
       (is (> (idle/checkout-active-ms (str repo)) (+ old day))
           "the main checkout keeps its own date")
       (testing "a commit in the worktree brings it back into use"
         (fx/commit-file! wt "b.txt" "b")
         (is (> (idle/checkout-active-ms (str wt)) (+ old day))))
       (testing "the branch label leads to the worktree dir"
         (is (= #{(str (.getCanonicalFile wt))}
                (into #{} (map #(str (.getCanonicalFile (io/file %))))
                      (get (checkouts/checkout-worktrees (str repo)) "feat/x")))))))))

(deftest the-default-activity-port-dates-a-worktree-scope
  (fx/call-with-git-repo
   (fn [ws repo]
     (let [old (- (System/currentTimeMillis) (* 30 day))
           _   (aged-worktree! ws repo old)
           at  (fn [states]
                 (idle/last-active-ms
                  (:activity (gc/default-ports
                              {:manifest-paths    [(str (io/file repo ".hive-project.edn"))]
                               :resolve-dir       (constantly nil)
                               :scan-states       states
                               :direct-project-id {(str repo) "p"}}))
                  {:scope-id "p@feat~x" :parent-id "p" :branch "feat/x"}))]
       (is (= (quot old 1000) (quot (at {"other" {:finished-at 1}}) 1000)))
       (is (= (+ old (* 20 day)) (at {"p@feat~x" {:finished-at (+ old (* 20 day))}}))
           "a scan newer than the git files counts as use")))))

(deftest the-scheduler-reports-idle-scopes-in-its-status
  (sched/run-once! {:candidates (candidates ["p@old"])
                    :liveness   all-live
                    :activity   (activity {"p@old" 0})
                    :idle-days  7
                    :apply?     true
                    :purge-fn   (fn [& _] (throw (ex-info "must not purge" {})))})
  (let [{:keys [purged failed idle]} (:last (sched/status))]
    (is (= [[] []] [purged failed]))
    (is (= ["p@old"] (mapv :scope-id idle)))
    (is (< 7 (:days (first idle))))))
