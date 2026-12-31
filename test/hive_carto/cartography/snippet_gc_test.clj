(ns hive-carto.cartography.snippet-gc-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.snippet-gc :as gc]
            [hive-carto.cartography.snippet-gc.checkouts :as checkouts]
            [hive-carto.cartography.snippet-gc.scheduler :as sched]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(defn- ok-archive
  "An archive port that always copies, writing nothing."
  [scope _extra]
  (r/ok {:file (str "/archive/" scope ".edn")}))

(defn- no-clear "A scan-state port that forgets nothing." [_scope] nil)

(defn- candidates [ids]
  (reify gc/ICandidateSource
    (candidate-scope-ids [_] ids)))

(defn- liveness [verdicts]
  (reify gc/IBranchLiveness
    (branch-verdict [_ parent-id branch] (get verdicts [parent-id branch]))))

(defn- recording-purge []
  (let [calls (atom [])]
    [calls (fn [scope & {:keys [i-mean-it]}]
             (swap! calls conj [scope i-mean-it])
             {:purged scope})]))

(deftest ref->branch-strips-the-ref-namespace
  (is (= "feat/x" (checkouts/ref->branch "refs/heads/feat/x")))
  (is (= "feat/x" (checkouts/ref->branch "refs/remotes/origin/feat/x")))
  (is (nil? (checkouts/ref->branch "refs/remotes/origin/HEAD")))
  (is (nil? (checkouts/ref->branch "refs/tags/v1"))))

(deftest plan-buckets-every-worktree-scope-and-ignores-the-rest
  (let [p (gc/plan ["hive" "p@gone~x" "p@alive" "p@odd" "p@gone~x"]
                   (liveness {["p" "gone/x"] :dead ["p" "alive"] :live
                              ["p" "odd"] :something-else}))]
    (is (= {:dead 1 :live 1 :unknown 1 :ignored 1} (gc/summary p)))
    (is (= "gone/x" (-> p :dead first :branch)))
    (testing "an answer outside the verdict set is never treated as dead"
      (is (= "p@odd" (-> p :unknown first :scope-id))))))

(deftest sweep-is-a-dry-run-unless-told-otherwise
  (let [[calls purge] (recording-purge)
        r (gc/sweep! {:candidates (candidates ["p@gone"])
                      :liveness (liveness {["p" "gone"] :dead})
                      :purge-fn purge})]
    (is (:dry-run? r))
    (is (= [] @calls))
    (is (= 1 (-> r :summary :dead)))))

(deftest a-set-answering-source-meets-the-plan-contract
  (let [src (reify gc/ICandidateSource
              (candidate-scope-ids [_] #{"p@a" "p@b" "hive"}))]
    (is (m/validate [:sequential :string] (gc/candidate-ids src)))
    (is (= ["hive" "p@a" "p@b"] (sort (gc/candidate-ids src))))
    (is (= {:dead 2 :live 0 :unknown 0 :ignored 1}
           (:summary (gc/sweep! {:candidates src
                                 :liveness (liveness {["p" "a"] :dead ["p" "b"] :dead})}))))))

(deftest sweep-purges-only-dead-scopes-and-respects-the-cap
  (let [[calls purge] (recording-purge)
        r (gc/sweep! {:candidates (candidates ["p@a" "p@b" "p@c" "p@live" "q@unknown"])
                      :liveness (liveness {["p" "a"] :dead ["p" "b"] :dead
                                           ["p" "c"] :dead ["p" "live"] :live})
                      :purge-fn purge
                      :archive-fn ok-archive
                      :clear-state-fn no-clear
                      :i-mean-it true
                      :max-scopes 2})]
    (is (false? (:dry-run? r)))
    (is (= [["p@a" true] ["p@b" true]] @calls))
    (is (= {:dead 3 :live 1 :unknown 1 :ignored 0} (:summary r)))))

(deftest a-failing-purge-is-reported-and-does-not-stop-the-pass
  (let [r (gc/sweep! {:candidates (candidates ["p@a" "p@b"])
                      :liveness (liveness {["p" "a"] :dead ["p" "b"] :dead})
                      :purge-fn (fn [scope & _]
                                  (if (= scope "p@a") (throw (ex-info "boom" {})) :ok))
                      :archive-fn ok-archive
                      :clear-state-fn no-clear
                      :i-mean-it true})]
    (is (= [{:scope-id "p@a" :archive "/archive/p@a.edn" :error "boom"}
            {:scope-id "p@b" :archive "/archive/p@b.edn" :result :ok :cleared? true}]
           (:purged r)))))

(deftest a-purged-scope-leaves-scan-state-so-the-next-pass-does-not-see-it
  (let [state   (atom #{"/gone/a" "/gone/b"})
        src     (reify gc/ICandidateSource (candidate-scope-ids [_] @state))
        pass    #(gc/sweep! {:candidates src
                             :liveness (liveness {})
                             :gone-dir? (constantly true)
                             :archive-fn ok-archive
                             :purge-fn (fn [s & _] (when (= s "/gone/b") (throw (ex-info "x" {}))) :ok)
                             :clear-state-fn (fn [s] (swap! state disj s))
                             :i-mean-it true})
        first-r (pass)]
    (is (= [true nil] (mapv :cleared? (:purged first-r))))
    (is (= #{"/gone/b"} @state) "a failed purge keeps its scan-state row")
    (is (= 1 (-> (pass) :summary :dead)) "the purged scope does not come back")))

(deftest plan-judges-a-path-scope-gone-only-through-the-predicate
  (let [ids ["/gone/repo" "/here/repo" "hive" "p@a"]
        l   (liveness {["p" "a"] :live})]
    (testing "without a predicate no path scope is judged"
      (is (= {:dead 0 :live 1 :unknown 0 :ignored 3} (gc/summary (gc/plan ids l)))))
    (let [p (gc/plan ids l #(= "/gone/repo" %))]
      (is (= {:dead 1 :live 1 :unknown 0 :ignored 2} (gc/summary p)))
      (is (= {:scope-id "/gone/repo" :parent-id "/gone/repo" :branch ""
              :verdict :dead :reason :gone-dir}
             (-> p :dead first)))
      (is (m/validate gc/Plan p)))))

(deftest facet-values-reads-the-string-hit-values
  (is (= ["a" "/b"] (gc/facet-values {:result {:hits [{:value "a" :count 3}
                                                     {:value "/b" :count 1}
                                                     {:value 7 :count 1}
                                                     {:count 2}]}})))
  (is (= [] (gc/facet-values {:status "ok"}))))

(deftest the-facet-source-reads-the-store-capability-when-it-has-one
  (let [seen (atom nil)
        src  (gc/qdrant-facet-source
              {:capable?  (constantly true)
               :distinct! (fn [field opts] (reset! seen [field opts])
                            [{:value "p@gone" :count 9} {:value 7 :count 1}])
               :post!     (fn [_ _] (throw (ex-info "REST must not be called" {})))})]
    (is (= ["p@gone"] (gc/candidate-ids src)))
    (is (= ["project-id" {:limit 100000}] @seen))))

(deftest a-store-error-is-not-swallowed-into-the-rest-fallback
  (let [src (gc/qdrant-facet-source
             {:capable?  (constantly true)
              :distinct! (fn [_ _] (throw (ex-info "cut" {:error :qdrant/distinct-values-truncated})))
              :post!     (fn [_ _] {:result {:hits [{:value "partial" :count 1}]}})})]
    (is (thrown? clojure.lang.ExceptionInfo (gc/candidate-ids src)))))

(deftest the-facet-source-falls-back-to-rest-without-the-capability
  (let [seen (atom nil)
        src  (gc/qdrant-facet-source
              {:url "http://q:6333" :collection "cs"
               :capable? (constantly false)
               :post! (fn [url body] (reset! seen [url body])
                        {:result {:hits [{:value "p@gone" :count 9}]}})})]
    (is (= ["p@gone"] (gc/candidate-ids src)))
    (is (= ["http://q:6333/collections/cs/facet"
            {:key "project-id" :limit 100000 :exact true}]
           @seen))))

(deftest a-union-source-dedupes-and-survives-a-failing-member
  (let [boom (reify gc/ICandidateSource
               (candidate-scope-ids [_] (throw (ex-info "qdrant down" {}))))
        u    (gc/->UnionCandidateSource [(candidates ["p@a" "x"]) boom (candidates ["p@a" "/g"])])]
    (is (= #{"p@a" "x" "/g"} (set (gc/candidate-ids u))))))

(deftest scheduler-adds-the-vector-store-source-unless-told-not-to
  (is (instance? hive_carto.cartography.snippet_gc.UnionCandidateSource
                 (sched/candidate-source sched/default-opts)))
  (is (instance? hive_carto.cartography.snippet_gc.KgCandidateSource
                 (sched/candidate-source (assoc sched/default-opts :vector-store-candidates? false)))))

(deftest gone-dir-is-true-only-for-a-missing-absolute-path
  (let [dir? #{"/here"}]
    (is (true? (gc/gone-dir? "/gone" dir?)))
    (is (false? (gc/gone-dir? "/here" dir?)))
    (is (false? (gc/gone-dir? "hive-mcp" dir?)) "a logical id is never a path")
    (is (false? (gc/gone-dir? "p@feat~x" dir?)))
    (is (false? (gc/gone-dir? nil dir?)))))

(deftest every-purge-is-preceded-by-its-archive
  (let [log  (atom [])
        r    (gc/sweep! {:candidates (candidates ["/gone/a" "p@b"])
                         :liveness   (liveness {["p" "b"] :dead})
                         :gone-dir?  #(= "/gone/a" %)
                         :archive-fn (fn [s extra] (swap! log conj [:archive s (:reason extra)])
                                       (r/ok {:file (str "/x/" s)}))
                         :purge-fn   (fn [s & _] (swap! log conj [:purge s]) :ok)
                         :clear-state-fn (fn [s] (swap! log conj [:clear s]))
                         :i-mean-it  true})]
    (is (= [[:archive "/gone/a" :gone-dir] [:purge "/gone/a"] [:clear "/gone/a"]
            [:archive "p@b" :branch-gone] [:purge "p@b"] [:clear "p@b"]]
           @log))
    (is (= ["/x//gone/a" "/x/p@b"] (mapv :archive (:purged r))))))

(deftest a-failed-archive-keeps-the-scope
  (let [[calls purge] (recording-purge)
        r (gc/sweep! {:candidates (candidates ["p@a" "p@b"])
                      :liveness   (liveness {["p" "a"] :dead ["p" "b"] :dead})
                      :archive-fn (fn [s _]
                                    (case s
                                      "p@a" (r/err :disk/full {})
                                      "p@b" (throw (ex-info "io" {}))))
                      :purge-fn   purge
                      :i-mean-it  true})]
    (is (= [] @calls) "neither scope is purged")
    (is (= ["archive failed; scope kept" "archive failed; scope kept"]
           (mapv :error (:purged r))))))

(defn- temp-repo!
  "A throwaway repo with heads main and feat/kept and remote ref
   origin/remote/only. Git runs isolated from the host's global and system
   config, so a host signing or hook setting cannot fail the fixture."
  []
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                      "snippet-gc" (make-array java.nio.file.attribute.FileAttribute 0)))
        env (assoc (into {} (System/getenv))
                   "GIT_CONFIG_GLOBAL" "/dev/null"
                   "GIT_CONFIG_NOSYSTEM" "1")
        git (fn [& args]
              (let [r (apply sh/sh (concat ["git" "-C" (str dir)] args [:env env]))]
                (when-not (zero? (:exit r))
                  (throw (ex-info "fixture git failed" {:args args :err (:err r)})))
                r))]
    (git "init" "-q" "-b" "main")
    (git "-c" "user.email=t@t" "-c" "user.name=t" "commit" "-q" "--allow-empty" "-m" "init")
    (git "branch" "feat/kept")
    (git "update-ref" "refs/remotes/origin/remote/only" "HEAD")
    dir))

(defn- delete-tree! [^java.io.File f]
  (doseq [c (reverse (file-seq f))] (io/delete-file c true)))

(deftest porcelain-worktrees-reads-every-listed-worktree
  (is (= [{:dir "/r" :head "aaa" :branch "main"}
          {:dir "/w/a b" :head "bbb" :branch "feat/x"}
          {:dir "/w/d" :head "ccc"}]
         (checkouts/porcelain-worktrees
          ["worktree /r" "HEAD aaa" "branch refs/heads/main"
           "worktree /w/a b" "HEAD bbb" "branch refs/heads/feat/x" "locked"
           "worktree /w/d" "HEAD ccc" "detached"
           "worktree /w/gone" "HEAD ddd" "branch refs/heads/feat/gone"
           "prunable gitdir file points to non-existent location"])))
  (is (= [] (checkouts/porcelain-worktrees []))))

(defn- git-in! [dir & args]
  (let [r (apply sh/sh (concat ["git" "-C" (str dir)] args))]
    (when-not (zero? (:exit r))
      (throw (ex-info "fixture git failed" {:args args :err (:err r)})))
    (:out r)))

(defn- liveness-at [dir]
  (gc/->GitBranchLiveness
   (fn [pid] (when (= pid "proj") #{(str dir)}))
   checkouts/checkout-branches))

(deftest git-liveness-follows-worktrees-not-refs
  (let [dir (temp-repo!)
        wt  (io/file dir "wt-kept")
        det (io/file dir "wt-detached")]
    (try
      (git-in! dir "worktree" "add" "-q" (str wt) "feat/kept")
      (git-in! dir "worktree" "add" "-q" "--detach" (str det) "main")
      (let [sha (subs (git-in! dir "rev-parse" "HEAD") 0 12)
            l   (liveness-at dir)]
        (is (= :live (gc/branch-verdict l "proj" "feat/kept")))
        (is (= :live (gc/branch-verdict l "proj" (str "detached-" sha))))
        (is (= :dead (gc/branch-verdict l "proj" "remote/only"))
            "a remote ref no worktree holds keeps nothing alive")
        (is (= :dead (gc/branch-verdict l "proj" "feat/gone")))
        (is (= :unknown (gc/branch-verdict l "other" "main"))
            "a project with no located checkout is never judged dead"))
      (testing "removing the worktree ends the scope though the branch remains"
        (git-in! dir "worktree" "remove" (str wt))
        (is (= :dead (gc/branch-verdict (liveness-at dir) "proj" "feat/kept"))))
      (finally (delete-tree! dir)))))

(deftest a-copy-outside-git-has-no-say-but-an-unreadable-checkout-does
  (let [verdict (fn [readings]
                  (gc/branch-verdict
                   (gc/->GitBranchLiveness (constantly (keys readings)) readings)
                   "proj" "feat/x"))]
    (is (= :dead (verdict {"/r" #{"main"} "/copy" :not-a-checkout})))
    (is (= :live (verdict {"/r" #{"feat/x"} "/broken" nil})))
    (is (= :unknown (verdict {"/r" #{"main"} "/broken" nil})))
    (is (= :unknown (verdict {"/copy" :not-a-checkout}))))
  (let [dir    (temp-repo!)
        orphan (io/file dir "orphan")]
    (try
      (.mkdirs orphan)
      (spit (io/file orphan ".git") (str "gitdir: " dir "/.git/worktrees/gone\n"))
      (is (= :not-a-checkout (checkouts/checkout-branches (str orphan))))
      (is (= #{"main"} (checkouts/checkout-branches (str dir))))
      (testing "a .git directory git refuses to read is unreadable, not absent"
        (io/delete-file (io/file dir ".git" "HEAD"))
        (is (nil? (checkouts/checkout-branches (str dir)))))
      (finally (delete-tree! dir)))))

(deftest a-worktree-in-the-middle-of-a-rebase-still-holds-its-branch
  (let [dir (temp-repo!)
        wt  (io/file dir "wt-kept")]
    (try
      (git-in! dir "worktree" "add" "-q" (str wt) "feat/kept")
      (git-in! wt "checkout" "-q" "--detach")
      (let [state (io/file dir ".git" "worktrees" "wt-kept" "rebase-merge" "head-name")]
        (io/make-parents state)
        (spit state "refs/heads/feat/kept\n"))
      (is (= :live (gc/branch-verdict (liveness-at dir) "proj" "feat/kept")))
      (finally (delete-tree! dir)))))

(deftest a-worktree-of-a-nested-checkout-keeps-its-scope-alive
  (let [dir    (temp-repo!)
        nested (temp-repo!)
        home   (io/file dir "nested")]
    (try
      (is (.renameTo ^java.io.File nested home))
      (git-in! home "worktree" "add" "-q" (str (io/file home "wt")) "feat/kept")
      (is (= :live (gc/branch-verdict (liveness-at dir) "proj" "feat/kept")))
      (finally (delete-tree! dir)))))

(deftest git-liveness-is-unknown-when-a-checkout-cannot-be-read
  (let [l (gc/->GitBranchLiveness
           (fn [_] #{"/nonexistent/a" "/nonexistent/b"})
           checkouts/checkout-branches)]
    (is (= :unknown (gc/branch-verdict l "proj" "feat/gone")))))

(deftest manifest-checkouts-selects-by-declared-project-id
  (let [f (checkouts/manifest-checkouts ["/r/a/.hive-project.edn" "/r/b/.hive-project.edn"]
                                 {"/r/a" "alpha" "/r/b" "beta"})]
    (is (= #{"/r/a"} (f "alpha")))
    (is (= #{} (f "gamma")))))

(deftest scan-state-dirs-reads-project-dirs-and-path-keys
  (is (= #{"/r/a" "/r/b"}
         (checkouts/scan-state-dirs {"/r/a" {:status :done}
                              "beta" {:project-dir "/r/b"}
                              "gamma" {:status :done}
                              "delta" {:project-dir "relative"}
                              "eps" :not-a-map}))))

(deftest resolved-checkouts-trusts-a-dir-only-when-it-declares-the-id
  (let [dpid {"/r/a" "alpha" "/hive/guess" nil}
        f    (checkouts/resolved-checkouts {"alpha" "/r/a" "gamma" "/hive/guess"} dpid)]
    (is (= #{"/r/a"} (f "alpha")))
    (is (= #{} (f "gamma")) "a guessed <hive-root>/<id> path locates nothing")
    (is (= #{} ((checkouts/resolved-checkouts (fn [_] (throw (ex-info "boom" {}))) dpid) "alpha"))
        "a throwing resolver locates nothing")))

(deftest fallbacks-run-only-when-the-primary-locates-nothing
  (let [f (checkouts/fallback-checkouts {"alpha" #{"/m/a"}} {"alpha" #{"/c/a"} "beta" #{"/c/b"}}
                                 {"beta" #{"/s/b"}})]
    (is (= #{"/m/a"} (f "alpha")))
    (is (= #{"/c/b" "/s/b"} (f "beta")))
    (is (= #{} (f "gamma")))))

(deftest default-liveness-finds-a-parent-no-manifest-observed
  (let [branches {"/cfg/a" #{"main" "feat/x"} "/ss/b" #{"main"}}
        dpid     {"/cfg/a" "alpha" "/ss/b" "beta" "/hive/gamma" nil}
        l        (gc/default-liveness
                  {:manifest-paths    []
                   :resolve-dir       {"alpha" "/cfg/a" "gamma" "/hive/gamma"}
                   :scan-states       {"beta" {:project-dir "/ss/b"}}
                   :direct-project-id dpid
                   :branches-of       branches})]
    (testing "config known project dir"
      (is (= :live (gc/branch-verdict l "alpha" "feat/x")))
      (is (= :dead (gc/branch-verdict l "alpha" "feat/gone"))))
    (testing "scan-state :project-dir"
      (is (= :dead (gc/branch-verdict l "beta" "feat/gone"))))
    (testing "nothing declares the parent: never purged"
      (is (= :unknown (gc/branch-verdict l "gamma" "feat/gone")))
      (is (= {:dead 0 :live 0 :unknown 1 :ignored 0}
             (gc/summary (gc/plan ["gamma@feat~gone"] l)))))))

(deftest scheduler-config-overlays-only-present-values
  (is (= (assoc sched/default-opts :apply? false :period-ms 60000)
         (sched/configured-opts {:apply? false :period-ms 60000}))))

(deftest scheduler-run-once-records-the-outcome
  (let [[calls purge] (recording-purge)
        r (sched/run-once! {:candidates (candidates ["p@gone"])
                            :liveness (liveness {["p" "gone"] :dead})
                            :purge-fn purge
                            :archive-fn ok-archive
                            :clear-state-fn no-clear
                            :apply? true
                            :max-scopes 5})]
    (is (= [["p@gone" true]] @calls))
    (is (= ["p@gone"] (-> (sched/status) :last :purged)))
    (is (false? (:dry-run? r)))))
