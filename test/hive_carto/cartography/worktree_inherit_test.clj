;; The READ half of a worktree scope: it inherits its parent's index.
;;
;;   scope/resolve-scope   bucket = [worktree-id, parent's aliases...]
;;   query/query-memory    fans out over [worktree-id parent], in that order
;;   scan/scan-project!    a worktree scope is routed to the delta scan
(ns hive-carto.cartography.worktree-inherit-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.entry-query :as eq]
            [hive-carto.cartography.query :as query]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scope :as scope]
            [hive-carto.cartography.worktree :as wt]))

(deftest a-worktree-scope-buckets-its-own-id-before-the-parents
  (with-redefs [scope/alias-set (fn [pid] [pid (str "/abs/" pid)])]
    (testing "a plain scope is unchanged"
      (is (= {:pid "acme" :scopes ["acme" "/abs/acme"]} (scope/resolve-scope "acme"))))
    (testing "a worktree scope leads with itself and inherits the parent's bucket"
      (is (= {:pid "acme@feat~x" :parent "acme" :scopes ["acme@feat~x" "acme" "/abs/acme"]}
             (scope/resolve-scope "acme@feat~x"))))
    (testing "blank stays cross-project"
      (is (= {:pid nil :scopes nil} (scope/resolve-scope ""))))))

(deftest query-memory-fans-out-worktree-then-parent
  (let [seen (atom [])]
    (with-redefs [eq/query-entries (fn [tags opts] (swap! seen conj [tags opts]) [])
                  config/canonical-project-id identity]
      (#'query/query-memory ["carto" "qn:a/b"] "acme@feat~x")
      (#'query/query-memory ["carto" "qn:a/b"] "acme")
      (let [[[_ wt-opts] [_ plain-opts]] @seen]
        (is (= ["acme@feat~x" "acme"] (:scopes wt-opts))
            "the worktree's own rows answer first, the parent's fill in")
        (is (= "acme@feat~x" (:project-id wt-opts)))
        (is (nil? (:scopes plain-opts)) "a plain scope is a single-scope read")))))

(deftest scan-project-routes-a-worktree-to-the-delta-scan
  (let [w      {:parent-id "acme" :scope-id "acme@feat~x" :branch "feat/x"
                :main-dir "/main" :worktree-dir "/wt"}
        calls  (atom [])
        record (fn [k] (fn [& args] (swap! calls conj [k args]) {:snippets 0 :edges 0 :errors [] :warnings []}))]
    (testing "a worktree scope with a known delta goes through scan-files! under its own key"
      (reset! calls [])
      (with-redefs [config/resolve-scan-scope (fn [_] {:project-id "acme@feat~x" :project-dir "/wt" :worktree w})
                    wt/git-delta      (fn [_ _] {:changed ["src/a.clj" "img.png"] :untracked ["src/b.clj"]})
                    wt/delta-paths    (fn [root {:keys [changed untracked]} _] (set (map #(str root "/" %) (concat changed untracked))))
                    scan/scan-files!  (record :scan-files!)
                    scan/store-hashes! (fn [_ _] {:added 2})
                    scan/file-content-hash (fn [_] "h")]
        (let [report (scan/scan-project! {:scope "/wt"})]
          (is (= [[:scan-files! [{:scope "acme@feat~x" :files ["/wt/src/a.clj" "/wt/src/b.clj"] :force? true}]]]
                 @calls)
              "only the Clojure-tier delta files, under the worktree's identity, forced past the early cutoff")
          (is (= :delta (get-in report [:worktree :strategy])))
          (is (= 3 (get-in report [:worktree :delta-files])))
          (is (= 2 (get-in report [:worktree :clojure-files])))
          (is (= 2 (:files report))))))
    (testing "an unknown delta falls back to a FULL scan under the worktree's key, and says so"
      (reset! calls [])
      (with-redefs [config/resolve-scan-scope (fn [_] {:project-id "acme@feat~x" :project-dir "/wt" :worktree w})
                    wt/git-delta (fn [_ _] nil)
                    scan/scan-project-full! (record :full)]
        (let [report (scan/scan-project! {:scope "/wt"})]
          (is (= [[:full [{:scope "/wt"}]]] @calls))
          (is (= :full (get-in report [:worktree :strategy])))
          (is (= :delta-unavailable (get-in report [:worktree :reason])))
          (is (some #(re-find #"indexed in FULL" %) (:warnings report))))))
    (testing "a plain scope runs the full pipeline untouched"
      (reset! calls [])
      (with-redefs [config/resolve-scan-scope (fn [_] {:project-id "acme" :project-dir "/main"})
                    scan/scan-project-full! (record :full)]
        (is (not (contains? (scan/scan-project! {:scope "acme"}) :worktree)))
        (is (= [[:full [{:scope "acme"}]]] @calls))))))
