(ns hive-carto.cartography.scope-rows-test
  "CARTO-SCOPE-LEAK: a scope read answers
   only with rows of its own checkout, and a single-file write keys a worktree
   file under the worktree's own scope id."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.artisan.carto.read.search :as search]
            [hive-carto.cartography.path-anchor :as anchor]
            [hive-carto.cartography.scope-rows :as sr]))

(def main "/w/hive/hive-carto")
(def sibling "/w/hive-wt/swr-carto-scale-acceptance")
(def nested "/w/hive/hive-carto/.claude/worktrees/x")
(def mine "/w/hive/.worktrees/hive-carto/fix~leak")

(def ports
  {:root-fn      {"hive-carto"           main
                  "hive-carto@fix~leak"  mine}
   :worktrees-fn (fn [m] (when (= m main) [sibling nested mine]))})

(defn- row [f] {:qn "a/b" :file f})

(deftest parent-scope-drops-every-worktree-row
  (let [b (sr/scope-bounds "hive-carto" ports)
        {:keys [rows dropped]}
        (sr/keep-scope-rows b [(row (str main "/src/a.clj"))
                               (row (str sibling "/dev/bench/carto_scale_acceptance.clj"))
                               (row (str nested "/src/a.clj"))
                               (row (str mine "/src/a.clj"))
                               (row "/elsewhere/x.clj")])]
    (is (= [(str main "/src/a.clj")] (mapv :file rows)))
    (is (= 4 dropped))))

(deftest worktree-scope-keeps-its-own-and-inherited-parent-rows
  (let [b (sr/scope-bounds "hive-carto@fix~leak" ports)
        {:keys [rows dropped]}
        (sr/keep-scope-rows b [(row (str mine "/src/a.clj"))
                               (row (str main "/src/b.clj"))
                               (row (str sibling "/src/c.clj"))
                               (row (str nested "/src/d.clj"))])]
    (is (= #{(str mine "/src/a.clj") (str main "/src/b.clj")} (set (map :file rows))))
    (is (= 2 dropped))))

(deftest unplaceable-rows-and-unresolved-scopes-are-kept
  (testing "a row with no file or a relative file is not proven foreign"
    (let [b (sr/scope-bounds "hive-carto" ports)]
      (is (= 2 (count (:rows (sr/keep-scope-rows b [{:qn "a/x"} (row "src/a.clj")])))))))
  (testing "a scope with no root on this host filters nothing"
    (is (nil? (sr/scope-bounds "unknown" ports)))
    (is (= 1 (count (:rows (sr/keep-scope-rows nil [(row "/anywhere/x.clj")])))))))

(deftest a-directory-boundary-is-respected
  (let [b (sr/scope-bounds "hive-carto" ports)]
    (is (not (sr/row-in-scope? b (row (str main "-other/src/a.clj")))))))

(deftest owner-scope-keys-a-worktree-file-under-the-worktree
  (let [worktree-of (fn [f] (when (.startsWith ^String f sibling)
                              {:parent-id "hive-carto"
                               :scope-id  "hive-carto@swr~carto-scale-acceptance"}))]
    (is (= "hive-carto@swr~carto-scale-acceptance"
           (sr/owner-scope "hive-carto" (str sibling "/dev/bench/x.clj") worktree-of)))
    (is (= "hive-carto" (sr/owner-scope "hive-carto" (str main "/src/a.clj") worktree-of)))
    (testing "a worktree of ANOTHER project keeps the caller's scope"
      (is (= "other" (sr/owner-scope "other" (str sibling "/x.clj") worktree-of))))
    (testing "relative and nil files keep the caller's scope"
      (is (= "hive-carto" (sr/owner-scope "hive-carto" "src/a.clj" worktree-of)))
      (is (= "hive-carto" (sr/owner-scope "hive-carto" nil worktree-of))))))

(defn- entry [id file]
  {:id id :project-id "hive-carto"
   :tags ["carto" "ns:bench.x" "form:defn" "vis:public" (str "qn:bench.x/" id)
          (str "name:" id) "lang:clj" (str "file:" file) "line:1"]})

(deftest carto-search-drops-a-sibling-worktree-row
  (let [pool [(entry "own" (str main "/dev/bench/x.clj"))
              (entry "leak" (str sibling "/dev/bench/carto_scale_acceptance.clj"))]
        rows (with-redefs [resolve/query-memory
                           (fn [tags _ & _] (filterv #(every? (set (:tags %)) tags) pool))
                           resolve/resolve-scope
                           (constantly {:pid "hive-carto" :scopes ["hive-carto"]})]
               (binding [anchor/*anchor* (reify anchor/IPathAnchor
                                           (-root [_ pid] (get (:root-fn ports) pid))
                                           (-exists? [_ _] true))
                         search/*worktree-dirs* (:worktrees-fn ports)]
                 (search/carto-search {:scope "hive-carto" :ns-pattern "" :limit 50})))]
    (is (= ["bench.x/own"] (mapv :qn rows)))))
