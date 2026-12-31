;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.worktree-test
  "The extracted delta scanner keeps the scan facade's Var and IO seams."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.worktree :as worktree]
            [hive-carto.cartography.worktree :as wt]))

(def ^:private resolved
  {:project-id "acme@feat~x"
   :project-dir "/wt"
   :worktree {:parent-id "acme" :scope-id "acme@feat~x" :branch "feat/x"
              :main-dir "/main" :worktree-dir "/wt"}})

(deftest facade-aliases-retain-the-original-visibility-and-vars
  (is (identical? #'worktree/scan-worktree-delta! @#'scan/scan-worktree-delta!))
  (is (identical? #'worktree/worktree-tier-note @#'scan/worktree-tier-note))
  (is (identical? #'worktree/clojure-tier-path? @#'scan/clojure-tier-path?))
  (is (:private (meta #'scan/clojure-tier-path?)))
  (is (not (:private (meta #'scan/worktree-tier-note))))
  (is (not (:private (meta #'scan/scan-worktree-delta!))))
  (testing "the original private FQN is still callable for all Clojure tiers"
    (doseq [path ["/wt/a.clj" "/wt/a.cljs" "/wt/a.cljc" "/wt/a.cljel"
                  "/wt/a.cljr" "/wt/a.edn"]]
      (is (#'scan/clojure-tier-path? path) path))
    (is (not (#'scan/clojure-tier-path? "/wt/a.rs")))))

(deftest delta-hashes-still-use-the-facade-redef-seams
  (let [calls (atom [])
        paths ["/wt/src/b.clj" "/wt/config.edn" "/wt/img.png"]
        files ["/wt/config.edn" "/wt/src/b.clj"]]
    (with-redefs [wt/git-delta
                  (fn [main root]
                    (is (= ["/main" "/wt"] [main root]))
                    {:changed ["img.png"] :untracked ["src/b.clj" "config.edn"]})
                  wt/delta-paths (fn [_ _ _] paths)
                  scan/scan-files!
                  (fn [params]
                    (swap! calls conj [:scan params])
                    {:snippets 2 :edges 1 :warnings [] :errors []})
                  scan/file-content-hash
                  (fn [path] (swap! calls conj [:hash path]) (str "sha:" path))
                  scan/store-hashes!
                  (fn [hashes pid]
                    (swap! calls conj [:store hashes pid])
                    {:added 1 :updated 1 :preserved 0 :deleted-paths #{"ignored"}})]
      (let [report (scan/scan-worktree-delta! {:scope "/wt"} resolved)]
        (is (= [[:scan {:scope "acme@feat~x" :files files :force? true}]
                [:hash "/wt/config.edn"]
                [:hash "/wt/src/b.clj"]
                [:store {"/wt/config.edn" "sha:/wt/config.edn"
                         "/wt/src/b.clj" "sha:/wt/src/b.clj"} "acme@feat~x"]]
               @calls))
        (is (= {:snippets 2 :edges 1 :files 2 :hashes 2}
               (select-keys report [:snippets :edges :files :hashes])))
        (is (= {:strategy :delta :delta-files 3 :clojure-files 2 :other-files 1
                :hash-summary {:added 1 :updated 1 :preserved 0}}
               (select-keys (:worktree report)
                            [:strategy :delta-files :clojure-files :other-files :hash-summary])))))))

(deftest empty-and-polyglot-only-deltas-never-scan-or-store-hashes
  (doseq [paths [[] ["/wt/a.rs"]]]
    (with-redefs [wt/git-delta (fn [_ _] {:changed [] :untracked []})
                  wt/delta-paths (fn [_ _ _] paths)
                  scan/scan-files! (fn [_] (throw (ex-info "unexpected scan" {})))
                  scan/store-hashes! (fn [_ _] (throw (ex-info "unexpected hash write" {})))
                  scan/file-content-hash (fn [_] (throw (ex-info "unexpected file read" {})))]
      (let [report (scan/scan-worktree-delta! {:scope "/wt"} resolved)]
        (is (= {:snippets 0 :edges 0 :updated-files 0 :errors [] :warnings [] :files 0 :hashes 0}
               (dissoc report :worktree)))
        (is (= :delta (get-in report [:worktree :strategy])))
        (is (= (count paths) (get-in report [:worktree :delta-files])))
        (is (= (count paths) (get-in report [:worktree :other-files])))
        (is (= {} (get-in report [:worktree :hash-summary])))))))

(deftest scan-project-still-calls-the-original-delta-var
  (let [params {:scope "/wt" :ports {:scope-resolver-fn (constantly resolved)}}
        seen (atom nil)]
    (with-redefs [scan/scan-worktree-delta!
                  (fn [p r] (reset! seen [p r]) {:stubbed true})]
      (is (= {:stubbed true} (scan/scan-project! params)))
      (is (= [params resolved] @seen)))))
