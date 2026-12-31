;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.git.history-test
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.history :as handler]
            [hive-carto.git.history :as history]
            [hive-carto.git.history.domain :as domain]
            [hive-carto.git.history.port :as port]
            [hive-carto.git.history.process :as process]
            [hive-dsl.result :as r])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

;;; ---------------------------------------------------------------------------
;;; Doubles
;;; ---------------------------------------------------------------------------

(defrecord RecordingRunner [answer calls]
  port/IGitRunner
  (run-git [_ dir argv]
    (swap! calls conj [dir argv])
    answer))

(defn- recording [answer] (->RecordingRunner answer (atom [])))

(def ^:private two-commits
  (str "\u001eaaaa1111\u001faaaa\u001f2026-11-01T10:00:00-03:00\u001fAda\u001ffeat: one\n\n"
       "src/a.clj\nsrc/b.clj\n"
       "\u001ebbbb2222\u001fbbbb\u001f2026-10-01T10:00:00-03:00\u001fBob\u001ffix: two\n\n"
       "src/a.clj\n"))

;;; ---------------------------------------------------------------------------
;;; Promote
;;; ---------------------------------------------------------------------------

(deftest argv-keeps-every-value-out-of-option-position
  (testing "paths ride after --, one path follows renames"
    (let [argv (domain/log-argv {:paths ["data/bench.json"] :limit 8})]
      (is (= ["--" "data/bench.json"] (take-last 2 argv)))
      (is (some #{"--follow"} argv))
      (is (some #{"--max-count=8"} argv))))
  (testing "several paths do not follow"
    (is (not (some #{"--follow"} (domain/log-argv {:paths ["a" "b"]})))))
  (testing "a range is -L with no patch and no pathspec"
    (let [argv (domain/log-argv {:range {:file "src/a.clj" :start 3 :end 9}})]
      (is (some #{"-L3,9:src/a.clj"} argv))
      (is (some #{"--no-patch"} argv))
      (is (not (some #{"--"} argv)))))
  (testing "a commit is git show"
    (is (= ["show" domain/log-format "--name-only" "abc123"]
           (domain/log-argv {:commit "abc123"}))))
  (testing "narrowing values are glued to their flags"
    (let [argv (domain/log-argv {:grep "-x" :pickaxe "--evil" :author "A"})]
      (is (some #{"--grep=-x"} argv))
      (is (some #{"-S--evil"} argv))
      (is (some #{"--author=A"} argv))))
  (testing "limit is clamped"
    (is (some #{"--max-count=500"} (domain/log-argv {:limit 99999})))))

(deftest problems-are-named-before-git-runs
  (is (nil? (domain/query-problem {:paths ["a"]})))
  (is (nil? (domain/query-problem {})))
  (is (= :history/bad-ref (:error (domain/query-problem {:commit "--output=/tmp/x"}))))
  (is (= :history/bad-ref (:error (domain/query-problem {:rev "-p"}))))
  (is (= :history/exclusive (:error (domain/query-problem {:commit "abc" :paths ["a"]}))))
  (is (= :history/exclusive
         (:error (domain/query-problem {:range {:file "a" :start 1 :end 2} :paths ["b"]}))))
  (is (= :history/bad-range
         (:error (domain/query-problem {:range {:file "a" :start 5 :end 2}}))))
  (is (= :history/bad-path (:error (domain/query-problem {:paths ["-rf"]}))))
  (is (= :history/invalid-query (:error (domain/query-problem {:limit -1})))))

(deftest log-parses-into-commits-and-a-summary
  (let [commits (domain/parse-log two-commits nil)
        answer  (domain/summarize {:limit 2} commits)]
    (is (= ["aaaa1111" "bbbb2222"] (map :sha commits)))
    (is (= ["src/a.clj" "src/b.clj"] (:files (first commits))))
    (is (= "feat: one" (:subject (first commits))))
    (is (= 2 (:count answer)))
    (is (true? (:truncated? answer)))
    (is (= ["src/a.clj" 2] (first (:files answer)))))
  (testing "a -L answer names its range file"
    (is (= [["src/a.clj"] ["src/a.clj"]]
           (map :files (domain/parse-log two-commits "src/a.clj")))))
  (testing "empty output is no commits"
    (is (= [] (domain/parse-log "" nil)))
    (is (= [] (domain/parse-log nil nil)))))

(deftest paths-are-made-relative-to-the-repo
  (is (= "src/a.clj" (handler/relative-path "/repo" "/repo/src/a.clj")))
  (is (= "src/a.clj" (handler/relative-path "/repo" "src/a.clj")))
  (is (nil? (handler/relative-path "/repo" "/elsewhere/a.clj")))
  (is (nil? (handler/relative-path "/repo" "../a.clj")))
  (is (= :history/outside-repo
         (:error (handler/query-of "/repo" {:paths ["/etc/passwd"]} nil))))
  (is (= {:paths ["data/x.json" "src/y.clj"] :limit 8}
         (:ok (handler/query-of "/repo" {:paths ["data/x.json"] :file "/repo/src/y.clj"
                                         :limit "8"} nil)))))

(deftest a-form-span-is-picked-by-qn
  (is (= {:start 4 :end 9}
         (handler/span-of [{:qn "a/x" :start 1 :end 3} {:qn "a/y" :start 4 :end 9}] "a/y")))
  (is (nil? (handler/span-of [{:qn "a/x" :start 1 :end 3}] "a/z"))))

;;; ---------------------------------------------------------------------------
;;; Boundary through the port
;;; ---------------------------------------------------------------------------

(deftest the-facade-runs-the-argv-the-query-means
  (let [runner (recording (r/ok two-commits))]
    (binding [history/*runner* runner]
      (let [res (history/history "/repo" {:paths ["src/a.clj"]})]
        (is (r/ok? res))
        (is (= 2 (:count (:ok res))))
        (is (= [["/repo" (domain/log-argv {:paths ["src/a.clj"]})]] @(:calls runner)))))))

(deftest a-refused-query-never-reaches-git
  (let [runner (recording (r/ok ""))]
    (binding [history/*runner* runner]
      (is (= :history/bad-ref (:error (history/history "/repo" {:commit "-x"}))))
      (is (empty? @(:calls runner))))))

(deftest a-git-failure-is-an-error-result
  (binding [history/*runner* (recording (r/err :history/git-failed {:exit 128 :stderr "bad"}))]
    (is (= :history/git-failed (:error (history/history "/repo" {}))))))

(deftest the-handler-answers-json-with-the-root
  (let [runner (recording (r/ok two-commits))
        out    (handler/handle-history {:directory "/repo" :paths ["src/a.clj"] :runner runner})
        body   (json/read-str (:text out) :key-fn keyword)]
    (is (= "history" (:command body)))
    (is (= "/repo" (:root body)))
    (is (= 2 (:count body))))
  (let [out  (handler/handle-history {:directory "/repo" :paths ["/etc/x"]
                                      :runner (recording (r/ok ""))})
        body (json/read-str (:text out) :key-fn keyword)]
    (is (str/includes? (:error body) "outside"))))

;;; ---------------------------------------------------------------------------
;;; The real adapter, against a throwaway repository
;;; ---------------------------------------------------------------------------

(defn- sh! [dir & argv]
  (let [p (.start (doto (ProcessBuilder. ^java.util.List (vec argv))
                    (.directory (java.io.File. ^String dir))
                    (.redirectErrorStream true)))]
    (slurp (.getInputStream p))
    (assert (zero? (.waitFor p)) (str "failed: " argv))))

(defn- temp-repo []
  (let [dir (str (Files/createTempDirectory "carto-history" (make-array FileAttribute 0)))]
    (sh! dir "git" "init" "-q")
    (sh! dir "git" "config" "user.email" "t@example.invalid")
    (sh! dir "git" "config" "user.name" "Tester")
    (spit (str dir "/a.clj") "(ns a)\n\n(defn x [] 1)\n")
    (sh! dir "git" "add" ".")
    (sh! dir "git" "commit" "-q" "-m" "first")
    (spit (str dir "/a.clj") "(ns a)\n\n(defn x [] 2)\n")
    (spit (str dir "/b.edn") "{}\n")
    (sh! dir "git" "add" ".")
    (sh! dir "git" "commit" "-q" "-m" "second")
    dir))

(deftest real-git-answers-paths-ranges-and-commits
  (let [dir (temp-repo)]
    (binding [history/*runner* (process/->process-git)]
      (testing "paths"
        (let [{:keys [ok]} (history/history dir {:paths ["a.clj"]})]
          (is (= ["second" "first"] (map :subject (:commits ok))))))
      (testing "a range that only the second commit changed"
        (let [{:keys [ok]} (history/history dir {:range {:file "a.clj" :start 3 :end 3}})]
          (is (= ["second" "first"] (map :subject (:commits ok))))
          (is (every? #(= ["a.clj"] (:files %)) (:commits ok)))))
      (testing "one commit and its files"
        (let [{:keys [ok]} (history/history dir {:commit "HEAD"})]
          (is (= 1 (:count ok)))
          (is (= #{"a.clj" "b.edn"} (set (:files (first (:commits ok))))))))
      (testing "git's refusal is an error, not an exception"
        (is (= :history/git-failed
               (:error (history/history dir {:commit "doesnotexist"}))))))))

(deftest no-merges-asks-git-to-leave-merge-commits-out
  (testing "desired: the flag reaches the argv, from a boolean or a string"
    (is (some #{"--no-merges"} (domain/log-argv {:no-merges? true})))
    (is (= {:no-merges? true} (:ok (handler/query-of "/repo" {:no_merges "true"} nil))))
    (is (= {:no-merges? true} (:ok (handler/query-of "/repo" {:no-merges true} nil)))))
  (testing "undesired: merges dropped when not asked"
    (is (not (some #{"--no-merges"} (domain/log-argv {}))))
    (is (= {} (:ok (handler/query-of "/repo" {:no-merges "false"} nil)))))
  (testing "desired: against real git, the merge commit is gone"
    (let [dir (temp-repo)]
      (sh! dir "git" "checkout" "-q" "-b" "side")
      (spit (str dir "/c.clj") "(ns c)\n")
      (sh! dir "git" "add" ".")
      (sh! dir "git" "commit" "-q" "-m" "side")
      (sh! dir "git" "checkout" "-q" "-")
      (spit (str dir "/d.clj") "(ns d)\n")
      (sh! dir "git" "add" ".")
      (sh! dir "git" "commit" "-q" "-m" "main")
      (sh! dir "git" "merge" "-q" "--no-ff" "-m" "merge side" "side")
      (binding [history/*runner* (process/->process-git)]
        (let [subjects (fn [q] (set (map :subject (:commits (:ok (history/history dir q))))))]
          (is (contains? (subjects {}) "merge side"))
          (is (not (contains? (subjects {:no-merges? true}) "merge side")))
          (is (contains? (subjects {:no-merges? true}) "side")))))))

(deftest select-narrows-the-history-answer
  (let [runner (recording (r/ok two-commits))
        body   (fn [params]
                 (json/read-str (:text (handler/handle-history
                                        (merge {:directory "/repo" :runner runner} params)))
                                :key-fn keyword))]
    (testing "desired: only the selected paths, keyed as written, with the command"
      (let [b (body {:select ["count" "commits.*.subject"]})]
        (is (= #{:command :selected :count :commits.*.subject} (set (keys b))))
        (is (= 2 (:count b)))
        (is (= ["feat: one" "fix: two"] (:commits.*.subject b)))))
    (testing "desired: a path that misses is named"
      (is (= ["nope"] (:select-missed (body {:select ["count" "nope"]})))))
    (testing "undesired: no select narrowing anything"
      (is (contains? (body {}) :commits)))))
