;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.error-remedy-contract-test
  "Contract over the carto edit and plan verbs, at the seam an agent calls
   (`tools/handle-codebase-map`): every refusal or error answer names a cause
   the caller can act on AND a next step, and an answer about a namespace
   whose reindex is still running says so only when waiting can help.

   The verbs are DERIVED from the dispatcher (`tools/write-commands`, the
   receipt verbs and every *plan verb), so a new write or plan verb is in the
   contract without an edit here. Each is called with no arguments; the
   branch cases below add the refusals a bare call cannot reach.

   The remedy is read from the answer's own :error sentence, or from its
   top-level :hint when :error is a stable keyword code (formula, action_undo:
   other tests and callers match on those codes). Nested :detail and echoed
   values never count.

   Frictions 20261103122820-574d064e, 20261103122851-761e5735,
   20261103122820-25f126f0, 20261103122821-1f4aeef8; review
   20261111123737-46e70bcb.

   Stubs only: the KG resolver is stubbed to miss, projects are temp dirs,
   nothing reaches a live index or another JVM."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.carto-editing.bridges :as bridges]
            [hive-carto.carto-editing.reindex-pending :as pending]
            [hive-carto.cartography.tools :as tools]))

(use-fixtures :each
  (fn [run] (pending/reset-for-test!) (try (run) (finally (pending/reset-for-test!)))))

(defn- temp-dir []
  (doto (io/file (System/getProperty "java.io.tmpdir")
                 (str "erc-" (System/nanoTime) "-" (rand-int 100000)))
    (.mkdirs)))

(defn- temp-project
  "A throwaway project: deps.edn and FILES, a map of relative path -> text.
   Default: src/demo/core.clj declaring `assigned`."
  ([] (temp-project {"src/demo/core.clj" "(ns demo.core)\n\n(defn assigned [x] x)\n"}))
  ([files]
   (let [dir (temp-dir)]
     (spit (io/file dir "deps.edn") "{:paths [\"src\"]}")
     (doseq [[rel text] files]
       (let [f (io/file dir rel)] (io/make-parents f) (spit f text)))
     {:dir  (.getPath dir)
      :file (some->> (first (keys files)) (io/file dir) (.getPath))})))

(def ^:private off-path
  "demo.core declared in a file whose path does not follow the ns, so neither
   the ns->file fallback nor the :project-dir read can find it."
  {"src/other/x.clj" "(ns demo.core)\n\n(defn assigned [x] x)\n"})

(defn- call
  "Decoded answer of the public dispatch for PARAMS, the KG resolver missing."
  [params]
  (with-redefs [bridges/try-resolve (fn [_] (fn [& _] nil))]
    (let [answer (tools/handle-codebase-map (assoc params :timeout-ms 20000))]
      (json/read-str (:text answer) :key-fn keyword))))

(def ^:private next-step
  "An imperative that tells the caller what to do, at the start of a sentence
   or clause, or after `or` / `then` / `either`. \"cannot use X\" is not one."
  #"(?:^|[.;:!?(\u2014\u2013]\s*|\b(?:or|then|either|Either)\s+)(?i:pass|provide|run|retry|use|supply|add|omit|check|name|give|call|declare|include|drop|remove|split|re-?read|wait|set|choose|rename|fix|create|edit|address|specify|read)\b")

(defn- remedy-text
  "Where ANSWER states its remedy: its :error sentence, or its top-level
   :hint when :error is a keyword code (a bare token)."
  [{:keys [error hint]}]
  (if (and (string? error) (str/includes? (str/trim error) " "))
    error
    (when (string? hint) hint)))

(defn- remedy-gaps
  "Why ANSWER, a refusal, fails the contract; empty when it holds."
  [answer]
  (let [text (remedy-text answer)]
    (cond-> []
      (nil? (:error answer))                 (conj :not-a-refusal)
      (nil? text)                            (conj :no-remedy-sentence)
      (and text (not (re-find next-step text))) (conj :no-next-step))))

(defn- derived-verbs
  "Every write verb the dispatcher knows plus every plan verb."
  []
  (into (sorted-set)
        (concat @#'tools/write-commands
                @#'tools/receipt-commands
                (filter #(str/ends-with? % "plan") @#'tools/command-names))))

(defn- branch-cases
  "[verb label params] for refusals a bare call does not reach."
  [{:keys [file]}]
  [["write-form" "no body" {:qn "demo.core/assigned"}]
   ["write-form" "half coord" {:qn "demo.core/assigned" :new-body "(x)" :target-line 3}]
   ["write-form" "inline arity" {:qn "demo.core/assigned" :file file
                                 :target-line 3 :target-col 1 :new-body "(a) (b)"}]
   ["write-form" "inline arity, no qn" {:file file :target-line 3 :target-col 1
                                        :new-body "(a) (b)"}]
   ["write-form" "inline unparseable" {:qn "demo.core/assigned" :file file
                                       :target-line 3 :target-col 1 :new-body "(a"}]
   ["write-form" "inline no form" {:qn "demo.core/assigned" :file file
                                   :target-line 3 :target-col 1 :new-body ";; c"}]
   ["extract-namespace" "no target" {:source-qns ["a.b/c"]}]
   ["extract-namespace" "unindexed" {:preview true :source-qns ["demo.core/nope"]
                                     :target-ns "demo.moved"}]
   ["extract-helper" "no file" {:target-ns "a.b"}]
   ["extract-helper" "bad mode" {:mode "bogus" :target-ns "a.b"}]
   ["find-replace" "no match" {:file file :find "zzz" :replace "y"}]
   ["action_plan" "no qn" {:verb "make-pure"}]
   ["formula" "no selector" {}]])

(deftest every-edit-and-plan-refusal-names-its-cause-and-a-next-step
  (let [proj   (temp-project)
        verbs  (derived-verbs)
        cases  (branch-cases proj)]
    (testing "the derived set holds the verbs this contract was written for"
      (is (set/subset? #{"write-form" "insert-form" "delete-form" "extract-namespace"
                         "extract-helper" "refactor-tx" "raw-splice" "action_plan"}
                       verbs)))
    (testing "branch cases name only derived verbs"
      (is (set/subset? (set (map first cases)) verbs)))
    (doseq [verb verbs]
      (testing (str verb " with no arguments")
        (let [answer (call {:command verb :scope (:dir proj)})]
          (is (= [] (remedy-gaps answer)) (pr-str answer)))))
    (doseq [[verb label params] cases]
      (testing (str verb " " label)
        (let [answer (call (assoc params :command verb :scope (:dir proj)))]
          (is (= [] (remedy-gaps answer)) (pr-str answer)))))))

(deftest inline-arity-refusals-name-the-remedy-that-fits
  (let [{:keys [dir file]} (temp-project)
        err (fn [params] (:error (call (merge {:command "write-form" :scope dir :file file
                                               :target-line 3 :target-col 1} params))))]
    (testing "by qn: the whole enclosing form, by qn"
      (let [e (err {:qn "demo.core/assigned" :new-body "(a) (b)"})]
        (is (str/includes? e "got 2") e)
        (is (str/includes? e "address it by qn") e)))
    (testing "no qn: a positional replace, not a qn the form may not have"
      (let [e (err {:new-body "(a) (b)"})]
        (is (not (str/includes? e "address it by qn")) e)
        (is (str/includes? e "omit :target-col") e)))
    (testing "unparseable body: a balanced form, no double period"
      (let [e (err {:qn "demo.core/assigned" :new-body "(a"})]
        (is (str/includes? e "balanced form") e)
        (is (not (str/includes? e "enclosing form")) e)
        (is (not (str/includes? e "..")) e)))
    (testing "no form at all: one form, or delete-form"
      (let [e (err {:qn "demo.core/assigned" :new-body ";; c"})]
        (is (str/includes? e "got 0") e)
        (is (str/includes? e "delete-form") e)))))

(deftest extract-helper-names-the-mode-the-caller-sent
  (let [{:keys [dir]} (temp-project)
        f (str dir "/src/a/b.clj")
        e (:error (call {:command "extract-helper" :scope dir :mode "bogus" :target-ns "a.b"
                         :target-file f :helper-body "(defn h [] 1)"
                         :caller-rewrites [{:qn "a.c/f" :file f :new-body "(defn f [] (h))"}]
                         :delete-qns [{:qn "a.c/h" :file f}]}))]
    (is (str/includes? e "\"bogus\"") e)
    (is (not (str/includes? e "invalid")) e)))

(defn- extract
  "extract-namespace preview of QNS in DIR, plus extra PARAMS."
  [dir qns & {:as params}]
  (call (merge {:command "extract-namespace" :scope dir :preview true
                :source-qns qns :target-ns "demo.moved"}
               params)))

(deftest a-typo-in-a-pending-namespace-is-a-name-miss-with-its-suggestion
  (testing "the pending file already holds the write: retry/:file cannot help"
    (let [{:keys [dir file]} (temp-project off-path)]
      (pending/mark! file dir)
      (let [answer (extract dir ["demo.core/asigned"])
            err    (:error answer)]
        (is (re-find #"(?i)did you mean" err) err)
        (is (str/includes? err "assigned") err)
        (is (re-find #"(?i)check the name" err) err)
        (is (not (re-find #"(?i)retry" err)) err)
        (is (not (str/includes? err "pass :file")) err)
        (is (= "qn-not-found-in-file" (:reason answer)) (pr-str answer))))))

(deftest an-unparseable-pending-file-says-pending-and-where-to-see-it
  (testing "a write mid-flight left the file unparseable: retry and :file can work"
    (let [{:keys [dir file]} (temp-project {"src/other/x.clj" "(ns demo.core)\n\n(defn assigned [x]\n"})]
      (pending/mark! file dir)
      (let [answer (extract dir ["demo.core/assigned"])
            err    (:error answer)]
        (is (re-find #"(?i)reindex running" err) err)
        (is (re-find #"(?i)retry" err) err)
        (is (str/includes? err ":file") err)
        (is (str/includes? err "carto-editing-status") err)
        (is (str/includes? err ":reindex-pending") err)
        (is (re-find #"(?i)do not run .?carto sync" err) err)
        (is (= "qn-reindex-pending" (:reason answer)) (pr-str answer)))
      (testing "and carto-editing-status does list it"
        (let [status (call {:command "carto-editing-status"})]
          (is (some #(= (.getCanonicalPath (io/file file)) (:file %))
                    (:reindex-pending status))
              (pr-str (:reindex-pending status))))))))

(deftest a-namespace-without-a-pending-reindex-does-not-claim-one
  (let [{:keys [dir]} (temp-project)
        err (:error (extract dir ["demo.core/nope"]))]
    (is (not (re-find #"(?i)reindex" err)) err)))

(deftest extract-namespace-reads-a-pending-file-from-disk
  (testing "the ns lives off its path, so only the pending entry finds it"
    (let [{:keys [dir file]} (temp-project off-path)]
      (pending/mark! file dir)
      (let [answer (extract dir ["demo.core/assigned"])]
        (is (nil? (:error answer)) (pr-str answer))
        (is (true? (:preview? answer)) (pr-str answer))))))

(deftest a-pending-file-of-another-checkout-is-not-read
  (let [other (temp-project off-path)
        mine  (temp-project {"deps.edn.keep" ""})]
    (pending/mark! (:file other) (:dir other))
    (testing "same ns, pending in another directory: not this checkout's"
      (is (nil? (pending/pending-for-ns "demo.core" (:dir mine) (:dir mine))))
      (is (some? (pending/pending-for-ns "demo.core" (:dir other) (:dir other)))))
    (testing "the plan does not resolve against the other checkout's file"
      (let [answer (extract (:dir mine) ["demo.core/assigned"])]
        (is (some? (:error answer)) (pr-str answer))
        (is (not (str/includes? (str (:error answer)) (:dir other))) (pr-str answer))))))

(deftest extract-namespace-passes-file-through
  (testing "the ns lives off its path: only :file reaches it"
    (let [{:keys [dir file]} (temp-project off-path)
          answer (extract dir ["demo.core/assigned"] :file file)]
      (is (nil? (:error answer)) (pr-str answer))
      (is (true? (:preview? answer)) (pr-str answer)))))

(deftest a-settled-reindex-is-no-longer-pending
  (let [{:keys [dir file]} (temp-project)
        started (pending/mark! file dir)]
    (is (pending/pending? file))
    (is (= "demo.core" (:ns (pending/pending-for-ns "demo.core" dir dir))))
    (pending/settle! file started)
    (is (not (pending/pending? file)))
    (testing "a mark newer than the settling pass survives it"
      (pending/mark! file dir)
      (pending/settle! file (- (System/currentTimeMillis) 10000))
      (is (pending/pending? file)))
    (testing "an unsettled mark expires, and prune drops it from the state"
      (binding [pending/*ttl-ms* 0]
        (is (not (pending/pending? file)))
        (is (= {} (pending/prune {"f" {:file "f" :since 0}} 1)))))))
