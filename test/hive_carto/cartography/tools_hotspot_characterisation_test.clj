;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.tools-hotspot-characterisation-test
  "Characterisation of the three dispatch hotspots of `cartography.tools`:
   `handle-codebase-map`, `derive-scope-from-cwd` and `invoke-with-timeout`.
   Each answer is pinned through the handler port (`tools/*handler-of*`),
   dynamic bindings, admission configuration or temp-dir fixtures."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.admission :as adm]
            [hive-carto.cartography.anchor-annotate :as annotate]
            [hive-carto.cartography.tools :as tools]
            [hive-carto.carto-editing.edit-progress :as progress]
            [hive-carto.carto-editing.operation-events :as operation-events]
            [hive-carto.carto-editing.stripe-lock :as sl]))

(use-fixtures :each (fn [t] (adm/configure!) (try (t) (finally (adm/configure!)))))

(def ^:private derive-scope @#'tools/derive-scope-from-cwd)
(def ^:private invoke @#'tools/invoke-with-timeout)

(defn- decode [answer] (json/read-str (:text answer) :key-fn keyword))

(defn- capture
  "Dispatch PARAMS through `handle-codebase-map` with a stub handler that
   records what it saw. Returns {:answer :seen}."
  ([params] (capture params (fn [_] {:type "text" :text "stub"})))
  ([params respond]
   (let [seen (atom nil)]
     {:answer (binding [tools/*handler-of*
                        (fn [canonical]
                          (fn [p]
                            (reset! seen {:canonical canonical
                                          :params    p
                                          :actor     operation-events/*actor-id*
                                          :call      annotate/*carto-call*
                                          :receipt?  (some? progress/*receipt*)})
                            (respond p)))]
                (tools/handle-codebase-map params))
      :seen @seen})))

;; -----------------------------------------------------------------------------
;; handle-codebase-map
;; -----------------------------------------------------------------------------

(deftest refusals-before-any-handler-runs
  (testing "an unknown command names itself and the separator rule"
    (let [{:keys [answer seen]} (capture {:command "nope-cmd"})]
      (is (nil? seen))
      (is (str/starts-with? (:error (decode answer)) "Unknown command: nope-cmd. Commands are separator-insensitive"))))
  (testing "a write with no scope signal is refused"
    (let [{:keys [answer seen]} (capture {:command "write-form" :qn "a/b" :new-body "(x)"})]
      (is (nil? seen))
      (is (str/starts-with? (:error (decode answer)) "write-form: refusing to write without an explicit scope"))))
  (testing "an index command with no scope signal is refused"
    (let [{:keys [answer seen]} (capture {:command "sync"})]
      (is (nil? seen))
      (is (str/starts-with? (:error (decode answer)) "sync: refusing to index without an explicit scope"))))
  (testing "two different names for one target are refused"
    (let [{:keys [answer seen]} (capture {:command "carto_definition" :qn "a/b" :function "c/d" :scope "s"})]
      (is (nil? seen))
      (is (str/includes? (:error (decode answer)) "carto_definition: carto_definition was given different names"))
      (is (= "carto_definition" (:command (decode answer))))))
  (testing "a closed command refuses a param it does not read"
    (let [{:keys [answer seen]} (capture {:command "insert-form" :file "/tmp/x.clj" :new-body "(x)"
                                          :bogus-param 1 :scope "s"})
          payload (decode answer)]
      (is (nil? seen))
      (is (str/starts-with? (:error payload) "insert-form: "))
      (is (contains? payload :unknown-params))))
  (testing "an invalid qualified name is refused with the coercion message"
    (let [{:keys [answer seen]} (capture {:command "fn" :qn "a/b/c" :scope "s"})]
      (is (nil? seen))
      (is (string? (:error (decode answer)))))))

(deftest help-and-describe-are-answered-without-a-handler
  (let [{:keys [answer seen]} (capture {:command "HELP "})]
    (is (nil? seen))
    (is (some #{"multi"} (:commands (decode answer)))))
  (let [{:keys [answer seen]} (capture {:command "describe"})]
    (is (nil? seen))
    (is (contains? (decode answer) :coverage))))

(deftest a-dispatched-call-sees-normalized-params-and-bindings
  (let [{:keys [answer seen]} (capture {:command "carto fn" :qn " a/b " :scope "proj-x"
                                        :agent_id "ling-7" :_caller_cwd "/tmp"})]
    (is (= {:type "text" :text "stub"} answer))
    (is (= "fn" (:canonical seen)))
    (testing "transport keys are stripped, qn trimmed, provenance stamped"
      (is (= "a/b" (get-in seen [:params :qn])))
      (is (= "proj-x" (get-in seen [:params :scope])))
      (is (= :explicit (get-in seen [:params :scope-source])))
      (is (not-any? #(contains? (:params seen) %) [:command :agent_id :agent-id :_caller_cwd :-caller-cwd])))
    (testing "the caller identity and the call itself are bound for the handler"
      (is (= "ling-7" (:actor seen)))
      (is (= "fn" (get-in seen [:call :command]))))
    (is (false? (:receipt? seen)) "fn carries no write receipt")))

(deftest an-enclosing-actor-survives-a-nested-call-without-identity
  (let [{:keys [seen]} (binding [operation-events/*actor-id* "outer-ling"]
                         (capture {:command "fn" :qn "a/b" :scope "s"}))]
    (is (= "outer-ling" (:actor seen)))))

(deftest scope-optional-commands-are-not-enriched
  (let [{:keys [seen]} (capture {:command "datalog" :datalog "[:find ?e :where [?e :x]]"})]
    (is (= "datalog" (:canonical seen)))
    (is (not (contains? (:params seen) :scope)))
    (is (not (contains? (:params seen) :scope-source)))))

(deftest a-read-command-without-scope-is-enriched-and-stamped-derived
  (let [{:keys [seen]} (capture {:command "fn" :qn "a/b"})]
    (is (= :server-cwd (get-in seen [:params :scope-source])))))

(deftest a-read-command-without-scope-takes-the-callers-cwd
  (let [{:keys [seen]} (binding [tools/*scope-ports*
                                 (assoc tools/*scope-ports*
                                        :caller-root (fn [cwd] (str "root-of:" cwd)))]
                         (capture {:command "fn" :qn "a/b" :_caller_cwd "/caller"}))]
    (is (= :caller-cwd (get-in seen [:params :scope-source])))
    (is (= "root-of:/caller" (get-in seen [:params :scope])))))

(deftest write-commands-fold-preview-spellings-and-carry-a-receipt
  (let [{:keys [seen]} (capture {:command "write-form" :qn "a/b" :new-body "(x)"
                                 :scope "s" :dry-run true})]
    (is (true? (get-in seen [:params :preview?])))
    (is (true? (:receipt? seen)))))

(deftest a-write-command-with-an-absolute-file-takes-the-file-scope
  (let [proj (doto (java.io.File/createTempFile "carto-char-proj" "") (.delete) (.mkdirs))
        file (io/file proj "src" "a.clj")]
    (try
      (io/make-parents file)
      (spit file "(ns a)")
      (spit (io/file proj ".hive-project.edn") (pr-str {:project-id "char-proj"}))
      (let [{:keys [seen]} (capture {:command "write-form" :qn "a/b" :new-body "(x)"
                                     :file (.getAbsolutePath file)})]
        (is (= "write-form" (:canonical seen)))
        (is (string? (get-in seen [:params :scope]))))
      (finally (doseq [^java.io.File f (reverse (file-seq proj))] (.delete f))))))

(deftest handler-failures-become-loud-answers
  (testing "a throwing non-receipt handler answers '<cmd> failed: <msg>'"
    (let [{:keys [answer]} (capture {:command "fn" :qn "a/b" :scope "s"}
                                    (fn [_] (throw (ex-info "kaboom" {}))))]
      (is (= "fn failed: kaboom" (:error (decode answer))))))
  (testing "a throwing receipt handler with no receipt answers write-outcome unknown"
    (let [{:keys [answer]} (capture {:command "write-form" :qn "a/b" :new-body "(x)" :scope "s"}
                                    (fn [_] (throw (ex-info "kaboom" {}))))
          payload (decode answer)]
      (is (false? (:ok? payload)))
      (is (= "unknown" (:write-outcome payload)))))
  (testing "an unbounded call (:timeout 0) propagates to the boundary guard"
    (let [{:keys [answer]} (capture {:command "fn" :qn "a/b" :scope "s" :timeout 0}
                                    (fn [_] (throw (ex-info "direct" {}))))]
      (is (= "fn failed: direct" (:error (decode answer)))))))

(deftest a-call-past-its-budget-times-out
  (let [{:keys [answer]} (capture {:command "fn" :qn "a/b" :scope "s" :timeout-ms 100}
                                  (fn [_] (Thread/sleep 1500) {:type "text" :text "late"}))]
    (is (str/starts-with? (:error (decode answer)) "fn timed out after 0.1s"))))

;; -----------------------------------------------------------------------------
;; derive-scope-from-cwd
;; -----------------------------------------------------------------------------

(defn- tmpdir ^java.io.File [prefix]
  (doto (java.io.File/createTempFile prefix "") (.delete) (.mkdirs)))

(defn- manifest! [dir pid] (spit (io/file dir ".hive-project.edn") (pr-str {:project-id pid})))

(defn- rm-rf! [^java.io.File d] (doseq [^java.io.File f (reverse (file-seq d))] (.delete f)))

(deftest derive-scope-characterisation
  (let [root  (tmpdir "carto-char-derive")
        child (io/file root "a" "b")
        gdir  (io/file root "g")]
    (try
      (.mkdirs child)
      (.mkdirs gdir)
      (manifest! root "char-root")
      (manifest! gdir "global")
      (testing "a :file_path alias resolves through its parent directory"
        (is (= "char-root" (derive-scope {:file_path (.getPath (io/file child "x.clj"))}))))
      (testing "a :file-path alias resolves the same way"
        (is (= "char-root" (derive-scope {:file-path (.getPath (io/file child "x.clj"))}))))
      (testing "a 'global' manifest is never an answer, direct or walked up to"
        (is (nil? (derive-scope {:directory (.getPath gdir)}))))
      (testing "strict with a direct 'global' manifest refuses"
        (is (nil? (derive-scope {:directory (.getPath gdir) :strict? true}))))
      (testing "a blank :file falls back to the server cwd"
        (is (= (derive-scope {:directory (System/getProperty "user.dir")})
               (derive-scope {:file "  "}))))
      (finally (rm-rf! root))))
  (testing "no manifest anywhere answers nil"
    (let [d (tmpdir "carto-char-none")]
      (try
        (is (nil? (derive-scope {:directory (.getPath d)})))
        (finally (rm-rf! d)))))
  (testing "only a 'global' ancestor answers nil"
    (let [d (tmpdir "carto-char-global")
          c (io/file d "c")]
      (try
        (.mkdirs c)
        (manifest! d "global")
        (is (nil? (derive-scope {:directory (.getPath c)})))
        (finally (rm-rf! d))))))

;; -----------------------------------------------------------------------------
;; invoke-with-timeout
;; -----------------------------------------------------------------------------

(deftest invoke-binds-the-call-and-conveys-it-to-the-worker
  (let [seen (atom nil)
        out  (binding [operation-events/*actor-id* "ling-9"]
               (invoke "carto_callers"
                       (fn [p]
                         (reset! seen {:call    annotate/*carto-call*
                                       :holder  (:op sl/*holder-context*)
                                       :lane    adm/*admitted*
                                       :budget  progress/*call-timeout-ms*
                                       :receipt progress/*receipt*})
                         {:echo p})
                       {:scope "s"} 1000))]
    (is (= {:echo {:scope "s"}} out))
    (is (= {:command "carto_callers" :params {:scope "s"}} (:call @seen)))
    (is (= "carto_callers by ling-9" (:holder @seen)))
    (is (= :read (:lane @seen)))
    (is (= 1000 (:budget @seen)))
    (is (nil? (:receipt @seen)) "a non-receipt command gets no receipt")))

(deftest invoke-gives-a-receipt-command-its-own-receipt
  (let [seen (atom nil)]
    (invoke "find-replace" (fn [_] (reset! seen progress/*receipt*) :ok) {} 1000)
    (is (instance? clojure.lang.Atom @seen))))

(deftest invoke-rejected-by-admission-runs-nothing
  (adm/configure! {:heavy {:permits 1 :max-waiting 0 :wait-ms 50}})
  (let [held (adm/admit! :heavy {:command "structural-grep" :scope "/r"})
        ran  (atom false)]
    (try
      (let [out (invoke "structural-grep" (fn [_] (reset! ran true)) {} 1000)]
        (is (false? @ran))
        (is (str/starts-with? (:error (decode out)) "structural-grep was not started")))
      (finally ((:release held))))))

(deftest invoke-unbounded-releases-the-permit-and-propagates
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"direct"
                        (invoke "carto_callers" (fn [_] (throw (ex-info "direct" {}))) {} nil)))
  (is (= 0 (get-in (adm/snapshot) [:read :running]))))

(deftest invoke-receipt-command-exception-answers-from-the-receipt
  (let [out (invoke "write-form"
                    (fn [_]
                      (reset! progress/*receipt* {:command "write-form" :applied? true
                                                  :journaled? true :file "/tmp/w.clj"})
                      (throw (ex-info "after journal" {})))
                    {} 1000)
        payload (decode out)]
    (is (true? (:applied? payload)))
    (is (true? (:ok? payload)))))
