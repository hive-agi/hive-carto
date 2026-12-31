;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.classpath-tools-deps-test
  "Trifecta + behavioural tests for the tools.deps classpath resolver
   adapter. The subprocess is a runner PORT: the trifecta drives a stub
   runner, the process-runner tests use small system binaries."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-dsl.result :as r]
            [hive-test.trifecta :refer [deftrifecta]]
            [malli.core :as m]
            [hive-carto.cartography.formulas.classpath :as cp]
            [hive-carto.cartography.formulas.classpath-tools-deps :as subject]))

(def sep java.io.File/pathSeparator)

(defn- stub-runner
  "Runner port answering `stdout` with exit 0 and recording the request."
  [stdout calls]
  (fn [request]
    (swap! calls conj request)
    {:exit 0 :stdout stdout :timed-out? false :truncated? false}))

(def base-config
  {:executable "/usr/bin/clojure"
   :home "/home/u"
   :aliases [:test]
   :workspace-local-roots ["/work/libs/dsl"]
   :canonicalize-fn identity})

(def session
  {:project-root "/work/proj"
   :root "/tmp/hive-formula-verify-abc"})

(defn resolve-stdout
  "Evidence (or error) for a `clojure -Spath` stdout given as entry vector."
  [entries]
  (let [config (assoc base-config
                      :runner (stub-runner (str/join sep entries) (atom []))
                      :canonicalize-fn identity)
        resolver (subject/tools-deps-resolver config)]
    (cp/resolve-classpath resolver
                          (assoc session :root "/tmp/hive-formula-verify-abc")
                          {})))

(defn summarize
  [result]
  (if (r/err? result)
    {:error (:error result)}
    (let [{:keys [status entries refused shortfalls]} (:ok result)]
      {:status status
       :admitted (mapv (juxt :path :provenance) entries)
       :refused (mapv (juxt :raw :reason) refused)
       :shortfalls shortfalls})))

(def cases
  {:project ["src" "test"]
   :maven ["/home/u/.m2/repository/org/clojure/clojure/1.12.6/clojure-1.12.6.jar"]
   :local ["/work/libs/dsl/src"]
   :materialized ["/tmp/hive-formula-verify-abc/src"]
   :config ["/home/u/.ssh" "src"]
   :empty []})

(def entry-gen
  (gen/elements ["src" "/etc/x" "/home/u/.m2/repository/a/b/1/b-1.jar"
                 "/work/libs/dsl/src" "/opt/z" "../up" "/home/u"]))

(defn evidence-ok?
  [result]
  (and (r/ok? result)
       (m/validate cp/Evidence (:ok result))
       (= (:status (:ok result))
          (if (and (empty? (:refused (:ok result)))
                   (seq (:entries (:ok result))))
            :resolved
            :shortfall))))

(deftrifecta tools-deps-resolution
  hive-carto.cartography.formulas.classpath-tools-deps-test/resolve-stdout
  {:golden-path "test/golden/formulas/classpath/tools_deps.edn"
   :cases cases
   :xf summarize
   :gen (gen/vector entry-gen 0 8)
   :pred evidence-ok?
   :property-type :pred
   :num-tests 100
   :mutations
   [["trust-stdout-verbatim"
     (fn [entries]
       (r/ok {:resolver cp/resolver-identity :status :resolved
              :project-root "/work/proj" :aliases [:test]
              :entries (mapv (fn [e] {:raw e :path e
                                      :provenance :scoped-target-source})
                             entries)
              :refused [] :shortfalls []
              :classpath (str/join sep entries)}))]]})

(deftest command-is-absolute-scrubbed-and-rooted-in-the-session
  (let [calls (atom [])
        resolver (subject/tools-deps-resolver
                  (assoc base-config :runner (stub-runner "src" calls)))]
    (cp/resolve-classpath resolver session {:project-root "/attacker"})
    (let [{:keys [argv dir env timeout-ms output-limit-bytes]} (first @calls)]
      (is (= ["/usr/bin/clojure" "-Spath" "-A:test"] argv))
      (testing "opts never pick the project root"
        (is (= "/work/proj" dir)))
      (is (= (cp/scrubbed-env "/home/u") env))
      (is (pos? timeout-ms))
      (is (pos? output-limit-bytes)))))

(deftest scope-root-fn-supplies-the-root-when-the-session-has-none
  (let [calls (atom [])
        resolver (subject/tools-deps-resolver
                  (assoc base-config
                         :runner (stub-runner "src" calls)
                         :scope-root-fn {"proj" "/work/proj"}))
        result (cp/resolve-classpath resolver {:scope "proj"} {})]
    (is (= "/work/proj" (:dir (first @calls))))
    (is (= :resolved (get-in result [:ok :status])))))

(deftest no-project-root-is-a-shortfall-without-running
  (let [calls (atom [])
        resolver (subject/tools-deps-resolver
                  (assoc base-config :runner (stub-runner "src" calls)))
        result (cp/resolve-classpath resolver {} {})]
    (is (empty? @calls))
    (is (= :shortfall (get-in result [:ok :status])))
    (is (some #{:project-root-unresolved} (get-in result [:ok :shortfalls])))))

(deftest resolver-failures-are-errors-not-evidence
  (doseq [[outcome error]
          [[{:exit 1 :stdout "" :timed-out? false :truncated? false}
            :classpath/resolver-exit]
           [{:exit nil :stdout "" :timed-out? true :truncated? false}
            :classpath/resolver-timeout]
           [{:exit 0 :stdout "src" :timed-out? false :truncated? true}
            :classpath/resolver-output-limit]]]
    (let [resolver (subject/tools-deps-resolver
                    (assoc base-config :runner (constantly outcome)))]
      (is (= error (:error (cp/resolve-classpath resolver session {})))))
    (let [resolver (subject/tools-deps-resolver
                    (assoc base-config
                           :runner (fn [_] (throw (ex-info "boom" {})))))]
      (is (= :classpath/resolver-failed
             (:error (cp/resolve-classpath resolver session {}))))))
  (let [resolver (subject/tools-deps-resolver
                  (assoc base-config :executable "clojure"))]
    (is (= :classpath/resolver-misconfigured
           (:error (cp/resolve-classpath resolver session {}))))))

(deftest process-runner-clears-the-environment
  (let [out (subject/process-runner {:argv ["/usr/bin/env"] :dir "/tmp"
                                     :env {"ONLY" "1"}
                                     :timeout-ms 10000
                                     :output-limit-bytes 4096})]
    (is (= 0 (:exit out)))
    (is (= ["ONLY=1"] (str/split-lines (str/trim (:stdout out)))))))

(deftest process-runner-bounds-time-and-output
  (let [slow (subject/process-runner {:argv ["/bin/sleep" "10"] :dir "/tmp"
                                      :env {} :timeout-ms 200
                                      :output-limit-bytes 4096})]
    (is (:timed-out? slow)))
  (let [loud (subject/process-runner {:argv ["/usr/bin/yes"] :dir "/tmp"
                                      :env {} :timeout-ms 10000
                                      :output-limit-bytes 1000})]
    (is (:truncated? loud))
    (is (<= (count (:stdout loud)) 1000))))
