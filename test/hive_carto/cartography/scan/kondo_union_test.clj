;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.kondo-union-test
  "Contract for the bounded kondo pass a FULL scan runs once, and for the
   report the scan makes of it ([CARTO-SCAN-VS-SYNC-FIDELITY] items 1-2,
   [CARTO-RECALL]).

   `edge-union-test` pins the union itself. This pins the PASS that feeds it:
   both halves it returns (the call edges, and the var definitions a degraded
   scan recovers protocol methods from) and its :status. An enrichment bolted
   onto the scan's critical path must degrade to empty halves on every
   failure mode rather than abort the scan or block it, because the union's
   whole point is that it can only ADD; a pass that throws would make a full
   scan strictly worse than not having the fidelity repair at all. Each
   failure names itself in :status, so the scan reports what it lost instead
   of passing it off as a project with no calls.

   Every failure mode is asserted against a NON-VACUITY control
   (`the-pass-is-not-vacuously-empty`): without it, a pass that always
   returned empty halves would satisfy all of them."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.scan.kondo-union :as kondo-union]
            [hive-carto.cartography.test-support.carto-sandbox :as sandbox]
            [hive-test.trifecta :refer [deftrifecta]]
            [malli.core :as m]
            [hive-contracts.registry :as contracts]
            [hive-carto.cartography.scan :as scan]))

(defn- row
  "One kondo-shaped call edge, in the same shape edge-union-test uses."
  [caller line]
  {:caller-ns "acme.core" :caller-fn caller
   :callee-ns "acme.dep"  :callee-fn "g"
   :file "/r/a.clj" :line line :col 3 :source-type :automated})

(defn- mark-enriched
  "A stand-in for the scan's call-graph enrichment that leaves a visible mark,
   so a pass that skipped `enrich-fn` cannot pass for one that ran it."
  [call-graph]
  (mapv #(assoc % :enriched? true) call-graph))

(def ^:private analyze
  "The production pass, captured before any mutant replaces the var root, so
   each mutant below perturbs the REAL outcome instead of re-implementing it."
  kondo-union/analyze)

(def ^:private report
  "The production report, captured for the same reason."
  kondo-union/report)

;; -----------------------------------------------------------------------------
;; analyze
;; -----------------------------------------------------------------------------

(def ^:private analysis-args-gen
  "Args for a pass whose resolver answers generated rows: 1-5 call rows and
   1-5 var-defs. Every row carries :i, its position, plus :calls-n and
   :defs-n, the size of each half the resolver gave, so the property judges
   the output against the input from the output alone."
  (gen/let [lines (gen/vector (gen/choose 1 500) 1 5)
            names (gen/vector (gen/elements '[m n o connected? subscribe!]) 1 5)]
    (let [tag   (fn [i r] (assoc r :i i :calls-n (count lines) :defs-n (count names)))
          calls (vec (map-indexed (fn [i line] (tag i (row (str "f" i) line))) lines))
          defs  (vec (map-indexed (fn [i nm] (tag i {:ns 'a.proto :name nm :row (inc i)})) names))]
      [["/r/a.clj"] identity
       {:resolve-fn (fn [_] {:call-graph calls :var-defs defs})}])))

(defn- passes-both-halves-through?
  "Output-only oracle for a completed pass over generated rows: a valid
   Outcome with :status :ok, whose two halves are the resolver's rows,
   complete and in order."
  [{:keys [status call-graph var-defs] :as out}]
  (let [{:keys [calls-n defs-n]} (first var-defs)]
    (boolean
     (and (m/validate kondo-union/Outcome out)
          (= :ok status)
          (some? calls-n)
          (= (range calls-n) (map :i call-graph))
          (= (range defs-n) (map :i var-defs))))))

(deftrifecta kondo-union-analysis-contract
  hive-carto.cartography.scan.kondo-union/analyze
  {:golden-path "test/golden/cartography/scan/kondo-union-analysis.edn"
   :cases {:empty   [["/r/a.clj"] identity
                     {:resolve-fn (fn [_] {:call-graph [] :var-defs []})}]
           :method  [["/r/a.clj"] mark-enriched
                     {:resolve-fn (fn [_] {:call-graph [(row "f" 10)]
                                           :var-defs   [{:ns 'a.proto :name 'm :row 3}]})}]
           :error   [["/r/a.clj"] identity
                     {:resolve-fn (fn [_] {:error   :analysis/kondo-unavailable
                                           :message "clj-kondo.core not on classpath"})}]
           :threw   [["/r/a.clj"] identity
                     {:resolve-fn (fn [_] (throw (ex-info "kondo blew up" {})))}]
           :timeout [["/r/a.clj"] identity
                     {:timeout-ms 1
                      :resolve-fn (fn [_] (Thread/sleep 200) {:call-graph [(row "f" 10)]})}]
           :no-clj  [["/r/deps.edn"] identity nil]}
   :apply? true
   :gen analysis-args-gen
   :pred passes-both-halves-through?
   :property-type :pred-fn
   :num-tests 30
   :mutations [["drop var-defs (the base behaviour: call graph only)"
                (fn [& args] (assoc (apply analyze args) :var-defs []))]
               ["drop the call graph"
                (fn [& args] (assoc (apply analyze args) :call-graph []))]
               ["skip the enrichment"
                (fn [files _ opts] (analyze files identity opts))]
               ["report every pass as complete"
                (fn [& args] (assoc (apply analyze args) :status :ok))]
               ["report a timeout as an error"
                (fn [& args] (let [out (apply analyze args)]
                               (cond-> out (= :timeout (:status out)) (assoc :status :error))))]
               ["forget why the pass failed"
                (fn [& args] (dissoc (apply analyze args) :error :message))]]})

(defn- run
  "Drive the pass with an injected resolver and identity enrichment, so
   anything in the result came from the resolver."
  [resolve-fn & {:keys [timeout-ms]}]
  (kondo-union/analyze ["/r/a.clj"] identity
                       (cond-> {:resolve-fn resolve-fn}
                         timeout-ms (assoc :timeout-ms timeout-ms))))

(deftest the-pass-is-not-vacuously-empty
  ;; The control every other test here depends on. If this goes red, the
  ;; degradation tests below are all passing for the wrong reason.
  (let [out (run (fn [_] {:call-graph [(row "f" 10) (row "h" 20)]
                          :var-defs   [{:ns 'a.proto :name 'm}]}))]
    (is (= :ok (:status out)))
    (is (= #{"f" "h"} (set (map :caller-fn (:call-graph out)))))
    (is (= [{:ns 'a.proto :name 'm}] (:var-defs out)))))

(deftest a-kondo-error-yields-no-edges
  (testing "resolve-for-files reports {:error ...}: both halves degrade and the
            status says why, so the scan reports the loss and keeps the LSP
            graph alone"
    (is (= {:call-graph [] :var-defs [] :status :error
            :error :kondo/absent :message "not on classpath"}
           (run (fn [_] {:error :kondo/absent :message "not on classpath"}))))))

(deftest a-throwing-resolver-yields-no-edges
  (testing "a bad file, a kondo bug, an OOM inside the pass: the scan survives"
    (is (= {:call-graph [] :var-defs [] :status :error
            :error :analysis/kondo-union-threw :message "kondo blew up"}
           (run (fn [_] (throw (ex-info "kondo blew up" {}))))))))

(deftest a-throwing-enrichment-yields-no-edges
  (testing "the scan's own enrichment runs inside the pass's guard as well"
    (is (= {:call-graph [] :var-defs [] :status :error
            :error :analysis/kondo-union-threw :message "remap blew up"}
           (kondo-union/analyze ["/r/a.clj"]
                                (fn [_] (throw (ex-info "remap blew up" {})))
                                {:resolve-fn (fn [_] {:call-graph [(row "f" 10)]
                                                      :var-defs   []})})))))

(deftest a-timeout-yields-no-edges-and-does-not-block-the-scan
  (let [started (System/nanoTime)
        out     (run (fn [_] (Thread/sleep 10000) {:call-graph [(row "f" 10)]})
                     :timeout-ms 100)
        ms      (/ (- (System/nanoTime) started) 1e6)]
    (is (= {:call-graph [] :var-defs [] :status :timeout} out))
    (is (< ms 5000)
        (str "the pass must abandon the future at its budget, not join it; took " ms "ms"))))

(deftest no-clj-members-costs-nothing
  ;; The REAL resolver, so this exercises the production filter rather than a
  ;; stub's idea of it: kondo never runs when nothing in :files is clj.
  (testing "an edn-only file set returns empty halves, :ok, without invoking kondo"
    (is (= {:call-graph [] :var-defs [] :status :ok}
           (kondo-union/analyze ["/r/deps.edn" "/r/bb.edn"] identity nil)))))

(deftest the-default-seams-are-wired
  ;; nil opts is what scan-project-full! passes in production. It must reach
  ;; the real resolver and the real budget: a default that silently resolved
  ;; to nil would make the whole pass a no-op while every test above stayed
  ;; green. Real kondo over real files, so BOTH halves must come back full.
  (let [{:keys [value]}
        (sandbox/run!
         {:tree {"src/a/proto.clj" "(ns a.proto)\n(defprotocol P\n  (m [this]))\n"
                 "src/a/user.clj"  "(ns a.user (:require [a.proto :as p]))\n(defn use-m [x] (p/m x))\n"}}
         (fn [{:keys [files]}]
           (kondo-union/analyze (vec (vals files)) identity nil)))]
    (is (= :ok (:status value)) (pr-str value))
    (is (some #(and (= 'a.proto (:callee-ns %)) (= 'm (:callee-fn %))) (:call-graph value)))
    (is (some #(and (= 'a.proto (:ns %)) (= 'm (:name %)) (seq (:arglists %)))
              (:var-defs value)))))

;; -----------------------------------------------------------------------------
;; report
;; -----------------------------------------------------------------------------

(def ^:private outcome-gen
  "Outcomes as `analyze` returns them: every status, with and without the
   failure's name and message."
  (gen/let [status  (gen/elements [:ok :timeout :error])
            error   (gen/elements [nil :analysis/kondo-unavailable :analysis/kondo-union-threw])
            message (gen/elements [nil "clj-kondo.core not on classpath"])
            calls   (gen/vector (gen/fmap #(row "f" %) (gen/choose 1 50)) 0 3)]
    (if (= :ok status)
      {:call-graph calls :var-defs [] :status :ok}
      (cond-> {:call-graph [] :var-defs [] :status status}
        error   (assoc :error error)
        message (assoc :message message)))))

(defn- report-holds?
  "The report carries the status and none of the halves, and warns exactly
   when the pass did not complete, naming the status and any error."
  [{:keys [kondo-union warning]}]
  (let [{:keys [status error]} kondo-union]
    (boolean
     (and (contains? #{:ok :timeout :error} status)
          (empty? (dissoc kondo-union :status :error :message))
          (if (= :ok status)
            (nil? warning)
            (and (string? warning)
                 (str/includes? warning (name status))
                 (or (nil? error) (str/includes? warning (str error)))))))))

(deftrifecta kondo-union-report-contract
  hive-carto.cartography.scan.kondo-union/report
  {:golden-path "test/golden/cartography/scan/kondo-union-report.edn"
   :cases {:ok      {:call-graph [(row "f" 10)] :var-defs [{:ns 'a.proto :name 'm}]
                     :status :ok}
           :timeout {:call-graph [] :var-defs [] :status :timeout}
           :error   {:call-graph [] :var-defs [] :status :error
                     :error :analysis/kondo-unavailable
                     :message "clj-kondo.core not on classpath"}
           :threw   {:call-graph [] :var-defs [] :status :error
                     :error :analysis/kondo-union-threw}}
   :gen outcome-gen
   :pred report-holds?
   :num-tests 60
   :mutations [["never warn"
                (fn [o] (assoc (report o) :warning nil))]
               ["warn on every pass"
                (fn [o] (assoc (report o) :warning "clj-kondo union pass"))]
               ["forget why the pass failed"
                (fn [o] (update (report o) :kondo-union dissoc :error :message))]
               ["carry the halves into the scan result"
                (fn [o] (assoc (report o) :kondo-union o))]]})

(def ^:private merge-into-result kondo-union/merge-into-result)

(def ^:private merge-args-gen
  (gen/let [outcome outcome-gen
            warnings (gen/vector (gen/elements ["prior warning" "another warning"]) 0 3)]
    (let [{:keys [kondo-union warning] :as pass-report} (report outcome)]
      [{:warnings warnings :expected-status (:status kondo-union)
        :expected-warnings (cond-> warnings warning (conj warning))}
       pass-report])))

(defn- merged-report-holds?
  [{:keys [kondo-union warnings expected-status expected-warnings]}]
  (and (= expected-status (:status kondo-union))
       (= expected-warnings warnings)))

(deftrifecta kondo-union-result-merge-contract
  hive-carto.cartography.scan.kondo-union/merge-into-result
  {:golden-path "test/golden/cartography/scan/kondo-union-result-merge.edn"
   :cases {:ok [{:snippets 2 :warnings ["prior"]}
                {:kondo-union {:status :ok} :warning nil}]
           :timeout [{:snippets 0 :warnings []}
                     {:kondo-union {:status :timeout} :warning "pass timed out"}]
           :error [{:errors ["elsewhere"]}
                   {:kondo-union {:status :error :error :analysis/kondo-unavailable}
                    :warning "pass failed"}]
           :early-return [{:snippets 0 :errors [:lsp-failed]
                           :warnings ["degraded scan: no .clj sources found on disk"]}
                          {:kondo-union {:status :ok} :warning nil}]}
   :apply? true
   :gen merge-args-gen
   :pred merged-report-holds?
   :property-type :pred-fn
   :num-tests 100
   :mutations [["drop warning" (fn [result pass-report]
                                  (merge-into-result result (dissoc pass-report :warning)))]
               ["drop key" (fn [result pass-report]
                               (dissoc (merge-into-result result pass-report) :kondo-union))]
               ["warn on ok" (fn [result pass-report]
                                (merge-into-result result (assoc pass-report :warning "unexpected")))]]})

(deftest early-return-also-reports-kondo-outcome
  (is (= {:snippets 0 :errors [:lsp-failed]
          :warnings ["degraded scan: no .clj sources found on disk"]
          :kondo-union {:status :ok}}
         (kondo-union/merge-into-result
          {:snippets 0 :errors [:lsp-failed]
           :warnings ["degraded scan: no .clj sources found on disk"]}
          (kondo-union/report {:status :ok :call-graph [] :var-defs []})))))

(defn- without-code-intel
  "Exercise degraded scanning through the ICodeIntel registry port and restore its provider."
  [f]
  (let [prior (when (contracts/registered? :ICodeIntel)
                (contracts/provider :ICodeIntel))]
    (contracts/unregister! :ICodeIntel)
    (try (f)
         (finally (when prior (contracts/register! :ICodeIntel prior))))))

(deftest production-early-return-reports-kondo-outcome
  (let [{:keys [status value error]}
        (sandbox/run!
         {:tree {"deps.edn" "{:paths [\"src\"]}\n"
                 "src/notes.txt" "no Clojure sources\n"}}
         (fn [{:keys [root]}]
           (without-code-intel
            #(scan/scan-project-full! {:scope root}))))]
    (is (= :ok status) (pr-str error))
    (is (= {:status :ok} (:kondo-union value)) (pr-str value))
    (is (some #{"degraded scan: no .clj sources found on disk"} (:warnings value))
        (pr-str value))
    (is (seq (:errors value)) (pr-str value))))
