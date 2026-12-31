;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.polyglot-test
  "Trifecta for the `scan-polyglot` command surface.

   Hand-written below what a schema cannot state:
     - an ABSENT engine is an error envelope naming what to install, and the
       scope is never scanned. A zero-result scan would read exactly like an
       empty repository — the failure mode this branch exists to prevent
     - the availability probe runs BEFORE any scan work
     - the gates are answered SYNCHRONOUSLY and only the `:index` action is
       dispatched, so an unresolvable scope or a missing engine comes back to
       the caller instead of failing in a background thread
     - a dispatch returns a scan-id and does not carry the scan's numbers;
       those arrive through `status` when the scan finishes
     - the command is registered in the dispatcher's single-source tables:
       the handler map (which the schema :enum and the help listing derive
       from), the index-write gate, and the help prose

   Nothing here starts the engine or a thread: the analyzer is injected and
   `:submit!` runs the thunk inline, so the whole dispatch is observed without
   a race."
  (:require [clojure.test :refer [deftest testing is]]
            [malli.core :as m]
            [hive-carto.cartography.handlers.polyglot :as h]
            [hive-carto.cartography.op-schemas :as op-schemas]
            [hive-carto.cartography.scan.polyglot.cbm :as cbm]
            [hive-carto.cartography.scan.polyglot.ports :as ports]
            [hive-carto.cartography.tools :as tools]
            [hive-carto.cartography.handlers.scan-run :as srun]
            [hive-carto.cartography.handlers.status-view :as sv]
            [clojure.string :as str]
            [hive-carto.cartography.handlers.scan-state :as sstate]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn- json-text [result] (:text result))

(defrecord ProbeAnalyzer [available? probed]
  ports/IPolyglotAnalyzer
  (-provider-id [_] :probe)
  (-available? [_] (swap! probed conj :probe) available?)
  (-row-spec [_] cbm/row-spec)
  (-ensure-index! [_ dir _] (swap! probed conj :index) {:handle dir :indexed? true})
  (-nodes [_ _] [])
  (-edges [_ _] []))

(def ^:private a-report
  {:provider :probe :files 2 :forms 4 :entries 4
   :edges-collected 1 :edges-committed 1 :edges-requested 1 :edges-dropped 0
   :languages #{:py} :warnings []})

(defn- deps
  "Dispatch deps whose every effect is recorded into `log`. `:submit!` runs
   inline: the point is to observe the dispatch, not to exercise threads."
  [log & {:keys [in-flight? plan-action]
          :or   {in-flight? false plan-action :index}}]
  {:plan              (fn [req] {:action     plan-action
                                 :project-id "probe-pid"
                                 :project-dir "/tmp"
                                 :analyzer   (:analyzer req)
                                 :depth      (:depth req)})
   :claim-if-idle!    (fn [pid _] (when-not in-flight?
                                    (swap! log conj [:scheduled pid])
                                    {:scan-id "sid-1"}))
   :submit!           (fn [thunk] (swap! log conj [:submitted]) (thunk))
   :run-planned-scan! (fn [ctx sid] (swap! log conj [:ran (:project-id ctx) sid]))
   :execute!          (fn [ctx] (swap! log conj [:executed (:action ctx)])
                        {:strategy :none :message "analyzer unavailable (probe)"})})

(deftest an-absent-engine-is-an-error-not-an-empty-scan
  (let [probed (atom [])
        out    (h/handle-scan-polyglot {"scope" "/tmp"
                                        "analyzer" (->ProbeAnalyzer false probed)})]
    (is (re-find #"analyzer unavailable" (json-text out)))
    (is (re-find #"\"error\"" (json-text out)))
    (testing "the probe ran and nothing else did"
      (is (= [:probe] @probed)))))

(deftest only-the-index-action-is-dispatched
  ;; The gates are cheap and their answers are what the caller needs NOW. A
  ;; missing engine dispatched into the background would fail where nobody is
  ;; looking, which is the whole reason plan/execute are separable.
  (doseq [action [:unresolvable :unavailable :off :skipped]]
    (testing (str "action " action " answers the caller directly")
      (let [log (atom [])
            out (h/handle-scan-polyglot* (deps log :plan-action action)
                                         {"scope" "/tmp"})]
        (is (re-find #"\"error\"" (json-text out)))
        (is (not-any? #{[:submitted]} @log)
            "a non-index plan must never reach the dispatcher")))))

(deftest a-dispatch-returns-a-scan-id-and-not-the-scans-numbers
  (let [log (atom [])
        out (h/handle-scan-polyglot* (deps log) {"scope" "/tmp" "mode" "moderate"})
        text (json-text out)]
    (testing "the caller learns where the work went"
      (is (re-find #"\"command\":\"scan-polyglot\"" text))
      (is (re-find #"\"status\":\"started\"" text))
      (is (re-find #"\"scan-id\":\"sid-1\"" text))
      (is (re-find #"\"scope\":\"probe-pid\"" text))
      (is (re-find #"\"project-dir\":" text)))
    (testing "and is told how to follow it"
      (is (re-find #"status" text)))
    (testing "the queue identity is persisted BEFORE the work is submitted"
      (is (= [[:scheduled "probe-pid"] [:submitted] [:ran "probe-pid" "sid-1"]] @log))
      (testing "which is what makes an immediate status/cancel deterministic"
        (is (< (.indexOf ^java.util.List @log [:scheduled "probe-pid"])
               (.indexOf ^java.util.List @log [:submitted])))))
    (testing "the report is NOT inlined — it arrives via status when it lands"
      (is (not (re-find #"\"entries\":4" text))))))

(deftest a-scope-already-scanning-is-not-dispatched-twice
  (let [log (atom [])
        out (h/handle-scan-polyglot* (deps log :in-flight? true) {"scope" "/tmp"})]
    (is (re-find #"\"status\":\"running\"" (json-text out)))
    (is (empty? @log) "no queue identity, no submit, no scan")))

(defn run-competing-dispatches
  "Race two directory plans sharing one scope; hold the winner through the
   engine phase, then report the sole worker and the final status provenance."
  [phase]
  (let [states (atom {})
        workers (atom [])
        released (promise)
        entered (promise)
        worker (atom nil)
        persisted (atom [])
        dirs ["/tmp/module-a" "/tmp/module-b"]
        deps {:plan (fn [{:keys [scope]}]
                      {:action :index :project-id "shared-scope" :project-dir scope})
              :claim-if-idle! (fn [pid dir]
                                (when-let [queued (sstate/claim-if-idle!* states pid dir 1000)]
                                  (swap! persisted conj queued)
                                  queued))
              :submit! (fn [work] (reset! worker (future (work))))
              :run-planned-scan! (fn [_ sid]
                                   (let [queued (get @states "shared-scope")]
                                     (swap! states assoc "shared-scope" (assoc queued :status phase :started-at 1000))
                                     (deliver entered true)
                                     @released
                                     (swap! workers conj sid)
                                     (swap! states assoc "shared-scope"
                                            (assoc (select-keys queued [:scan-id :project-dir])
                                                   :status :done :result {:snippets 1 :files 1 :edges 0}))))
              :execute! (fn [_] nil)}
        first-dispatch (h/handle-scan-polyglot* deps {"scope" (first dirs)})
        _ @entered
        second-dispatch (h/handle-scan-polyglot* deps {"scope" (second dirs)})]
    (deliver released true)
    @@worker
    (let [status (sv/render "shared-scope" (get @states "shared-scope"))]
      {:started? (str/includes? (:text first-dispatch) "\"started\"")
       :refused? (str/includes? (:text second-dispatch) "\"running\"")
       :workers (count @workers)
       :persisted (count @persisted)
       :identity-retained? (= (clojure.core/first @workers) (:scan-id status))
       :project-dir (:project-dir status)})))

(deftrifecta competing-polyglot-dispatches
  hive-carto.cartography.handlers.polyglot-test/run-competing-dispatches
  {:golden-path "test/golden/cartography/competing-polyglot-dispatches.edn"
   :cases {:hashes :running :engine-nodes :claimed}
   :pred (fn [{:keys [started? refused? workers persisted identity-retained? project-dir]}]
           (and started? refused? (= 1 workers) (= 1 persisted)
                identity-retained? (= "/tmp/module-a" project-dir)))
   :property-type :pred
   :gen (clojure.test.check.generators/elements [:running :claimed])
   :num-tests 20
   :mutations [["second-worker" (fn [result] (update result :workers inc))]
               ["lost-provenance" (fn [result] (dissoc result :project-dir))]]})

(defn run-polyglot-finalization
  "Exercise the real terminal-state lifecycle and renderer with inert persistence
   and event ports; return only stable wire fields."
  [result]
  (let [pid "polyglot-provenance-fixture"
        previous (get @sstate/scan-state pid)]
    (try
      (swap! sstate/scan-state assoc pid
             {:status :running :started-at 1000 :scan-id "scan-123"
              :project-dir "/tmp/module-a"})
      (let [finished (srun/finalize-scope!*
                      {:persist-and-stamp! (fn [_ _] nil)
                       :emit-scan-finished! (fn [_ _] nil)}
                      pid {:result result})]
        (select-keys (sv/render pid finished)
                     [:scope :status :scan-id :project-dir :result]))
      (finally
        (swap! sstate/scan-state
               (fn [states]
                 (if previous (assoc states pid previous) (dissoc states pid))))))))

(deftrifecta polyglot-final-status-provenance
  hive-carto.cartography.handlers.polyglot-test/run-polyglot-finalization
  {:golden-path "test/golden/cartography/polyglot-final-status-provenance.edn"
   :cases {:clean {:snippets 2 :files 1 :edges 0 :errors []}
           :failed {:snippets 0 :files 0 :edges 0 :errors ["engine failed"]}}
   :pred (fn [status]
           (and (= "scan-123" (:scan-id status))
                (= "/tmp/module-a" (:project-dir status))
                (= "polyglot-provenance-fixture" (:scope status))))
   :property-type :pred
   :gen (clojure.test.check.generators/return
         {:snippets 2 :files 1 :edges 0 :errors []})
   :num-tests 10
   :mutations [["lost-scan-id" (fn [status] (dissoc status :scan-id))]
               ["lost-directory" (fn [status] (dissoc status :project-dir))]]})

(defn run-simultaneous-claims
  "Release two dispatches together against the same scope while their worker
   remains queued; the CAS determines which project directory owns the slot."
  [initial-status]
  (let [states (atom {"shared-scope" {:status initial-status
                                      :finished-at 100}})
        gate (promise)
        submitted (atom [])
        deps {:plan (fn [{:keys [scope]}]
                      {:action :index :project-id "shared-scope" :project-dir scope})
              :claim-if-idle! (fn [pid dir]
                                (sstate/claim-if-idle!* states pid dir 1000))
              :submit! (fn [work] (swap! submitted conj work))
              :run-planned-scan! (fn [_ _] nil)
              :execute! (fn [_] nil)}
        dispatch (fn [dir]
                   (future @gate
                           (h/handle-scan-polyglot* deps {"scope" dir})))
        left (dispatch "/tmp/module-a")
        right (dispatch "/tmp/module-b")]
    (deliver gate true)
    (let [outputs [(:text @left) (:text @right)]
          owner (get @states "shared-scope")]
      {:started (count (filter #(str/includes? % "\"started\"") outputs))
       :refused (count (filter #(str/includes? % "\"running\"") outputs))
       :workers (count @submitted)
       :project-dir-valid? (contains? #{"/tmp/module-a" "/tmp/module-b"}
                                      (:project-dir owner))
       :scan-id? (boolean (:scan-id owner))})))

(deftrifecta simultaneous-polyglot-claims
  hive-carto.cartography.handlers.polyglot-test/run-simultaneous-claims
  {:golden-path "test/golden/cartography/simultaneous-polyglot-claims.edn"
   :cases {:done :done :error :error}
   :pred (fn [{:keys [started refused workers project-dir-valid? scan-id?]}]
           (and (= 1 started) (= 1 refused) (= 1 workers)
                project-dir-valid? scan-id?))
   :property-type :pred
   :gen (clojure.test.check.generators/elements [:done :error])
   :num-tests 30
   :mutations [["double-worker" (fn [result] (update result :workers inc))]
               ["lost-identity" (fn [result] (assoc result :scan-id? false))]]})

(deftest the-callers-mode-reaches-the-plan
  (let [seen (atom nil)
        d    (assoc (deps (atom []))
                    :plan (fn [req] (reset! seen req)
                            {:action :index :project-id "p" :project-dir "/tmp"}))]
    (h/handle-scan-polyglot* d {"scope" "/tmp" "mode" "moderate"})
    (is (= "moderate" (:depth @seen)))
    (is (= :force (:routing @seen)) "an explicit command does not consult the baseline"))
  (testing "mode defaults to fast at the leg, not at the handler"
    (let [seen (atom nil)
          d    (assoc (deps (atom []))
                      :plan (fn [req] (reset! seen req)
                              {:action :index :project-id "p" :project-dir "/tmp"}))]
      (h/handle-scan-polyglot* d {"scope" "/tmp"})
      (is (nil? (:depth @seen))
          "the handler forwards absence; leg/execute! is what defaults it"))))

(deftest the-lifecycle-runs-the-scan-between-running-and-done
  ;; The phase trace written during a scan is only readable if the scope is
  ;; :running while it runs and terminal when it stops.
  (let [events (atom [])
        d      {:claim-queued!   (fn [_ sid] (swap! events conj [:claimed sid]) {:claimed? true})
                :scan-running?   (fn [_] false)
                :seed-running!   (fn [pid] (swap! events conj [:running pid]))
                :finalize-scope! (fn [pid outcome] (swap! events conj [:final pid outcome]))
                :reset-progress! (fn [pid] (swap! events conj [:progress-reset pid]))
                :execute!        (fn [_] (swap! events conj [:scanning]) {:report a-report})}]
    (h/run-planned-scan!* d {:project-id "p" :action :index} "sid-1")
    (is (= [:claimed :running :progress-reset :scanning :final]
           (mapv first @events))
        "claim, then running, then the scan, then terminal")
    (let [[_ _ outcome] (last @events)]
      (testing "the report is projected into the shape the status renderer prints"
        (is (= {:snippets 4 :files 2 :edges 1 :errors [] :warnings []
                :provider-status [{:provider :probe :status :ok :forms 4 :reason nil}]}
               (dissoc (:result outcome) :polyglot))))
      (testing "a clean scan carries no degradation verdict"
        (is (not (contains? (:result outcome) :degraded))))
      (testing "and the full report survives underneath it"
        (is (= a-report (:polyglot (:result outcome))))))))

(deftest a-stale-dispatch-cannot-touch-the-index
  (testing "a claim refused by a newer scan id ends the thunk before any work"
    (let [events (atom [])
          d      {:claim-queued!   (fn [_ _] {:claimed? false})
                  :scan-running?   (fn [_] false)
                  :seed-running!   (fn [_] (swap! events conj :running))
                  :finalize-scope! (fn [_ _] (swap! events conj :final))
                  :reset-progress! (fn [_] (swap! events conj :progress))
                  :execute!        (fn [_] (swap! events conj :scanned) {:report a-report})}]
      (h/run-planned-scan!* d {:project-id "p"} "stale-id")
      (is (empty? @events)))))

(deftest a-throwing-scan-finalizes-as-error-rather-than-hanging-in-running
  (let [outcome (atom nil)
        d       {:claim-queued!   (fn [_ _] {:claimed? true})
                 :scan-running?   (fn [_] false)
                 :seed-running!   (fn [_] nil)
                 :reset-progress! (fn [_] nil)
                 :finalize-scope! (fn [_ o] (reset! outcome o))
                 :execute!        (fn [_] (throw (ex-info "engine died" {})))}]
    (h/run-planned-scan!* d {:project-id "p"} "sid-1")
    (is (= "engine died" (:error @outcome))
        "a scope left in :running forever is unrecoverable without a restart")))

(deftest a-refused-relation-is-a-warning-not-a-failed-scan
  ;; finalize-scope!* reads :errors to choose :error over :done. Warnings must
  ;; not land there, or every large repo's scan reports as failed.
  (is (= [] (:errors (h/report->result (assoc a-report :warnings ["relation X not read"])))))
  (is (= 0 (:files (h/report->result {}))) "a report with no numbers is zero, not nil"))

(deftest a-crashed-provider-does-not-read-as-a-successful-scan
  ;; MEASURED 2026-09-11 (cards 20260911124934 SHAPE-GO-SEGV / 20260911152537):
  ;; a polyglot scan whose providers ALL crashed answered status=done, message
  ;; "Scan complete", providers [null null], errors []. The two crashes lived
  ;; only in a :warnings array. A reader saw a green empty scan and concluded
  ;; the repo had no Go and no Python — for days. `could not look` had
  ;; collapsed into `nothing to find`.
  (let [crashed-report {:provider        nil
                        :status          :crashed
                        :providers       [nil nil]
                        :provider-status [{:provider :go :status :crashed :forms 0
                                           :reason "{:error :host-failed}"}
                                          {:provider :python :status :crashed :forms 0
                                           :reason "{:error :posix-spawn}"}]
                        :files 0 :forms 0 :entries 0 :edges-collected 0 :edges-committed 0
                        :edges-requested 0 :edges-dropped 0 :languages #{}
                        :warnings ["goast: host-failed" "cpython: posix_spawn error 2"]}
        result (h/report->result crashed-report)]
    (testing "a crash is a FIRST-CLASS error, not a warning string finalize ignores"
      (is (seq (:errors result))
          "finalize-scope!* reads :errors to choose :error over :done")
      (is (= 2 (count (:errors result))))
      (is (every? #(re-find #"crashed" %) (:errors result))))
    (testing "the scope is reported NOT indexed, through the ONE :degraded verdict"
      (is (= :providers-crashed (:degraded result))))
    (testing "each provider's outcome is a row a reader can branch on"
      (is (= #{:crashed} (set (map :status (:provider-status result))))))
    (testing "run through the REAL finalize: the terminal scope is :error, not done"
      (let [finished (srun/finalize-scope!*
                      {:persist-and-stamp! (fn [_ _] nil) :emit-scan-finished! (fn [_ _] nil)}
                      "crashed-scope-fixture" {:result result})
            rendered (sv/render "crashed-scope-fixture" finished)]
        (is (= :error (:status finished)))
        (is (= "error" (:status rendered)))
        (is (not (some-> (:message rendered) (str/includes? "Scan complete")))
            "a scan that could-not-look must never render `Scan complete`")))))

(deftest a-partial-crash-flags-error-while-keeping-the-forms-that-did-index
  ;; The SHAPE-GO shape: the engine indexed forms while the native Go tier
  ;; crashed (providers [null "cbm"]). The crash must still surface — a whole
  ;; language went dark — while the forms the engine DID index stay in the
  ;; result underneath, so nothing already indexed is lost to the red status.
  (let [partial {:provider        :cbm
                 :providers       [nil :cbm]
                 :provider-status [{:provider nil  :status :crashed :forms 0
                                    :reason "{:error :host-failed}"}
                                   {:provider :cbm :status :ok :forms 84775 :reason nil}]
                 :files 812 :forms 84775 :entries 84775
                 :edges-collected 30 :edges-committed 30 :edges-requested 30 :edges-dropped 0
                 :languages #{:py} :warnings ["goast: host-failed"]}
        result  (h/report->result partial)]
    (is (seq (:errors result)) "the crashed tier is still an error")
    (is (= :providers-crashed (:degraded result)))
    (testing "the forms the healthy tier indexed are not dropped"
      (is (= 84775 (:snippets result)))
      (is (= 812 (:files result)))
      (is (= partial (:polyglot result))))))

(deftest paths-is-refused-loudly-rather-than-accepted-and-dropped
  ;; :carto/scan-polyglot-args is {:closed false}, so an undeclared key reaches
  ;; the handler and is discarded — accepted, ignored, reported as success.
  ;; Three states rendered as two. The tier cannot honour :paths (the analyzer
  ;; port indexes a project-dir, not a file list), so the honest answer is a
  ;; refusal, and the refusal has to be REACHABLE to be worth anything.
  (let [log (atom [])
        out (h/handle-scan-polyglot* (deps log) {"scope" "/tmp" "paths" ["src/a.go"]})]
    (testing "the caller is told, and told why"
      (is (re-find #"\"error\"" (json-text out)))
      (is (re-find #"paths is not supported" (json-text out)))
      (is (re-find #"project directory" (json-text out))))
    (testing "and nothing was scanned behind the refusal"
      (is (empty? @log))))

  (testing "the refusal is scoped to a NON-EMPTY :paths, not to its presence"
    ;; An empty vector is not a request to narrow, and refusing it would break
    ;; a caller that passes :paths through from a shared params map.
    (doseq [v [nil []]]
      (let [log (atom [])
            out (h/handle-scan-polyglot* (deps log) {"scope" "/tmp" "paths" v})]
        (is (re-find #"\"status\":\"started\"" (json-text out))
            (str "paths " (pr-str v) " must not refuse"))
        (is (seq @log)))))

  (testing "the key is DECLARED at both boundaries, not left unknown-and-dropped"
    (let [declared (fn [s] (set (map first (m/children (m/schema s)))))]
      (is (contains? (declared h/ScanPolyglotParams) :paths)
          "the handler's own params schema")
      (is (contains? (declared (get op-schemas/schemas :carto/scan-polyglot-args))
                     :paths)
          "and the wire schema `describe` reads — declared-and-refused beats
           undeclared-and-dropped"))))

(deftest the-command-is-registered-in-every-single-source-table
  (let [cmds (get-in tools/tool-def [:inputSchema :properties "command" :enum])]
    (testing "the dispatcher accepts it, so the schema :enum and help list it"
      (is (some #{"scan-polyglot"} cmds)))
    (testing "it is gated as a scope-wide index write, like scan/sync/auto"
      (is (contains? @(resolve 'hive-carto.cartography.tools/index-commands) "scan-polyglot")))
    (testing "and it is documented, so it never shows up as :undocumented"
      (is (contains? (:usage @(resolve 'hive-carto.cartography.tools/help-text))
                     "scan-polyglot")))))
