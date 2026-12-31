;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.slots-test
  "hive-carto must be able to read and write its own code graph against a
   store that is not hive-mcp. Before `cartography.slots` it could not: twelve
   files each named `hive-mcp.knowledge-graph.slots/*` directly, so the only
   substitutable store was the one already on the classpath — which is why the
   store-dependent tier of the suite could only skip.

   These tests install a store through `runtime.ports` and assert the reads go
   through it. They run cold, with no host present, which is the whole point.

   The shared-store write guard is tested here too. hive-mcp is not on the
   test classpath, so the host is SIMULATED (`with-host-transact` redefines the
   host-var lookup): without that stand-in the guarded branch is unreachable
   and every assertion about it would be vacuous."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.artisan.carto.read.edge-helpers :as eh]
            [hive-carto.cartography.slots :as slots]
            [hive-carto.cartography.repository :as repo]
            [hive-carto.cartography.repository.registry :as reg]
            [hive-carto.cartography.test-support.mem-slot :as mem-slot]
            [hive-carto.runtime.ports :as ports]
            [hive-carto.cartography.handlers.kg-queries :as kq]))

(defn- recording-store
  "A :query port returning `rows`, recording every call into `calls`."
  [calls rows]
  (fn [slot q inputs]
    (swap! calls conj {:slot slot :q q :inputs inputs})
    rows))

(deftest no-store-means-no-capability-not-an-exception
  (testing "cold, with nothing installed, every capability is simply absent"
    (ports/with-ports {}
      (is (nil? (slots/slot-fn :query)))
      (is (false? (slots/available? :query)))
      (is (= #{:query :transact! :pull-entity :store} (slots/missing)))
      (is (nil? (slots/query :carto '[:find ?e :where [?e :kg-edge/scope _]]))
          "a read with no store is nil, never a throw"))))

(deftest an-injected-store-answers-the-reads
  (let [calls (atom [])]
    (ports/with-ports {:kg/slot-query (recording-store calls [[:a] [:b]])}
      (is (true? (slots/available? :query)))
      (is (= [[:a] [:b]]
             (slots/query :carto '[:find ?e :where [?e :kg-edge/scope _]] ["s"])))
      (is (= 1 (count @calls)))
      (is (= :carto (:slot (first @calls))))
      (is (= ["s"] (:inputs (first @calls)))
          "inputs reach the store as a vector, the host's own arity"))))

(deftest inputs-are-optional
  (let [calls (atom [])]
    (ports/with-ports {:kg/slot-query (fn [slot q & more]
                                        (swap! calls conj {:slot slot :q q :more more})
                                        [])}
      (slots/query :carto '[:find ?e :where [?e :kg-edge/scope _]])
      (is (empty? (:more (first @calls)))
          "no inputs means the 2-arity call the host also accepts"))))

(deftest writes-go-through-the-injected-store
  (let [txs (atom [])]
    (ports/with-ports {:kg/slot-transact! (fn [slot tx-data]
                                            (swap! txs conj [slot tx-data])
                                            {:tx-count (count tx-data)})}
      (is (= {:tx-count 2} (slots/transact! :carto [[:db/add 1 :a 1] [:db/add 2 :b 2]])))
      (is (= :carto (ffirst @txs)))))
  (testing "with no store a write is nil — ABSENCE, and only absence: even with
            the shared-store guard armed, nothing manufactures a provider"
    (ports/with-ports {}
      (binding [slots/*allow-shared-store-writes* false]
        (is (nil? (slots/slot-fn :transact!)))
        (is (nil? (slots/transact! :carto [[:db/add 1 :a 1]])))
        (is (= #{:query :transact! :pull-entity :store} (slots/missing))
            "a guarded JVM must not report a capability that has no provider")))))

;; =============================================================================
;; The read path that motivated the seam: an edge probe answering blind-vs-absent
;; without a host.
;; =============================================================================

(deftest the-edge-probe-runs-against-an-injected-store
  (testing "a scope whose store returns relations has edges"
    (ports/with-ports {:kg/slot-query (fn [_slot _q _inputs] [:depends-on :implements])}
      (is (true? (eh/scope-has-edges? "any-scope")))))

  (testing "a scope whose store returns nothing has NO edges — and says so"
    (ports/with-ports {:kg/slot-query (fn [_slot _q _inputs] [])}
      (is (false? (eh/scope-has-edges? "any-scope")))))

  (testing "with no store the probe answers nil — unknown, not empty"
    (ports/with-ports {}
      (is (nil? (eh/scope-has-edges? "any-scope")))
      (is (nil? (eh/carto-slot-query '[:find ?e :where [?e :kg-edge/scope _]] []))))))

(deftest a-failing-store-does-not-take-down-the-probe
  (testing "the read wrapper rescues, so a broken store degrades rather than throws"
    (ports/with-ports {:kg/slot-query (fn [_ _ _] (throw (ex-info "store down" {})))}
      (is (nil? (eh/carto-slot-query '[:find ?e :where [?e :kg-edge/scope _]] [])))
      (is (nil? (eh/scope-has-edges? "any-scope"))
          "a store that is present and failing is 'cannot tell', not 'empty'"))))

(deftest the-verb-boundary-reports-index-health-end-to-end
  (testing "carto_callers on an empty scope answers 0 AND says why, through
            the real handler — the probe is not merely defined, it is wired"
    (ports/with-ports {:kg/slot-query (fn [_slot _q & _] [])}
      (let [txt (:text (kq/handle-carto-callers {:qn "no.such/thing" :scope "ghost"}))]
        (is (str/includes? txt "\"count\":0"))
        (is (str/includes? txt "\"indexed?\":false"))
        (is (str/includes? txt "relation edges")
            "the hint names the EDGE layer, the one this verb reads"))))

  (testing "a scope whose store has edges gets no blind hint"
    (ports/with-ports {:kg/slot-query (fn [_slot _q & _] [:depends-on])}
      (let [txt (:text (kq/handle-carto-callers {:qn "no.such/thing" :scope "live"}))]
        (is (str/includes? txt "\"indexed?\":true"))
        (is (not (str/includes? txt "cannot SEE"))
            "an indexed scope's 0 is trustworthy — no diagnostic")))))

(deftest zero-callers-name-the-stalled-graph-and-scope-debt
  (let [release (promise)
        seen (promise)
        local "/tmp/carto-graph-local.clj"
        foreign "/tmp/carto-graph-foreign.clj"
        mark! (requiring-resolve 'hive-carto.carto-editing.reprojection-owed/mark!)
        clear! (requiring-resolve 'hive-carto.carto-editing.reprojection-owed/clear!)
        query (fn [scope] (hive-carto.cartography.handlers.common/result-payload
                           (kq/handle-carto-callers {:qn "no.such/thing" :scope scope})))]
    (binding [slots/*graph-write-state* (atom {}) slots/*graph-write-timeout-ms* 500]
      (ports/with-ports {:kg/slot-query (fn [_ _ & _] [])
                         :kg/slot-transact! (fn [_ tx]
                                              (if (= :baseline (first tx))
                                                :ok
                                                (do (deliver seen true) @release)))}
        (try
          (slots/transact! :carto [:baseline])
          (let [first-write (future (try (slots/transact! :carto [:blocked])
                                         (catch Exception e (:error (ex-data e)))))]
            (is (= true (deref seen 3000 ::timeout)))
            (is (= :carto/graph-write-timeout (deref first-write 3000 ::timeout))))
          (mark! local "graph-local" "write timed out")
          (mark! foreign "graph-foreign" "write timed out")
          (let [{:keys [count graph-freshness]} (query "graph-local")]
            (is (= 0 count))
            (is (re-matches #"graph as of .+Z, 1 files of this scope newer" (or graph-freshness ""))))
          (is (str/ends-with? (or (:graph-freshness (query "graph-other")) "")
                              ", 0 files of this scope newer"))
          (deliver release :ok)
          (is (= :ready (slots/probe-graph-write! 3000)))
          (is (some? (:graph-freshness (query "graph-local"))) "recovery did not reconcile the file")
          (is (nil? (:graph-freshness (query "graph-other"))))
          (finally (deliver release :ok) (clear! [local foreign])))))))

;; =============================================================================
;; The shared-store write guard: a test JVM must not write the real :carto
;; code graph, and a refused write must never read as a landed one.
;; =============================================================================

(defn- recording-host-transact
  "Stand-in for the host's :transact! var. Records every write that LANDS, so
   a test can assert that a refused write reached nothing."
  [landed]
  (fn [slot tx-data]
    (swap! landed conj [slot tx-data])
    {:tx-count (count tx-data)}))

(defn- with-host-transact
  "Run `f` with the host-var lookup answering `tx!` for :transact! — the
   'a host owning the shared store IS on the classpath' shape. hive-mcp is not
   on the test classpath, so the guarded branch is only reachable this way."
  [tx! f]
  (with-redefs-fn {#'slots/host-fn (fn [k] (when (= k :transact!) tx!))}
    f))

(deftest the-test-alias-arms-the-shared-store-write-guard
  (testing "deps.edn's :test alias sets -Dhive.carto.test=true, so isolation is
            the DEFAULT for every test ns — opt-out, never opt-in"
    (is (false? slots/*allow-shared-store-writes*)
        (str "expected -Dhive.carto.test=true in the :test alias :jvm-opts; "
             "the property reads "
             (pr-str (System/getProperty "hive.carto.test"))))))

(deftest a-carto-write-to-the-shared-store-is-refused-not-landed
  (let [landed (atom [])]
    (binding [slots/*allow-shared-store-writes* false]
      (ports/with-ports {}
        (with-host-transact
          (recording-host-transact landed)
          (fn []
            (testing "the capability still reports PRESENT: the guard wraps the
                      provider it found, it never fakes absence"
              (is (some? (slots/slot-fn :transact!)))
              (is (true? (slots/available? :transact!)))
              (is (not (contains? (slots/missing) :transact!))))
            (testing "a :carto write throws, naming the fixture that makes it legal"
              (let [e (is (thrown? clojure.lang.ExceptionInfo
                                   (slots/transact! :carto [{:kg-edge/id "x"}])))]
                (is (= :carto/shared-store-write-refused (:error (ex-data e))))
                (is (= :carto (:slot (ex-data e))))
                (is (str/includes? (str (ex-message e)) "carto-isolation")
                    "the refusal must name its remedy, not merely fail")))
            (testing "NOTHING reached the store"
              (is (empty? @landed)))
            (testing "an unguarded slot is untouched by the guard"
              (is (= {:tx-count 1} (slots/transact! :heal-test [{:kg-edge/id "y"}])))
              (is (= [:heal-test] (mapv first @landed))))))))))

(deftest the-refusal-reaches-every-repository-write-verb-as-an-err-never-an-ok
  (let [landed (atom [])
        ;; the locator is a read-plane collaborator; the write verbs never touch it
        repository (repo/->slot-repository :carto {:locator ::unused-by-writes})]
    (binding [slots/*allow-shared-store-writes* false]
      (ports/with-ports {}
        (with-host-transact
          (recording-host-transact landed)
          (fn []
            (testing "registry/tx-result THROWS — the contract its callers wrap"
              (is (thrown-with-msg? clojure.lang.ExceptionInfo #"carto-isolation"
                                    (reg/tx-result [{:kg-edge/id "x"}] :carto))))
            (doseq [[verb result]
                    [[:assert-edge!
                      (repo/assert-edge! repository {:kg-edge/id "x"} "hive-carto")]
                     [:transact-rows!
                      (repo/transact-rows! repository [{:kg-edge/id "y"}] "hive-carto")]
                     [:retract-edge!
                      (repo/retract-edge! repository 42 "hive-carto" :i-mean-it)]]]
              (testing (str verb " surfaces the refusal as an err Result")
                (is (r/err? result) (str verb " => " (pr-str result)))
                (is (not (r/ok? result))
                    (str verb " must NOT fold a refused write into a success"))
                (is (= :carto/write-failed (:error result)))
                (is (str/includes? (str (:message result)) "carto-isolation")
                    "the err carries THIS refusal, not some unrelated failure")))
            (testing "no row reached the shared store through any write verb"
              (is (empty? @landed)))))))))

(deftest an-installed-port-answers-normally-under-the-guard
  (testing "the isolation fixtures install a runtime port (mem-slot); the guard
            defers to it, so an ISOLATED test writes :carto exactly as before"
    (let [store  (mem-slot/create!)
          landed (atom [])]
      (try
        (binding [slots/*allow-shared-store-writes* false]
          (ports/with-ports (mem-slot/port-map store)
            (with-host-transact
              (recording-host-transact landed)
              (fn []
                (is (some? (slots/transact! :carto [{:kg-edge/id "iso-1"
                                                     :kg-edge/from "a"
                                                     :kg-edge/to "b"
                                                     :kg-edge/relation :depends-on}])))
                (is (= #{["iso-1"]}
                       (set (slots/query :carto '[:find ?id :where [?e :kg-edge/id ?id]])))
                    "the row landed in the isolated store")
                (is (empty? @landed)
                    "and never in the host's shared store")))))
        (finally (mem-slot/destroy! store))))))

(deftest a-slot-the-host-already-isolated-is-not-refused
  (testing "with a host present, carto-isolation overrides the :carto slot ON
            THE HOST instead of installing a port; that write must still land —
            the guard exists for the SHARED store, not for every :carto write"
    (let [landed (atom [])]
      (binding [slots/*allow-shared-store-writes* false]
        (ports/with-ports {}
          (with-redefs-fn
            {#'slots/host-slot-overrides (constantly (atom {:carto ::a-fresh-store}))
             #'slots/host-fn (fn [k] (when (= k :transact!)
                                       (recording-host-transact landed)))}
            (fn []
              (is (= {:tx-count 1} (slots/transact! :carto [{:kg-edge/id "z"}])))
              (is (= [:carto] (mapv first @landed)))))))))
  (testing "an override map WITHOUT :carto leaves the slot shared, so 'some
            other slot is isolated' does not read as consent"
    (let [landed (atom [])]
      (binding [slots/*allow-shared-store-writes* false]
        (ports/with-ports {}
          (with-redefs-fn
            {#'slots/host-slot-overrides (constantly (atom {:default ::other-store}))
             #'slots/host-fn (fn [k] (when (= k :transact!)
                                       (recording-host-transact landed)))}
            (fn []
              (is (thrown? clojure.lang.ExceptionInfo
                           (slots/transact! :carto [{:kg-edge/id "z"}])))
              (is (empty? @landed)))))))))

(deftest production-keeps-the-unguarded-write-path
  (testing "production writes reach the host on a platform thread without the test guard"
    (let [landed (atom [])
          host   (recording-host-transact landed)]
      (binding [slots/*allow-shared-store-writes* true]
        (ports/with-ports {}
          (with-host-transact
            host
            (fn []
              (is (= {:tx-count 1} (slots/transact! :carto [{:kg-edge/id "p"}])))
              (is (= [:carto] (mapv first @landed))))))))))

;; =============================================================================
;; The :store guard: handing out the live connection is itself the effect.
;; Opening the shared Datalevin store is what migrated it from a test run.
;; =============================================================================

(deftest guarded?-decides-from-capability-slot-and-isolation
  (doseq [[capability slot isolated? expected]
          [[:transact!   :carto     false true]
           [:store       :carto     false true]
           [:transact!   :carto     true  false]
           [:store       :carto     true  false]
           [:store       :heal-test false false]
           [:transact!   :default   false false]
           [:query       :carto     false false]
           [:pull-entity :carto     false false]]]
    (is (= expected (slots/guarded? capability slot isolated?))
        (pr-str [capability slot isolated?]))))

(deftest every-guarded-capability-has-a-wrapper
  (is (= #{:transact! :store} (set (keys @#'slots/guard-wrappers)))
      "slot-fn wraps exactly the capabilities guarded? can refuse"))

(deftest asking-for-the-shared-carto-connection-is-refused
  (let [opened (atom [])
        store  (fn [slot] (swap! opened conj slot) ::a-live-connection)
        guarded (#'slots/guard-store store)]
    (testing "the shared :carto connection throws, with the write refusal's shape"
      (let [e (is (thrown? clojure.lang.ExceptionInfo (guarded :carto)))]
        (is (= :carto/shared-store-open-refused (:error (ex-data e))))
        (is (= :store (:capability (ex-data e))))
        (is (= :carto (:slot (ex-data e))))
        (is (= #{:carto-isolation :carto-sandbox} (:remedy (ex-data e))))
        (is (str/includes? (str (ex-message e)) "carto-isolation"))))
    (testing "nothing was opened"
      (is (empty? @opened)))
    (testing "an unguarded slot passes straight through"
      (is (= ::a-live-connection (guarded :heal-test)))
      (is (= [:heal-test] @opened)))))

(deftest an-installed-store-port-answers-normally-under-the-guard
  (binding [slots/*allow-shared-store-writes* false]
    (ports/with-ports {:kg/slot-store (fn [_slot] ::isolated-conn)}
      (is (= ::isolated-conn ((slots/slot-fn :store) :carto))
          "the isolation fixtures' port is never wrapped"))))
