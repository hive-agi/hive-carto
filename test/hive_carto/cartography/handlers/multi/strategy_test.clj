(ns hive-carto.cartography.handlers.multi.strategy-test
  "IBatchStrategy: the substitutability laws EVERY registered strategy owes,
   the two shipped implementations, and the OCP registry.

   The law suite iterates `strategy/registered`, so a strategy registered later
   is covered by it without a line being added here."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.multi.fake :as fake]
            [hive-carto.cartography.handlers.multi.op :as op]
            [hive-carto.cartography.handlers.multi.ports :as ports]
            [hive-carto.cartography.handlers.multi.schema :as schema]
            [hive-carto.cartography.handlers.multi.strategy :as strategy]))

(defn- normalized
  "Validated ops, the shape a strategy receives."
  [specs dispatcher]
  (mapv (fn [spec]
          (let [o (op/normalize spec)]
            (assoc o :canonical (ports/canonical dispatcher (:command o)))))
        specs))

;; =============================================================================
;; LSP laws — every registered strategy
;; =============================================================================

(deftest every-registered-strategy-obeys-the-port-contract
  (doseq [id (strategy/registered)]
    (testing (str "strategy " id)
      (let [log        (atom [])
            dispatcher (fake/dispatcher log)
            s          (strategy/build id {})
            ops        (normalized ["patterns-list" "patterns-list"] dispatcher)]

        (testing "law 1: strategy-id round-trips through the registry"
          (is (= id (ports/strategy-id s))))

        (testing "law 2: admits? answers nil or a non-blank string, never throws"
          (let [verdict (ports/admits? s ops dispatcher)]
            (is (or (nil? verdict) (and (string? verdict) (seq verdict))))))

        (when (nil? (ports/admits? s ops dispatcher))
          (let [outcome (ports/execute s dispatcher {} ops)]
            (testing "law 3: execute answers ordered, attributable rows"
              (is (= 2 (count (:results outcome))))
              (is (= [0 1] (sort (mapv :i (:results outcome)))))
              (is (every? schema/op-row? (:results outcome))))
            (testing "and it really dispatched"
              (is (= 2 (count @log))))))))))

(deftest a-throwing-handler-never-ends-a-strategy
  (doseq [id (strategy/registered)]
    (testing (str "strategy " id)
      (let [log        (atom [])
            dispatcher (fake/dispatcher log {:throw-on #{"read-form"}})
            s          (strategy/build id {})
            ops        (normalized [{:command "read-form" :qn "a/b"} "patterns-list"]
                                   dispatcher)]
        (when (nil? (ports/admits? s ops dispatcher))
          (let [rows (:results (ports/execute s dispatcher {} ops))]
            (is (= 2 (count rows)) "law 4: a throw is one failed row, not a dead batch")
            (is (= 1 (count (remove :ok? rows))))))))))

;; =============================================================================
;; :sequential
;; =============================================================================

(deftest sequential-admits-everything
  (let [log        (atom [])
        dispatcher (fake/dispatcher log)
        s          (strategy/build :sequential {})]
    (is (nil? (ports/admits? s (normalized [{:command "write-form"}] dispatcher) dispatcher)))))

(deftest sequential-stops-on-error-when-asked
  (let [log        (atom [])
        dispatcher (fake/dispatcher log {:reply {"read-form" {:error "no such form"}}})
        s          (strategy/build :sequential {:stop-on-error? true})
        ops        (normalized [{:command "read-form"} "patterns-list" "patterns-list"]
                               dispatcher)
        outcome    (ports/execute s dispatcher {} ops)]
    (is (= 0 (:stopped-after outcome)))
    (is (= 1 (count @log)) "nothing after the failing op is dispatched")))

(deftest sequential-otherwise-isolates-a-failure
  (let [log        (atom [])
        dispatcher (fake/dispatcher log {:reply {"read-form" {:error "no such form"}}})
        s          (strategy/build :sequential {})
        ops        (normalized [{:command "read-form"} "patterns-list"] dispatcher)
        rows       (:results (ports/execute s dispatcher {} ops))]
    (is (= [false true] (mapv :ok? rows)))
    (is (= 2 (count @log)) "the op after a failure still runs")))

;; =============================================================================
;; :parallel
;; =============================================================================

(deftest parallel-refuses-a-mutating-batch-by-name
  (let [log        (atom [])
        dispatcher (fake/dispatcher log)
        s          (strategy/build :parallel {})
        verdict    (ports/admits? s (normalized [{:command "write-form"}] dispatcher)
                                  dispatcher)]
    (is (string? verdict))
    (is (re-find #"write-form" verdict) "the refusal names the offending command")))

(deftest parallel-refuses-a-batch-that-uses-refs
  (let [log        (atom [])
        dispatcher (fake/dispatcher log)
        s          (strategy/build :parallel {})
        verdict    (ports/admits? s
                                  (normalized [{:command "carto_search"}
                                               {:command "read-form" :qn "$ref:$0.x"}]
                                              dispatcher)
                                  dispatcher)]
    (is (string? verdict))
    (is (re-find #"ref" verdict))))

(deftest parallel-admits-a-read-only-ref-free-batch
  (let [log        (atom [])
        dispatcher (fake/dispatcher log)
        s          (strategy/build :parallel {})]
    (is (nil? (ports/admits? s (normalized ["patterns-list" "patterns-list"] dispatcher)
                             dispatcher)))))

;; =============================================================================
;; Selection + OCP registry
;; =============================================================================

(deftest requested-id-reads-both-spellings
  (is (= :sequential (strategy/requested-id {})))
  (is (= :parallel (strategy/requested-id {:parallel? true})))
  (is (= :parallel (strategy/requested-id {:strategy :parallel})))
  (is (= :parallel (strategy/requested-id {:strategy "parallel"})))
  (is (= :parallel (strategy/requested-id {:strategy ":parallel"}))))

(deftest select-falls-back-to-sequential-and-says-why
  (let [log        (atom [])
        dispatcher (fake/dispatcher log)
        ops        (normalized [{:command "write-form"}] dispatcher)
        chosen     (strategy/select {:parallel? true} ops dispatcher)]
    (is (= :sequential (:id chosen)))
    (is (string? (:refused chosen)))))

(deftest an-unregistered-strategy-is-refused-loudly-not-downgraded-silently
  (let [log        (atom [])
        dispatcher (fake/dispatcher log)
        ops        (normalized ["patterns-list"] dispatcher)
        chosen     (strategy/select {:strategy :no-such} ops dispatcher)]
    (is (= :sequential (:id chosen)))
    (is (re-find #"no strategy named" (:refused chosen)))
    (is (re-find #"sequential" (:refused chosen)) "and it names what IS registered")))

(defrecord NoopStrategy []
  ports/IBatchStrategy
  (strategy-id [_] ::noop)
  (admits? [_ _ops _dispatcher] nil)
  (execute [_ _dispatcher _shared ops]
    {:results (vec (map-indexed (fn [i o] {:i i :command (:canonical o) :ok? true}) ops))}))

(deftest a-new-strategy-is-registered-not-edited-in
  (let [before (strategy/registered)]
    (try
      (strategy/register! ::noop (fn [_] (->NoopStrategy)))
      (is (contains? (set (strategy/registered)) ::noop))
      (let [log        (atom [])
            dispatcher (fake/dispatcher log)
            ops        (normalized ["patterns-list"] dispatcher)
            chosen     (strategy/select {:strategy ::noop} ops dispatcher)]
        (is (= ::noop (:id chosen)))
        (is (nil? (:refused chosen))))
      (finally
        (swap! @#'strategy/registry select-keys before)))))
