;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.store-breaker-trifecta-test
  "Trifecta contract for the per-slot read breaker's state machine
   (hive-carto.cartography.store-breaker/admit and /settle).

   The subject replays a SCRIPT of reads against one slot: each read arrives
   `dt` ms after the previous one, asks to be admitted, and when admitted ends
   with an outcome (:answered, :expired or :threw) `dur` ms later. With no
   `dur` the read settles before the next one arrives; with one, later reads
   are admitted while it is still out, and it settles into whatever the slot
   has become since. A read the breaker refuses never reaches the store,
   which is the whole point: the count of reads SENT is what a dead store
   costs.

   Facets:
   - golden: the per-read trace and event log for a dead store, a recovery,
     a throwing probe, a threshold above one, reads left behind by callers
     that gave up, and a read from before an outage that expires, throws or
     is answered after the slot has moved on
   - property: over generated scripts of overlapping reads, a read is sent
     exactly when the slot is closed or its window has elapsed, an answer
     always closes it, at most one probe is out and a half-open slot always
     has one, and a stale expiry or throw changes nothing
   - mutation: a breaker that never opens, one with no window, one whose
     failed probe does not restart the window, one a throw closes, one that
     ignores the threshold, and three that mishandle a stale settlement
     MUST be caught"
  (:require [clojure.test :refer [is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.store-breaker :as breaker]))

(defn- arrivals
  "`calls` as reads with an absolute arrival time. A call is [dt outcome] or
   [dt outcome dur]; `dur` is how long the read stays out (default 0)."
  [calls]
  (map (fn [at [_dt outcome dur] i]
         {:read i :at at :outcome outcome :dur (or dur 0)})
       (rest (reductions + 0 (map first calls)))
       calls
       (range)))

(defn- settle-read
  [settle threshold acc {:keys [read outcome ticket]} now]
  (let [before (:state acc)
        after  (settle before outcome now threshold ticket)]
    (-> acc
        (assoc :state after)
        (update :events conj {:at now :read read :event :settle :outcome outcome
                              :before (:state before) :after (:state after)
                              :changed? (not= before after)}))))

(defn- flush-due
  "Settle every read still out whose end is at or before `upto`, oldest first."
  [settle threshold acc upto]
  (reduce (fn [acc [[at _read :as k] pending]]
            (-> (settle-read settle threshold acc pending at)
                (update :pending dissoc k)))
          acc
          (take-while (fn [[[at _read] _]] (<= at upto)) (:pending acc))))

(defn- arrive
  "One read arrives: whatever ended by now settles first, then the read asks
   to be admitted. Admitted with no duration it settles on the spot, which is
   the sequential case; otherwise it stays out and settles later, carrying
   the ticket it was admitted with."
  [admit settle {:keys [threshold window]} acc {:keys [read at outcome dur]}]
  (let [acc    (flush-due settle threshold acc at)
        before (:state acc)
        after  (admit before at window)
        sent?  (breaker/admitted? before after)
        out    {:read read :outcome outcome :ticket (breaker/ticket after)}
        acc    (-> acc
                   (assoc :state after)
                   (update :events conj
                           (cond-> {:at at :read read :event :admit :sent? sent?
                                    :before (:state before) :after (:state after)}
                             (= :open (:state before))
                             (assoc :open-for (- at (:opened-at before))))))
        acc    (cond
                 (not sent?) acc
                 (zero? dur) (settle-read settle threshold acc out at)
                 :else       (assoc-in acc [:pending [(+ at dur) read]] out))]
    (update acc :calls conj
            (cond-> {:at at :sent? sent? :outcome (when sent? outcome)
                     :state (:state (:state acc))}
              (and sent? (pos? dur)) (assoc :settles-at (+ at dur))))))

(defn- replay
  "Run `script` through the given admit and settle fns. Mutants pass their
   own; they never touch the subject var.

   Answers the per-read trace (:calls, the slot state once the read has been
   admitted or refused, and settled if it took no time) and the full event
   log (:events, every admission and settlement in the order it happened)."
  [admit settle {:keys [threshold window calls] :as script}]
  (let [acc (reduce (fn [acc read] (arrive admit settle script acc read))
                    {:state breaker/closed :pending (sorted-map) :calls [] :events []}
                    (arrivals calls))
        acc (flush-due settle threshold acc Long/MAX_VALUE)]
    (-> (select-keys acc [:state :calls :events])
        (assoc :window window :threshold threshold))))

(defn run-script
  "The breaker's trace for `script`."
  [script]
  (replay breaker/admit breaker/settle script))

(defn- sent
  [result]
  (count (filter :sent? (:calls result))))

(defn- every-100ms
  [n outcome]
  (vec (repeat n [100 outcome])))

(def ^:private cases
  {:dead-store      {:threshold 1 :window 1000 :calls (every-100ms 25 :expired)}
   :healthy-store   {:threshold 1 :window 1000 :calls (every-100ms 6 :answered)}
   :recovery        {:threshold 1 :window 1000
                     :calls [[100 :expired] [100 :expired] [1000 :answered]
                             [1 :answered] [1 :expired]]}
   :throwing-probe  {:threshold 1 :window 1000
                     :calls [[100 :expired] [1000 :threw] [1 :answered]]}
   :throwing-store  {:threshold 1 :window 1000 :calls (every-100ms 6 :threw)}
   :threshold-three {:threshold 3 :window 1000 :calls (every-100ms 5 :expired)}
   :answer-resets   {:threshold 2 :window 1000
                     :calls [[100 :expired] [100 :answered] [100 :expired]
                             [100 :expired] [100 :expired]]}
   ;; OVERLAPPING reads: [dt outcome dur], the read settles `dur` ms after it
   ;; was admitted, with later reads admitted in between.
   ;;
   ;; Ten reads 100ms apart, each out for a 400ms deadline: callers that give
   ;; up early and leave their read behind. The slot opens when the FIRST
   ;; deadline passes, at 500, so four reads are sent, not ten.
   :overlap-dead    {:threshold 1 :window 1000
                     :calls (vec (repeat 10 [100 :expired 400]))}
   ;; A read admitted before the outage (out until 700) expires after the
   ;; slot opened (100), recovered and closed (350). It must not reopen it.
   :stale-expiry    {:threshold 1 :window 200
                     :calls [[0 :expired 700] [0 :expired 100] [350 :answered]
                             [400 :answered]]}
   ;; The same old read THROWS (at 400) while a probe is in flight (350 to
   ;; 650). It must not hand out a second probe to the read at 450.
   :stale-throw     {:threshold 1 :window 200
                     :calls [[0 :threw 400] [0 :expired 100] [350 :expired 300]
                             [100 :answered]]}
   ;; The old read is ANSWERED late (at 400), after the slot opened (100).
   ;; That is the store answering: the slot closes, and the read at 450 is
   ;; sent although the window has not passed.
   :stale-answer    {:threshold 1 :window 1000
                     :calls [[0 :answered 400] [0 :expired 100]
                             [450 :answered]]}})

(def ^:private gen-script
  ;; Two reads in five take no time (the sequential case); the rest stay out
  ;; for up to 600ms, longer than the largest window, so reads overlap, settle
  ;; late and settle into a slot that has opened and recovered since.
  (gen/hash-map
   :threshold (gen/choose 1 3)
   :window    (gen/choose 1 500)
   :calls     (gen/vector
               (gen/tuple (gen/choose 0 300)
                          (gen/elements [:answered :expired :expired :threw])
                          (gen/frequency [[2 (gen/return 0)]
                                          [3 (gen/choose 1 600)]]))
               0 40)))

(defn- admissions-ok?
  "A read is sent exactly when the slot is closed, or open with its window
   elapsed. So nothing is sent inside the window that follows an opening, a
   closed slot refuses nothing, and a slot with a probe out admits nobody."
  [{:keys [window events]}]
  (every? (fn [{:keys [sent? before open-for]}]
            (= sent? (or (= :closed before)
                         (and (= :open before) (>= open-for window)))))
          (filter #(= :admit (:event %)) events)))

(defn- answers-close?
  [{:keys [events]}]
  (every? #(= :closed (:after %))
          (filter #(= :answered (:outcome %)) events)))

(defn- probes-ok?
  "Between two closings at most one probe is out, and a :half-open slot
   always has one: a probe's settlement is the only way out of :half-open."
  [{:keys [events]}]
  (boolean
   (reduce (fn [probes {:keys [event read sent? before after]}]
             (let [probes (cond
                            (and (= :admit event) sent? (= :open before))
                            (conj probes read)
                            (= :settle event) (disj probes read)
                            :else probes)
                   probes (if (= :closed after) #{} probes)]
               (if (and (<= (count probes) 1)
                        (or (not= :half-open after) (= 1 (count probes))))
                 probes
                 (reduced false))))
           #{}
           events)))

(defn- stale-settles-ok?
  "A read that expires or throws after the slot has opened since its
   admission changes nothing. Stated on the trace alone (openings from
   :closed counted between the two events), not on the breaker's epoch."
  [{:keys [events]}]
  (boolean
   (reduce (fn [{:keys [opens admitted] :as acc}
                {:keys [event read outcome before after changed?]}]
             (cond
               (= :admit event)
               (assoc-in acc [:admitted read] opens)

               (and changed? (not= :answered outcome) (not= opens (admitted read)))
               (reduced false)

               (and (= :closed before) (= :open after))
               (update acc :opens inc)

               :else acc))
           {:opens 0 :admitted {}}
           events)))

(defn- trace-ok?
  [{:keys [calls state] :as result}]
  (and (every? #(or (:sent? %) (nil? (:outcome %))) calls)
       (not= :half-open (:state state))
       (admissions-ok? result)
       (answers-close? result)
       (probes-ok? result)
       (stale-settles-ok? result)))

(defn- assert-breaker-cases
  []
  ;; THE contract: 25 reads over 2.5s against a dead store with a 1s window
  ;; reach the store three times (t=100, 1100, 2100), not 25.
  (is (= 3 (sent (run-script (:dead-store cases))))
      "a dead store is read once per window")
  (is (= [100 1100 2100]
         (mapv :at (filter :sent? (:calls (run-script (:dead-store cases))))))
      "a failed probe starts a full new window")
  ;; A healthy store is never refused and never leaves :closed.
  (is (= 6 (sent (run-script (:healthy-store cases)))))
  (is (= breaker/closed (:state (run-script (:healthy-store cases)))))
  ;; Recovery: the probe is answered, the slot closes, reads flow again.
  (is (= [true false true true true]
         (mapv :sent? (:calls (run-script (:recovery cases))))))
  (is (= [:open :open :closed :closed :open]
         (mapv :state (:calls (run-script (:recovery cases))))))
  ;; A throw is not an answer: the probe that throws does not close the slot,
  ;; it hands the probe to the next read.
  (is (= [:open :open :closed]
         (mapv :state (:calls (run-script (:throwing-probe cases))))))
  (is (= [true true true]
         (mapv :sent? (:calls (run-script (:throwing-probe cases))))))
  ;; A throw is not silence either: a store that only throws never opens.
  (is (= 6 (sent (run-script (:throwing-store cases)))))
  (is (= breaker/closed (:state (run-script (:throwing-store cases)))))
  ;; The threshold is honoured: three expiries open, the first two do not.
  (is (= [:closed :closed :open :open :open]
         (mapv :state (:calls (run-script (:threshold-three cases))))))
  (is (= 3 (sent (run-script (:threshold-three cases)))))
  ;; An answer resets the consecutive count.
  (is (= [:closed :closed :closed :open :open]
         (mapv :state (:calls (run-script (:answer-resets cases))))))
  ;; Overlapping reads. Reads left behind by callers that gave up open the
  ;; slot when the first deadline passes: four are sent, six are refused.
  (is (= [100 200 300 400]
         (mapv :at (filter :sent? (:calls (run-script (:overlap-dead cases))))))
      "one deadline of silence opens the slot, whoever is still waiting")
  ;; A read from before the outage expires after the recovery: still closed,
  ;; and the read that follows it is sent.
  (is (= :closed (:state (:state (run-script (:stale-expiry cases)))))
      "a stale expiry does not reopen a recovered slot")
  (is (= [true true true true]
         (mapv :sent? (:calls (run-script (:stale-expiry cases))))))
  ;; A read from before the outage throws while a probe is out: no second probe.
  (is (= [true true true false]
         (mapv :sent? (:calls (run-script (:stale-throw cases)))))
      "a stale throw does not hand out a second probe")
  (is (every? trace-ok? (map run-script (vals cases)))
      "every golden trace satisfies the generated-script property"))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta breaker-script
  hive-carto.cartography.store-breaker-trifecta-test/run-script
  {:golden-path "test/golden/cartography/store-breaker/script.edn"
   :cases       cases
   :gen         gen-script
   :pred        trace-ok?
   :property-type :pred
   :num-tests   300
   :mutations
   [["never-opens"
     ;; The state before this change: every read pays its own deadline.
     (fn [script]
       (replay breaker/admit
               (fn [state outcome now threshold ticket]
                 (if (= :expired outcome)
                   state
                   (breaker/settle state outcome now threshold ticket)))
               script))]
    ["no-window"
     ;; Opens, then lets the very next read through as a probe.
     (fn [script]
       (replay (fn [state now _window] (breaker/admit state now 0))
               breaker/settle
               script))]
    ["failed-probe-keeps-old-window"
     ;; After the first failed probe the window never restarts, so every
     ;; later read is a probe and pays a deadline.
     (fn [script]
       (replay breaker/admit
               (fn [state outcome now threshold ticket]
                 (if (and (= :expired outcome) (= :half-open (:state state)))
                   (assoc state :state :open)
                   (breaker/settle state outcome now threshold ticket)))
               script))]
    ["throw-closes"
     ;; Treats any exception as proof of life.
     (fn [script]
       (replay breaker/admit
               (fn [state outcome now threshold ticket]
                 (breaker/settle state
                                 (if (= :threw outcome) :answered outcome)
                                 now threshold ticket))
               script))]
    ["threshold-ignored"
     (fn [script]
       (replay breaker/admit
               (fn [state outcome now _threshold ticket]
                 (breaker/settle state outcome now 1 ticket))
               script))]
    ["stale-expiry-counts"
     ;; No admission ticket: a read sent before an outage, expiring after the
     ;; recovery, is taken for a fresh miss and reopens the healthy slot.
     (fn [script]
       (replay breaker/admit
               (fn [state outcome now threshold ticket]
                 (if (= :expired outcome)
                   (breaker/settle state outcome now threshold)
                   (breaker/settle state outcome now threshold ticket)))
               script))]
    ["stale-throw-hands-the-probe-on"
     ;; A read from before the outage throws while a probe is out, and the
     ;; slot gives a second probe to the next caller.
     (fn [script]
       (replay breaker/admit
               (fn [state outcome now threshold ticket]
                 (if (= :threw outcome)
                   (breaker/settle state outcome now threshold)
                   (breaker/settle state outcome now threshold ticket)))
               script))]
    ["stale-answer-ignored"
     ;; Treats every stale settlement alike, so a slow answer to an old read
     ;; is thrown away instead of closing the slot.
     (fn [script]
       (replay breaker/admit
               (fn [state outcome now threshold ticket]
                 (if (= ticket (breaker/ticket state))
                   (breaker/settle state outcome now threshold ticket)
                   state))
               script))]]
   :assert assert-breaker-cases})

(comment
  (clojure.test/run-tests 'hive-carto.cartography.store-breaker-trifecta-test))
