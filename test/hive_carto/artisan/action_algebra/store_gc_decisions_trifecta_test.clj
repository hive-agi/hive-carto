;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.store-gc-decisions-trifecta-test
  "Trifectas (golden + property + mutation) for the PURE decisions of the
   action-log storage-GC watcher: `gc-gate`, `gc-trigger`, `next-backoff-ms`,
   `backoff-after`, `blob-sweep-plan`, `hard-cap-decision`,
   `snapshot-ref-hashes`, `size-log-events`. Values in, values out: no
   store, no clock, no thread."
  (:require [clojure.test.check.generators :as gen]
            [hive-carto.artisan.action-algebra.store :as store]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private hour (* 60 60 1000))
(def ^:private policy {:backoff-base-ms (* 2 hour) :backoff-max-ms (* 24 hour)})

;; ---------------------------------------------------------------------------
;; gc-gate: why a tick runs no pass, nil when it runs one
;; ---------------------------------------------------------------------------

(def ^:private gen-backoff
  (gen/one-of [(gen/return nil)
               (gen/fmap (fn [[ms until]] {:ms ms :until until})
                         (gen/tuple (gen/large-integer* {:min 1 :max (* 24 hour)})
                                    (gen/large-integer* {:min 0 :max 1000})))]))

(def ^:private gen-gate-args
  (gen/fmap (fn [[in-flight? backoff file? enabled? over? due? now]]
              [{:in-flight? in-flight? :backoff backoff}
               {:file-store? file? :enabled? enabled? :over-cap? over? :due? due?}
               now])
            (gen/tuple gen/boolean gen-backoff gen/boolean gen/boolean gen/boolean gen/boolean
                       (gen/large-integer* {:min 0 :max 1000}))))

(def ^:private open {:file-store? true :enabled? true :over-cap? false :due? false})

(deftrifecta gc-gate-single-flight-and-backoff
  hive-carto.artisan.action-algebra.store/gc-gate
  {:golden-path "test/golden/action-algebra/store-gc-gate.edn"
   :apply? true
   :cases {:due              [{:in-flight? false :backoff nil} (assoc open :due? true) 0]
           :not-due          [{:in-flight? false :backoff nil} open 0]
           :in-flight-due    [{:in-flight? true :backoff nil} (assoc open :due? true) 0]
           :in-flight-capped [{:in-flight? true :backoff nil} (assoc open :over-cap? true) 0]
           :over-cap         [{:in-flight? false :backoff nil} (assoc open :over-cap? true) 0]
           :backing-off      [{:in-flight? false :backoff {:ms 10 :until 100}} (assoc open :over-cap? true) 50]
           :backoff-over     [{:in-flight? false :backoff {:ms 10 :until 100}} (assoc open :over-cap? true) 100]
           :backoff-but-due  [{:in-flight? false :backoff {:ms 10 :until 100}} (assoc open :over-cap? true :due? true) 50]
           :memory-store     [{:in-flight? false :backoff nil} (assoc open :file-store? false :due? true) 0]
           :disabled         [{:in-flight? false :backoff nil} (assoc open :enabled? false :due? true) 0]}
   :gen gen-gate-args
   ;; reference: the gate's rules read as a decision table
   :property-type :oracle
   :oracle (fn [{:keys [in-flight? backoff]} {:keys [file-store? enabled? over-cap? due?]} now]
             (let [held? (and backoff (< now (:until backoff)))]
               (cond (not file-store?)                    :not-a-file-store
                     (not enabled?)                       :disabled
                     in-flight?                           :in-flight
                     (and over-cap? (not held?))          nil
                     due?                                 nil
                     over-cap?                            :backoff
                     :else                                :not-due)))
   :num-tests 300
   :mutations [["ignores the in-flight GC (B2: a second GC beside it)"
                (fn [_ input now] (store/gc-gate {:in-flight? false :backoff nil} input now))]
               ["forces over the cap whatever the backoff (B3: no backoff)"
                (fn [state input now] (store/gc-gate (assoc state :backoff nil) input now))]
               ["always runs" (constantly nil)]]})

(deftrifecta gc-trigger-forces-only-without-backoff
  hive-carto.artisan.action-algebra.store/gc-trigger
  {:golden-path "test/golden/action-algebra/store-gc-trigger.edn"
   :apply? true
   :cases {:over        [{:backoff nil} {:over-cap? true} 0]
           :under       [{:backoff nil} {:over-cap? false} 0]
           :backing-off [{:backoff {:ms 10 :until 100}} {:over-cap? true} 50]
           :expired     [{:backoff {:ms 10 :until 100}} {:over-cap? true} 100]}
   :mutations [["always forced" (constantly :cap)]
               ["never forced" (constantly :interval)]]})

;; ---------------------------------------------------------------------------
;; next-backoff-ms / backoff-after: 2h, 4h, 8h ... capped at 24h, reset under
;; ---------------------------------------------------------------------------

(def ^:private gen-backoff-args
  (gen/fmap (fn [[prev over?]] [prev over? (* 2 hour) (* 24 hour)])
            (gen/tuple (gen/one-of [(gen/return nil) (gen/large-integer* {:min 1 :max (* 48 hour)})])
                       gen/boolean)))

(deftrifecta next-backoff-doubles-and-caps
  hive-carto.artisan.action-algebra.store/next-backoff-ms
  {:golden-path "test/golden/action-algebra/store-next-backoff.edn"
   :apply? true
   :cases {:first   [nil true (* 2 hour) (* 24 hour)]
           :second  [(* 2 hour) true (* 2 hour) (* 24 hour)]
           :third   [(* 4 hour) true (* 2 hour) (* 24 hour)]
           :capped  [(* 16 hour) true (* 2 hour) (* 24 hour)]
           :at-max  [(* 24 hour) true (* 2 hour) (* 24 hour)]
           :reset   [(* 8 hour) false (* 2 hour) (* 24 hour)]}
   :gen gen-backoff-args
   :property-type :oracle
   :oracle (fn [prev over? base mx]
             (cond (not over?) nil
                   (nil? prev)  base
                   :else        (min mx (* 2 prev))))
   :num-tests 300
   :mutations [["never resets" (fn [prev _ base mx] (min mx (if prev (* 2 prev) base)))]
               ["no ceiling" (fn [prev over? base _] (when over? (if prev (* 2 prev) base)))]
               ["no growth" (fn [_ over? base _] (when over? base))]]})

(deftrifecta backoff-after-grows-only-on-a-forced-miss
  hive-carto.artisan.action-algebra.store/backoff-after
  {:golden-path "test/golden/action-algebra/store-backoff-after.edn"
   :apply? true
   :cases {:forced-miss   [nil :cap true 1000 policy]
           :second-miss   [{:ms (* 2 hour) :until 5} :cap true 1000 policy]
           :interval-over [{:ms (* 2 hour) :until 5} :interval true 1000 policy]
           :under-resets  [{:ms (* 8 hour) :until 5} :interval false 1000 policy]
           :forced-fixed  [{:ms (* 8 hour) :until 5} :cap false 1000 policy]}
   :mutations [["interval checks grow it (one WARN per tick)"
                (fn [b _ over? now p] (store/backoff-after b :cap over? now p))]
               ["never resets" (fn [b trigger over? now p] (if over? (store/backoff-after b trigger over? now p) b))]]})

;; ---------------------------------------------------------------------------
;; blob-sweep-plan: unreferenced AND old
;; ---------------------------------------------------------------------------

(def ^:private now 10000000)
(def ^:private min-age hour)
(defn- entry [h age] {:path (str "/b/" h ".gz") :hash h :mtime-ms (- now age)})

(def ^:private gen-sweep-args
  (gen/fmap (fn [[refs files]] [(set refs) (vec files) now min-age])
            (gen/tuple (gen/vector (gen/elements ["a" "b" "c"]) 0 3)
                       (gen/vector (gen/fmap (fn [[h age]] (entry h age))
                                             (gen/tuple (gen/elements ["a" "b" "c" "d"])
                                                        (gen/large-integer* {:min 0 :max (* 3 hour)})))
                                   0 6))))

(deftrifecta blob-sweep-keeps-referenced-and-young
  hive-carto.artisan.action-algebra.store/blob-sweep-plan
  {:golden-path "test/golden/action-algebra/store-blob-sweep-plan.edn"
   :apply? true
   :cases {:mixed [#{"live"} [(entry "live" (* 2 hour)) (entry "dead" (* 2 hour))
                              (entry "fresh" (* 10 60 1000))] now min-age]
           :tmp   [#{} [{:path "/b/x.tmp" :hash nil :mtime-ms 0}] now min-age]
           :empty [#{"a"} [] now min-age]}
   :gen gen-sweep-args
   :property-type :oracle
   :oracle (fn [refs files n age]
             (vec (for [{:keys [path hash mtime-ms]} files
                        :when (and (not (contains? refs hash)) (<= mtime-ms (- n age)))]
                    path)))
   :num-tests 300
   :mutations [["ignores the age floor (deletes an in-flight write)"
                (fn [refs files n _] (store/blob-sweep-plan refs files n 0))]
               ["ignores references" (fn [_ files n age] (store/blob-sweep-plan #{} files n age))]]})

;; ---------------------------------------------------------------------------
;; hard-cap-decision, snapshot-ref-hashes, size-log-events
;; ---------------------------------------------------------------------------

(deftrifecta hard-cap-skips-only-the-unundoable
  hive-carto.artisan.action-algebra.store/hard-cap-decision
  {:golden-path "test/golden/action-algebra/store-hard-cap-decision.edn"
   :apply? true
   :cases {:healthy-bare [false false] :healthy-undo [false true]
           :degraded-bare [true false] :degraded-undo [true true]}
   :gen (gen/tuple gen/boolean gen/boolean)
   :property-type :oracle
   :oracle (fn [degraded? undoable?] (if (and degraded? (not undoable?)) :skip :persist))
   :mutations [["skips everything when degraded" (fn [d _] (if d :skip :persist))]
               ["never skips" (constantly :persist)]]})

(deftrifecta snapshot-ref-hashes-reads-only-blob-refs
  hive-carto.artisan.action-algebra.store/snapshot-ref-hashes
  {:golden-path "test/golden/action-algebra/store-snapshot-ref-hashes.edn"
   :cases {:refs    (pr-str {"/a.clj" {:blob/hash "h1"} "/b.clj" {:blob/hash "h2"}})
           :absent  (pr-str {"/a.clj" :hive-carto.carto-editing.patch-apply/absent})
           :legacy  (pr-str {"/a.clj" "(ns a)"})
           :garbage "{:unbalanced"
           :nil     nil}
   :xf (comp vec sort)
   :mutations [["no refs" (constantly #{})]]})

(deftrifecta size-log-events-once-per-crossing
  hive-carto.artisan.action-algebra.store/size-log-events
  {:golden-path "test/golden/action-algebra/store-size-log-events.edn"
   :apply? true
   :cases {:steady-over [{:over-cap? true :degraded? false} {:over-cap? true :degraded? false}]
           :crosses-cap [{:over-cap? false :degraded? false} {:over-cap? true :degraded? false}]
           :crosses-hard [{:over-cap? true :degraded? false} {:over-cap? true :degraded? true}]
           :recovers    [{:over-cap? true :degraded? true} {:over-cap? false :degraded? false}]
           :first-check [nil {:over-cap? true :degraded? true}]}
   :xf (partial mapv first)
   :gen (gen/fmap (fn [v] [v v]) (gen/hash-map :over-cap? gen/boolean :degraded? gen/boolean))
   ;; a check on the same side as the last one logs nothing
   :pred empty?
   :mutations [["logs every check" (fn [_ b] (store/size-log-events nil b))]]})
