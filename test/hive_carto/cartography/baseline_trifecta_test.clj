;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.baseline-trifecta-test
  "Trifecta contract for the scope-state classifier (hive-carto.cartography.baseline/classify).

   `classify` is the single routing oracle three callers share — `carto auto`,
   the scan delta-gate and `handle-sync` — so a defect here cannot be localised:
   it silently changes what every one of them decides to do.

   The law being pinned is CARTO-SYNC-COLD-BASELINE: an empty baseline must
   classify :cold, never :warm-fresh. Reporting a zero baseline as fresh is the
   silent-zero shape that let sync answer \"everything up to date\" for a scope
   it had never indexed, from which it could never self-heal.

   Facets:
   - golden: pinned strategy/baseline/stale/deleted for one input per class
   - property: baseline = 0 <=> strategy = :cold, over generated scope states
   - mutation: the shipped defect (zero baseline read as fresh) and the
     pre-fix projection (tracked count blind to :stored-hashes) MUST be caught"
  (:require [clojure.test :refer [is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.baseline :as baseline]
            [hive-carto.cartography.scan.capability :as capability]))

;; ---------------------------------------------------------------------------
;; One input per state class. `:stored-hashes` without `:total-tracked` is the
;; shape `handle-sync` now forwards straight from query-stale.
;; ---------------------------------------------------------------------------

(def ^:private cases
  {:cold-explicit     {:total-tracked 0 :stale-files [] :scope "s"}
   :cold-derived      {:stored-hashes {} :stale-files [] :scope "s"}
   :cold-no-keys      {:stale-files [] :scope "s"}
   :warm-fresh        {:total-tracked 2 :stale-files [] :scope "s"}
   :warm-fresh-derived {:stored-hashes {"a" "h1" "b" "h2"} :stale-files [] :scope "s"}
   :warm-stale        {:stored-hashes {"a" "h1"}
                       :stale-files [{:file "a" :change :modified}] :scope "s"}
   :warm-stale-deleted {:total-tracked 3
                        :stale-files [{:file "a" :change :deleted}
                                      {:file "b" :change :modified}]
                        :scope "s"}
   :explicit-outranks {:total-tracked 5 :stored-hashes {"a" "h1"}
                       :stale-files [] :scope "s"}
   :changed-count-wins {:total-tracked 2 :changed-count 7 :stale-files [] :scope "s"}})

(defn- raw-classify
  "Plain projection. Mutants reference this, never the subject var, so a mutant
   built on the real result cannot recurse into its own alter-var-root'd self."
  [state]
  (baseline/classify state))

(defn run-classify-contract
  "Deterministic classify over one scope-state map. Output is already a map
   with required keys, so the mutation facet has teeth."
  [state]
  (raw-classify state))

(defn- classify-shape-ok?
  "The routing SHAPE law: a full scan happens exactly when there is no
   baseline, or when the descriptor says a stale capability stamp forced it.

   This predicate sees only the OUTPUT, so it cannot witness that the
   escalation fired for the right INPUT — an implementation that dropped both
   the flag and the escalation together would satisfy it. That half is proved
   against explicit states in `assert-classify-cases`, where both sides are
   fixed, and the `stamp-behind-still-syncs` mutant exists to keep it honest."
  [{:keys [strategy baseline stale deleted escalated missing-edge-classes]}]
  (and (contains? #{:cold :warm-fresh :warm-stale} strategy)
       (nat-int? baseline)
       (nat-int? stale)
       (nat-int? deleted)
       (<= deleted stale)
       (= (or (zero? baseline) (some? escalated)) (= :cold strategy))
       ;; An escalation always NAMES what it is missing, and never fires on an
       ;; empty baseline — that is already :cold for the other reason.
       (if escalated
         (and (pos? baseline) (seq missing-edge-classes))
         (nil? missing-edge-classes))))

(def ^:private gen-state
  "Scope states across the whole tracked x modified x deleted x STAMP grid.

   `:changed-count` is deliberately never generated: it overrides the
   stale-file count, which would decouple :deleted from :stale and make the
   `deleted <= stale` half of the predicate meaningless.

   The stamp axis IS generated, because the escalation arm of the routing law
   is otherwise never reached, and a law with an arm no case exercises is not
   a law. The four values are the ones that occur: absent (UNKNOWN — a scope
   whose scan-state carries no result), an EMPTY stamp (a scanner from before
   stamping existed), a PARTIAL one, and the current set."
  (gen/fmap
   (fn [[tracked mods dels explicit? stamp]]
     (let [hashes (into {} (map (fn [i] [(str "f" i) (str "h" i)])) (range tracked))
           stale  (into (mapv (fn [i] {:file (str "m" i) :change :modified}) (range mods))
                        (mapv (fn [i] {:file (str "d" i) :change :deleted}) (range dels)))]
       (cond-> {:stored-hashes hashes :stale-files stale :scope "gen-scope"}
         explicit?     (assoc :total-tracked tracked)
         (some? stamp) (assoc :edge-classes stamp))))
   (gen/tuple (gen/choose 0 6) (gen/choose 0 3) (gen/choose 0 3) gen/boolean
              (gen/elements [nil #{} #{:call-edges} capability/current]))))

(defn- assert-classify-cases
  []
  ;; THE regression: a baseline is cold whether the count is explicit, derived
  ;; from :stored-hashes, or absent entirely. All three must agree.
  (is (= :cold (:strategy (run-classify-contract (:cold-explicit cases)))))
  (is (= :cold (:strategy (run-classify-contract (:cold-derived cases)))))
  (is (= :cold (:strategy (run-classify-contract (:cold-no-keys cases))))
      "no baseline key at all is still cold, never fresh")
  ;; A tracked baseline with no stale files is fresh — derived count included.
  (is (= {:strategy :warm-fresh :baseline 2 :stale 0 :deleted 0 :scope "s"}
         (run-classify-contract (:warm-fresh cases))))
  (is (= {:strategy :warm-fresh :baseline 2 :stale 0 :deleted 0 :scope "s"}
         (run-classify-contract (:warm-fresh-derived cases)))
      ":stored-hashes is counted when :total-tracked is absent")
  ;; Stale files route to incremental sync, and deletions are counted apart.
  (is (= {:strategy :warm-stale :baseline 1 :stale 1 :deleted 0 :scope "s"}
         (run-classify-contract (:warm-stale cases))))
  (is (= {:strategy :warm-stale :baseline 3 :stale 2 :deleted 1 :scope "s"}
         (run-classify-contract (:warm-stale-deleted cases))))
  ;; An explicit count outranks the derived one — the caller knows better.
  (is (= 5 (:baseline (run-classify-contract (:explicit-outranks cases)))))
  (is (= 7 (:stale (run-classify-contract (:changed-count-wins cases)))))
  ;; INVARIANT over every case: cold and empty-baseline are the same predicate.
  ;; None of `cases` carries a stamp, so none of them escalates.
  (is (every? #(= (zero? (:baseline %)) (= :cold (:strategy %)))
              (map run-classify-contract (vals cases)))
      "zero baseline <=> :cold, with no exception")
  ;; --- the capability stamp, asserted against FIXED inputs -----------------
  ;; The property predicate cannot witness these: it sees only the output, so
  ;; an implementation that dropped the flag and the escalation together would
  ;; satisfy it. Here both sides are pinned.
  (let [warm     {:total-tracked 4 :stale-files [] :scope "s"}
        behind   (run-classify-contract (assoc warm :edge-classes #{}))
        partial* (run-classify-contract
                  (assoc warm :edge-classes #{:call-edges}
                         :stale-files [{:file "m" :change :modified}]))
        current* (run-classify-contract (assoc warm :edge-classes capability/current))
        unknown  (run-classify-contract warm)
        empty-bl (run-classify-contract {:total-tracked 0 :stale-files []
                                         :edge-classes #{} :scope "s"})]
    (is (= :cold (:strategy behind))
        "an index written before stamping is re-scanned, not reported fresh")
    (is (= :edge-classes-behind (:escalated behind)))
    (is (= (vec (sort capability/current)) (:missing-edge-classes behind))
        "the escalation names every class the stored stamp lacks")
    (is (= :cold (:strategy partial*))
        "a behind stamp outranks :warm-stale — a sync cannot mint the class")
    (is (= :warm-fresh (:strategy current*))
        "SELF-CLEARING: once a current scan has stamped, the escalation stops")
    (is (nil? (:escalated current*)))
    (is (nil? (:missing-edge-classes current*)))
    (is (= :warm-fresh (:strategy unknown))
        "an UNREAD stamp is unknown and never buys a full scan")
    (is (= :cold (:strategy empty-bl)))
    (is (nil? (:escalated empty-bl))
        "a cold scope is cold for want of a baseline, and claims no escalation")))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta classify-contract
  hive-carto.cartography.baseline-trifecta-test/run-classify-contract
  {:golden-path "test/golden/cartography/baseline/classify.edn"
   :cases       cases
   :gen         gen-state
   :pred        classify-shape-ok?
   :property-type :pred
   :num-tests   300
   :mutations
   ;; Every mutant is an implementation that shipped or was proposed, not an
   ;; invented one — a mutant nobody would write proves nothing.
   [["cold-reported-fresh"
     ;; THE shipped defect: an unindexed scope answers "up to date".
     (fn [st] (let [out (raw-classify st)]
                (cond-> out (= :cold (:strategy out)) (assoc :strategy :warm-fresh))))]
    ["tracked-blind-to-stored-hashes"
     ;; Pre-fix projection: (or total-tracked 0), so a state carrying only
     ;; :stored-hashes counted as zero and a warm scope classified cold.
     (fn [st] (raw-classify (dissoc st :stored-hashes)))]
    ["deleted-folded-into-stale"
     ;; Loses the deletion signal callers use to decide on edge retraction.
     (fn [st] (assoc (raw-classify st) :deleted 0))]
    ["stale-always-zero"
     ;; The other half of the silent zero: a warm-stale scope looks fresh.
     (fn [st] (let [out (raw-classify st)]
                (cond-> (assoc out :stale 0)
                  (= :warm-stale (:strategy out)) (assoc :strategy :warm-fresh))))]
    ["stamp-behind-still-syncs"
     ;; The shipped defect this card fixes: an index whose stamp predates an
     ;; edge class routes to sync, which has no changed file to hang the class
     ;; on, so the gap never closes. Note it drops the FLAG as well as the
     ;; escalation — that is what makes it invisible to the output-only shape
     ;; predicate, and why the fixed-input assertions have to exist.
     (fn [st] (let [out (raw-classify st)]
                (cond-> (dissoc out :escalated :missing-edge-classes)
                  (= :edge-classes-behind (:escalated out))
                  (assoc :strategy (if (pos? (:stale out)) :warm-stale :warm-fresh)))))]]
   :assert assert-classify-cases})

(comment
  (clojure.test/run-tests 'hive-carto.cartography.baseline-trifecta-test))
