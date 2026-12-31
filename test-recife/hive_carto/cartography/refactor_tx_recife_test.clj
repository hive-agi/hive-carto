;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.refactor-tx-recife-test
  "Bounded TLA+/TLC model of refactor-tx under two concurrent sessions.

   Shape taken from `carto-editing.patch-apply/apply-patch!*`: every touched
   file lock is taken before the snapshot (`guarded-transaction`); a lock
   timeout refuses with :carto/file-locked before any effect; candidate bytes
   are written, the isomorphism gate compares them with the snapshot, and the
   transaction either commits or restores the snapshot, all while the locks are
   held.

   Model: the KG is a map from edge to the session that FIRST COMMITTED it
   (`:base` for the edges predating both transactions), so an edge carries its
   own provenance instead of merely being present, and first writer wins -- an
   edge already in the snapshot is NOT an edge the transaction added, which is
   the distinction a plain set of edges cannot draw. A session takes the lock
   (or times out), snapshots, writes one candidate edge stamped with itself
   (nondeterministic), runs the iso-gate -- the edges it ADDED must each be in
   ITS OWN :allowed-new-edges -- then commits or rolls back, releasing the
   lock. Both sessions declare a different edge, so a per-session gate has
   something legitimate to admit and the model is not safe by accident.

   Safety `kg-isomorphic-or-declared`: whenever no transaction holds the lock,
   every edge is a base edge or one ITS OWN COMMITTING SESSION declared.
   Liveness `every-tx-terminates`: under weak fairness every session ends in
   commit, rollback or file-locked; none is left holding the lock.

   `union-iso` keeps that per-edge invariant but weakens the gate to the UNION
   of every session's declaration -- the shape the invariant is naturally
   mis-read as licensing. A session may then add the OTHER session's edge, and
   that edge carries a writer which never declared it. It MUST be refuted: that
   is what shows the per-edge invariant constrains the gate rather than being
   satisfied by whatever gate happens to be in place. `ungated` removes the
   gate entirely and must be refuted too."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-recife.core :as model-check]
            [recife.core :as r]
            [recife.helpers :as rh]))

(def ^:private base-edges
  "Edges present before either transaction; no session wrote them."
  {:a->b :base})

(def ^:private allowed-new-edges
  "Per-session declaration: s1 declares :a->c, s2 declares :c->a. Disjoint on
   purpose -- a per-session gate admits exactly each session's own edge, while
   a union gate additionally admits the other session's."
  {:s1 #{:a->c} :s2 #{:c->a}})

(def ^:private candidate-edges
  "What either transaction may write: possibly the other session's edge."
  #{:a->c :c->a})

(def ^:private initial-state
  {::lock :none
   ::kg   base-edges})

(defn- added-edges
  "The edges `db`'s transaction added: ::kg minus the snapshot it took."
  [{:keys [snapshot] :as db}]
  (remove (set (keys snapshot)) (keys (::kg db))))

(defn- self-declared?
  "The real gate: every edge this transaction added is one THIS session declared."
  [db]
  (every? (get allowed-new-edges (:self db) #{}) (added-edges db)))

(defn- union-declared?
  "The weakened gate: SOME session declared the edge -- not necessarily this one.
   This is what the invariant is checked against, so only a per-session gate
   makes the invariant a true statement."
  [db]
  (every? (fn [e] (some (fn [[_ allowed]] (allowed e)) allowed-new-edges))
          (added-edges db)))

(defmacro ^:private def-refactor-tx
  "A refactor-tx process with two sessions. Step fns are plain (non-closure)
   fn literals because recife embeds them in eval'd TLC operators. `^:fair` on
   the name makes every step weakly fair. `gate` is the iso-gate step fn, or
   nil to remove the gate."
  [pname prefix gate]
  (let [k        (fn [st] (keyword (str *ns*) (str prefix "-" st)))
        begin    (k "begin")
        apply-op (k "apply")
        iso      (k "iso")
        commit   (k "commit")
        rollback (k "rollback")]
    `(r/defproc ~(vary-meta pname assoc :fair true)
       {:procs #{:s1 :s2}
        :local {:pc ~begin :snapshot {} :candidate :none :outcome :none}}
       {[~begin {:attempt #{:acquire :timeout}}]
        (fn [db#]
          (case (:attempt db#)
            :acquire (if (= :none (::lock db#))
                       (-> db# (assoc ::lock (:self db#) :snapshot (::kg db#)) (r/goto ~apply-op))
                       db#)
            :timeout (if (contains? #{:none (:self db#)} (::lock db#))
                       db#
                       (-> db# (assoc :outcome :file-locked) r/done))))

        [~apply-op {:edge candidate-edges}]
        (fn [db#]
          (-> db# (update ::kg (fn [kg#] (if (contains? kg# (:edge db#))
                                           kg#
                                           (assoc kg# (:edge db#) (:self db#)))))
              (assoc :candidate (:edge db#)) (r/goto ~iso)))

        ~iso
        (fn [db#]
          (r/goto db# (if (~gate db#) ~commit ~rollback)))

        ~commit
        (fn [db#]
          (-> db# (assoc ::lock :none :outcome :commit) r/done))

        ~rollback
        (fn [db#]
          (-> db# (assoc ::kg (:snapshot db#) ::lock :none :outcome :rollback) r/done))})))

(def-refactor-tx refactor-tx          "gated" self-declared?)
(def-refactor-tx refactor-tx-union    "union" union-declared?)
(def-refactor-tx refactor-tx-ungated  "ungated" (constantly true))

(defn- misattributed
  "Edges of `db` written by a session that did not declare them -- precisely
   what a union gate let through."
  [db]
  (->> (::kg db)
       (keep (fn [[e writer]]
               (when (and (not= :base writer)
                          (not (contains? (get allowed-new-edges writer #{}) e)))
                 [e writer])))
       set))

(defn- declared-only?
  "True iff every KG edge is a base edge, or one ITS OWN committing session
   declared. Provenance, not the union: an edge s2 wrote must be s2's."
  [db]
  (every? (fn [[e writer]]
            (or (= :base writer)
                (contains? (get allowed-new-edges writer #{}) e)))
          (::kg db)))

(rh/definvariant kg-isomorphic-or-declared
  [db]
  (if (= :none (::lock db))
    (declared-only? db)
    true))

(rh/defproperty every-tx-terminates
  [db]
  (rh/eventually
   (and (= :none (::lock db))
        (every? (fn [[_ local]] (#{:commit :rollback :file-locked} (:outcome local)))
                (::r/procs db)))))

(defn refactor-tx-spec
  "ModelSpec for the gated refactor-tx: safety + liveness. Expected :ok."
  []
  {:name       ::refactor-tx
   :init-state initial-state
   :components [refactor-tx kg-isomorphic-or-declared every-tx-terminates]
   :safety     ["kg-isomorphic-or-declared"]
   :liveness   ["every-tx-terminates"]})

(defn- union-spec
  "Same invariant, gate weakened to the union of every session's declaration."
  []
  {:name       ::refactor-tx-union
   :init-state initial-state
   :components [refactor-tx-union kg-isomorphic-or-declared]
   :safety     ["kg-isomorphic-or-declared"]
   :liveness   []})

(defn- ungated-spec []
  {:name       ::refactor-tx-ungated
   :init-state initial-state
   :components [refactor-tx-ungated kg-isomorphic-or-declared]
   :safety     ["kg-isomorphic-or-declared"]
   :liveness   []})

(deftest refactor-tx-keeps-the-kg-isomorphic-and-always-terminates
  (let [result (model-check/check! (refactor-tx-spec))]
    (is (= :ok (:status result)) (pr-str result))))

(deftest a-union-gate-lets-a-session-stamp-an-edge-it-never-declared
  (testing "the invariant is per-edge; a gate that only consults the union is refuted"
    (let [result (model-check/check! (union-spec))]
      (is (= :fail (:status result)) (pr-str result))
      (is (= :safety (get-in result [:details :counterexample :violation-type]))
          (pr-str result))
      (let [final (last (get-in result [:details :counterexample :states]))
            bad   (misattributed final)]
        (is (seq bad) (pr-str final))
        (is (every? (fn [[e w]] (not (contains? (get allowed-new-edges w #{}) e))) bad)
            (pr-str bad))))))

(deftest refactor-tx-without-the-iso-gate-is-refuted
  (testing "removing the iso-gate lets an undeclared edge survive a commit"
    (let [result (model-check/check! (ungated-spec))]
      (is (= :fail (:status result)) (pr-str result))
      (is (= :safety (get-in result [:details :counterexample :violation-type]))
          (pr-str result)))))
