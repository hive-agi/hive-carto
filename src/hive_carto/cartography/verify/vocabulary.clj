(ns ^:typed.clojure hive-carto.cartography.verify.vocabulary
  "Single source of truth for the CARTO-VERIFY tier vocabulary — the ordered,
   ranked set of verifier keys a certificate can discharge.

   OCP seam: a rung (or an IAddon) contributes a tier via `register-tier!`; the
   verifier-key predicate, the Tier enum, the tier->rank map, and the contiguous
   ladder order all DERIVE from this registry, so adding a rung edits no core
   :enum, rank map, or order vector.

   Two independent axes a tier declares:
     :ladder?   part of the linear strengthening ladder (structural < ... < proof)
                whose highest CONTIGUOUS :ok prefix is a certificate's tier. An
                ORTHOGONAL facet (e.g. :model-check, which applies only to temporal
                specs and :skips elsewhere) sets :ladder? false so a :skip never
                caps the linear ladder.
     :verifier? a real ladder rung whose :key appears in a VerifyReport (:none is a
                Tier but not a verifier key).

   Leaf ns: depends on nothing else in the verify cluster, so schema / certificate
   / producer / rungs may all depend on it without a load cycle."
  (:require [malli.core]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ^:private core-tiers
  "The canonical strengthening ladder + the :none bottom, seeded HERE (not in
   rungs) so the derived Tier enum is complete when `schema` loads — schema is a
   dependency of rungs, so rungs cannot be the seed without a load-order cycle."
  {:none       {:key :none       :rank 0 :ladder? false :verifier? false :label "nothing discharged"}
   :structural {:key :structural :rank 1 :ladder? true  :verifier? true  :label "clj-kondo lint baseline"}
   :malli      {:key :malli      :rank 2 :ladder? true  :verifier? true  :label "malli m/=> contracts"}
   :typed      {:key :typed      :rank 3 :ladder? true  :verifier? true  :label "Typed Clojure check-ns"}
   :generative {:key :generative :rank 4 :ladder? true  :verifier? true  :label "malli generative check"}
   :proof      {:key :proof      :rank 5 :ladder? true  :verifier? true  :label "ansatz kernel proof"}})

(defonce ^:private tiers* (atom core-tiers))

(defn register-tier!
  "Contribute a tier to the vocabulary. `spec` = {:key kw :rank number :label str
   [:ladder? bool] [:verifier? bool]}. :ladder? and :verifier? default true (a
   normal ladder rung); an ORTHOGONAL facet passes :ladder? false so it never caps
   the contiguous ladder. Re-registering a key replaces it. Returns the key."
  [{:keys [key rank label ladder? verifier?]
    :or {ladder? true verifier? true}}]
  (swap! tiers* assoc key {:key key :rank rank :label label
                           :ladder? ladder? :verifier? verifier?})
  key)

(defn deregister-tier!
  "Remove tier `k` from the vocabulary. Returns k."
  [k] (swap! tiers* dissoc k) k)

(defn tiers "The live tier registry {key -> spec}." [] @tiers*)

(defn- by-rank [specs] (mapv :key (sort-by :rank specs)))

(defn tier-rank
  "Rank (number) of tier `k`, or nil if unregistered."
  [k] (get-in @tiers* [k :rank]))

(defn tier-label
  "Human label of tier `k`, or nil."
  [k] (get-in @tiers* [k :label]))

(defn tier-keys "All tier keys, ascending by rank." []
  (by-rank (vals @tiers*)))

(defn verifier-keys
  "Verifier tier keys (a VerifyReport may carry these), ascending by rank.
   Excludes non-verifier sentinels like :none."
  [] (by-rank (filter :verifier? (vals @tiers*))))

(defn schema-tier-keys
  "Keys valid as a certificate :tier — :none plus the linear ladder tiers,
   ascending by rank. Orthogonal facets (:ladder? false, not :none) are excluded:
   they ride in evidence, never as a certificate's tier."
  [] (by-rank (filter #(or (:ladder? %) (= :none (:key %))) (vals @tiers*))))

(defn ladder-order
  "The contiguous strengthening ladder bottom-up (:ladder? true, by rank). A
   certificate's tier is the highest CONTIGUOUS :ok prefix of this chain."
  [] (by-rank (filter :ladder? (vals @tiers*))))

(defn schema-tier-rank
  "{tier-key -> rank} over the certificate tier keys (:none + ladder). What
   `certificate/tier-rank` snapshots — orthogonal ranks stay out so the map is
   total over exactly the tiers a certificate can carry (and stays all-integer)."
  [] (into {} (map (juxt identity tier-rank)) (schema-tier-keys)))

(defn top-tier "Strongest tier key by rank." []
  (:key (apply max-key :rank (vals @tiers*))))

(defn verifier-key?
  "True iff `k` is a registered verifier key. Late-bound: a rung registered after
   load (an IAddon) is valid instantly."
  [k] (boolean (some-> (get @tiers* k) :verifier?)))

(defn tier?
  "True iff `k` is a registered certificate tier (:none + ladder)."
  [k] (contains? (set (schema-tier-keys)) k))

(def Tier
  "Certificate tier schema — :none + the strengthening ladder, snapshotted from
   the registry at load. A generatable :enum (certificates never carry orthogonal
   tiers, so the snapshot is total over exactly the tiers a certificate uses)."
  (into [:enum] (schema-tier-keys)))

(def VerifierKey
  "A verifier's key — a registry-backed PREDICATE so an IAddon-registered rung
   (e.g. :model-check) validates without editing any core :enum. Generation draws
   from the load-time verifier keys."
  [:fn {:error/message "not a registered verifier key"
        :gen/schema (into [:enum] (verifier-keys))}
   #'verifier-key?])
