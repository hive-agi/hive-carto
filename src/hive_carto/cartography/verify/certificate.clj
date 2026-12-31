(ns ^:typed.clojure hive-carto.cartography.verify.certificate
  "Certificate algebra: the proof-witness a carto patch carries.

   `compose` is a monoid over Certificate with `identity-certificate` as unit,
   and is the functor target of the patch monoid (`concat-patch`)."
  (:require
   [clojure.set :as set]
   [hive-carto.cartography.verify.schema :as vschema]
   [malli.core :as m]
   [hive-carto.cartography.verify.vocabulary :as vocab]
   [hive-contracts.lattice :as lat]))

(def tier-rank
  "Tier -> rank, snapshotted from verify.vocabulary at load. Total over exactly
   the certificate tiers (:none + the strengthening ladder); orthogonal facets
   stay out, so the map is all-integer and matches the Tier enum."
  (vocab/schema-tier-rank))

(def top-tier
  "Unit of `meet-tier`: the strongest tier (highest rank in the vocabulary)."
  (vocab/top-tier))

(def verdict-severity
  "Verdict -> severity. `combine-verdict` keeps the most severe; :proven is the
   unit, :refuted absorbs."
  {:proven 0 :unknown 1 :needs-review 2 :refuted 3})

(def tier-lattice
  "The tier chain as a meet-semilattice. `top-tier` is the identity; the chain
   has no absorbing element of its own — `path-witness` supplies one."
  (lat/ranked-chain tier-rank top-tier))

(defn meet-tier
  "Weakest of `a` and `b` — the greatest-lower-bound on the tier chain."
  [a b]
  (lat/meet tier-lattice a b))

(defn combine-verdict
  "Most severe of `a` and `b`. :refuted dominates; :proven is the unit.

   Total over ALL inputs, including verdicts outside the closed vocabulary
   (nil, a missing :verdict key, an unrecognised keyword). Such an input is
   absence of evidence, not proof, so it normalises to :unknown — which also
   keeps the returned value closed over the Verdict enum.

   The rank lookup carries an explicit default rather than leaning on the
   guard: `contains?` narrows nothing, so `(long (verdict-severity v))` reads
   as a latent NPE to a human and to a type checker alike."
  [a b]
  (let [rank (fn [v] (long (get verdict-severity v 1)))
        a'   (if (contains? verdict-severity a) a :unknown)
        b'   (if (contains? verdict-severity b) b :unknown)]
    (if (>= (rank a') (rank b')) a' b')))

(def identity-certificate
  "Unit of `compose`: the witness of the empty patch."
  {:tier :proof :verdict :proven :obligations #{} :anchors #{} :evidence {}})

(def unknown-certificate
  "Explicit bottom witness: no verification evidence exists. Unlike
   `identity-certificate`, this can never prove a non-empty transition."
  {:tier :none :verdict :unknown :obligations #{} :anchors #{} :evidence {}})

(defn compose
  "Compose two certificates: weakest tier, most severe verdict, unioned
   obligations and anchors, merged evidence. Associative, with
   `identity-certificate` as unit."
  [a b]
  {:tier        (meet-tier (:tier a) (:tier b))
   :verdict     (combine-verdict (:verdict a) (:verdict b))
   :obligations (set/union (:obligations a) (:obligations b))
   :anchors     (set/union (:anchors a) (:anchors b))
   :evidence    (merge (:evidence a) (:evidence b))})

(defn certify-all
  "Fold `certs` under `compose`. Empty => `identity-certificate`."
  [certs]
  (reduce compose identity-certificate certs))

(defn discharged?
  "True iff `cert` carries a :proven verdict at or above `required-tier`.

   Total over ALL inputs. The two unknown-tier defaults are deliberately
   ASYMMETRIC, because this is a gate:
     - a tier on the CERT that is not in the vocabulary ranks as the weakest
       (0), so a malformed certificate discharges nothing;
     - a REQUIRED tier that is not in the vocabulary is unsatisfiable, so an
       unrecognised requirement can never be waved through.
   Both directions fail closed. Previously each lookup fed `long` directly and
   threw NullPointerException on a missing or unrecognised tier."
  [cert required-tier]
  (let [have (long (get tier-rank (:tier cert) 0))
        need (long (get tier-rank required-tier Long/MAX_VALUE))]
    (and (= :proven (:verdict cert))
         (>= have need))))

(m/=> meet-tier [:=> [:cat vschema/Tier vschema/Tier] vschema/Tier])
(m/=> combine-verdict [:=> [:cat vschema/Verdict vschema/Verdict] vschema/Verdict])
(m/=> compose [:=> [:cat vschema/Certificate vschema/Certificate] vschema/Certificate])
(m/=> certify-all [:=> [:cat [:sequential vschema/Certificate]] vschema/Certificate])
(m/=> discharged? [:=> [:cat vschema/Certificate vschema/Tier] :boolean])
