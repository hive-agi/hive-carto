(ns ^:typed.clojure hive-carto.cartography.verify.proofs
  "The ansatz proof-artifact index: law-id -> artifact-ref.

   This registry is the ONLY thing that mints a :proof-tier certificate. A law
   is at :proof iff a stored, replayable ansatz artifact discharges it — a Lean
   theorem does not qualify (it corroborates, see laws/lean-corroborated?).

   Empty until the ansatz port lands. An empty index is the honest state: it
   means nothing in the codebase currently carries a machine-checked
   behaviour-preservation witness."
  (:require [malli.core :as m]
            [clojure.string]))

(defonce ^:private artifacts* (atom {}))

(def ArtifactRef
  "Where a stored ansatz proof artifact lives, and what it discharges."
  [:map {:closed true}
   [:law-id :qualified-keyword]
   [:theorem :symbol]
   [:artifact :string]                ; content-addressed Fressian blob ref
   [:prover [:enum :ansatz]]])

(defn register!
  "Record that `artifact` (an ansatz proof) discharges `law-id`. Idempotent."
  [{:keys [law-id] :as artifact-ref}]
  (swap! artifacts* assoc law-id artifact-ref)
  law-id)

(defn forget!
  "Drop the artifact for `law-id`. Does NOT delete the stored blob — this only
   retracts the claim from the index."
  [law-id]
  (swap! artifacts* dissoc law-id)
  law-id)

(defn index
  "law-id -> artifact-ref. Pass to `laws/law->tier` / `producer/certify-evidence`
   as `:proofs`."
  []
  @artifacts*)

(defn proven?
  "True iff an ansatz artifact discharges `law-id`."
  [law-id]
  (contains? @artifacts* law-id))

(defn foreign-law-id
  "The law id a FOREIGN declaration's behavioural obligation is filed under:
   `:foreign/<lang>.<qn with / as .>`. Pure and total over strings."
  [lang qn]
  (keyword "foreign" (str lang "." (clojure.string/replace qn "/" "."))))

(m/=> register! [:=> [:cat ArtifactRef] :qualified-keyword])
(m/=> index [:=> [:cat] [:map-of :qualified-keyword ArtifactRef]])
(m/=> proven? [:=> [:cat :qualified-keyword] :boolean])

(m/=> foreign-law-id [:=> [:cat :string :string] :qualified-keyword])
