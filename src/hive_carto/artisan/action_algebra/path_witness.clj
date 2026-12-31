(ns hive-carto.artisan.action-algebra.path-witness
  "Ordered proof witness for one first-parent ActionLog path.

   The path retains every edge certificate in root→head order, then derives an
   aggregate through the existing certificate algebra. Retention matters:
   aggregate evidence maps merge by key, while the ordered witnesses preserve
   every step's exact provenance.

   Missing certificates are explicit `:unknown` bottom witnesses. The proven
   identity is reserved for the genuinely empty path."
  (:require [hive-carto.artisan.action-algebra.log :as alog]
            [hive-carto.cartography.verify.certificate :as cert]
            [hive-carto.cartography.verify.schema :as vschema]
            [hive-contracts.candidate.world :as world]
            [malli.core :as m]))

(def CommitWitnessCarrier
  "Minimal open ActionCommit projection accepted by witness construction.
   Certificate is optional for pre-norm-008 in-memory/decoded values."
  [:map
   [:commit/id :string]
   [:commit/parent-id [:maybe :string]]
   [:commit/patch {:optional true} :any]
   [:commit/source-world {:optional true} :any]
   [:commit/target-world {:optional true} :any]
   [:commit/patch-digest {:optional true} [:maybe :string]]
   [:commit/certificate {:optional true} [:maybe vschema/Certificate]]])

(def BindingStatus
  [:enum :bound :legacy-unbound :invalid-world :digest-mismatch
   :lineage-mismatch])

(def EdgeWitness
  "One transition witness, content-addressed and bound to exact worlds."
  [:map {:closed true}
   [:commit/id :string]
   [:commit/parent-id [:maybe :string]]
   [:commit/source-world [:maybe world/WorldRef]]
   [:commit/target-world [:maybe world/WorldRef]]
   [:commit/patch-digest [:maybe world/Sha256]]
   [:commit/certificate vschema/Certificate]
   [:commit/certificate-ref world/Sha256]
   [:commit/binding-status BindingStatus]])

(def PathStatus
  [:enum :empty :complete :unknown-head :broken-path :unbound-transition
   :invalid-transition :lineage-mismatch])

(def OrderedPathWitness
  "A first-parent path in execution order plus its certificate fold.
   `:gen/max` bounds only GENERATION: a path of any length validates."
  [:map {:closed true}
   [:path/head-id [:maybe :string]]
   [:path/status PathStatus]
   [:path/source-world-hash [:maybe world/Sha256]]
   [:path/target-world-hash [:maybe world/Sha256]]
   [:path/edge-witnesses [:vector {:gen/max 8} EdgeWitness]]
   [:path/aggregate-certificate vschema/Certificate]
   [:path/witness-hash world/Sha256]])

(def schemas
  {:action-log/commit-witness-carrier CommitWitnessCarrier
   :action-log/binding-status BindingStatus
   :action-log/edge-witness EdgeWitness
   :action-log/path-status PathStatus
   :action-log/ordered-path-witness OrderedPathWitness})

(defn valid?
  "True when `value` conforms to the witness schema registered under `key`.
   Ordered path witnesses must also carry their exact canonical content hash."
  [key value]
  (when-let [schema (get schemas key)]
    (and (m/validate schema value)
         (or (not= key :action-log/ordered-path-witness)
             (= (:path/witness-hash value)
                (world/sha256 (dissoc value :path/witness-hash)))))))

(defn- world-lineage
  [world-ref]
  (get-in world-ref [:world/source :snapshot/lineage]))

(defn- transition-binding-status
  [{:commit/keys [patch source-world target-world patch-digest]}]
  (cond
    (or (nil? patch)
        (nil? source-world)
        (nil? target-world)
        (nil? patch-digest))
    :legacy-unbound

    (or (not (world/world-ref? source-world))
        (not (world/world-ref? target-world)))
    :invalid-world

    (not (m/validate world/Sha256 patch-digest))
    :digest-mismatch

    (not= (world-lineage source-world)
          (world-lineage target-world))
    :lineage-mismatch

    (not= patch-digest (world/sha256 patch))
    :digest-mismatch

    :else
    :bound))

(defn edge-witness
  "Project one ActionCommit to its proof-bearing, content-addressed edge.

   Legacy/missing proof becomes explicit unknown, never the proven identity.
   Invalid worlds and digests are represented by a binding status while the
   malformed carrier value itself is excluded from the closed witness."
  [commit]
  (let [certificate (or (:commit/certificate commit)
                        cert/unknown-certificate)
        source-world (:commit/source-world commit)
        target-world (:commit/target-world commit)
        patch-digest (:commit/patch-digest commit)]
    {:commit/id
     (:commit/id commit)

     :commit/parent-id
     (:commit/parent-id commit)

     :commit/source-world
     (when (world/world-ref? source-world) source-world)

     :commit/target-world
     (when (world/world-ref? target-world) target-world)

     :commit/patch-digest
     (when (m/validate world/Sha256 patch-digest) patch-digest)

     :commit/certificate
     certificate

     :commit/certificate-ref
     (world/sha256 certificate)

     :commit/binding-status
     (transition-binding-status commit)}))

(defn- worlds-linked?
  "True when every root→head edge ends at the exact world where its successor
   starts. A single-edge path is linked vacuously."
  [edges]
  (every?
   (fn [[left right]]
     (= (get-in left [:commit/target-world :world/hash])
        (get-in right [:commit/source-world :world/hash])))
   (partition 2 1 edges)))

(defn- bound-path-status
  [structural-status edges]
  (if (not= :complete structural-status)
    structural-status
    (let [statuses (into #{} (map :commit/binding-status) edges)]
      (cond
        (contains? statuses :legacy-unbound)
        :unbound-transition

        (or (contains? statuses :invalid-world)
            (contains? statuses :digest-mismatch))
        :invalid-transition

        (or (contains? statuses :lineage-mismatch)
            (not (worlds-linked? edges)))
        :lineage-mismatch

        :else
        :complete))))

(defn ordered-path-witness
  "Build a root→head witness over first-parent history.

   Structural status:
   - :empty        — nil head; valid empty path, aggregate is the monoid unit.
   - :unknown-head — non-nil head absent from the supplied commits.
   - :broken-path  — oldest reachable commit names a missing parent.

   A structurally complete path is then checked for exact patch/world bindings:
   legacy carriers become :unbound-transition, invalid worlds/digests become
   :invalid-transition, and discontinuous worlds become :lineage-mismatch.
   Only an exact, continuous chain is :complete.

   Every non-complete, non-empty path composes the explicit bottom certificate
   into the fold, so no incomplete path can be mistaken for proven."
  [commits head-id]
  (let [head-known? (or (nil? head-id)
                        (boolean (some #(= head-id (:commit/id %)) commits)))
        edges       (if head-known?
                      (->> (alog/path-to-root commits head-id)
                           reverse
                           (mapv edge-witness))
                      [])
        structural-status
        (cond
          (nil? head-id) :empty
          (not head-known?) :unknown-head
          (some? (:commit/parent-id (first edges))) :broken-path
          :else :complete)
        status      (bound-path-status structural-status edges)
        aggregate   (cert/certify-all (map :commit/certificate edges))
        aggregate   (if (contains? #{:complete :empty} status)
                      aggregate
                      (cert/compose cert/unknown-certificate aggregate))
        witness     {:path/head-id head-id
                     :path/status status
                     :path/source-world-hash
                     (get-in (first edges)
                             [:commit/source-world :world/hash])
                     :path/target-world-hash
                     (get-in (peek edges)
                             [:commit/target-world :world/hash])
                     :path/edge-witnesses edges
                     :path/aggregate-certificate aggregate}]
    (assoc witness :path/witness-hash (world/sha256 witness))))

(m/=> valid? [:=> [:cat [:or (into [:enum] (sort (keys schemas))) :keyword] :any]
              [:maybe :boolean]])

(m/=> edge-witness
      [:=> [:cat CommitWitnessCarrier] EdgeWitness])
(m/=> ordered-path-witness
      [:=> [:cat [:sequential CommitWitnessCarrier] [:maybe :string]]
       OrderedPathWitness])
