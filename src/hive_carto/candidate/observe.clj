;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.observe
  "Observation of the real territory, and the single materialization that
   earns both halves of a transition's truth.

   `observe-patch!` materializes a patch on the disposable overlay ONCE and
   returns, from that one materialization, the structural isomorphism verdict
   AND the sealed WorldRef the patch actually produces. Target worlds are
   therefore observed rather than invented.

   Every observation re-conforms the Carto index to the RESTORED disk: the iso
   check rescans while the preview is materialized, so without a second rescan
   the index would keep describing a tree that no longer exists."
  (:require [hive-carto.artisan.action-algebra.contract-registry :as creg]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.artisan.carto.read :as carto]
            [hive-carto.artisan.carto.read.verify-iso :as verify-iso]
            [hive-carto.candidate.image-safe :as image-safe]
            [hive-carto.candidate.overlay :as overlay]
            [hive-carto.candidate.production :as production]
            [hive-carto.cartography.scan :as scan]
            [hive-contracts.candidate.world :as world]
            [hive-dsl.result :as r]
            [hive-shape.fs.ops :as file-ops]
            [hive-carto.carto-editing.behavior-iso :as biso]
            [malli.core :as m]
            [malli.generator :as mg]
            [hive-carto.artisan.action-algebra.contract :as contract]
            [hive-carto.structural :as structural]))

;;; ---------------------------------------------------------------------------
;;; L0 — pure projections
;;; ---------------------------------------------------------------------------

(defn patch-anchor-qns
  "Every qn the patch names. These anchor the isomorphism check's universe."
  [patch]
  (into #{}
        (comp (map patch/op-qn)
              (filter (every-pred string? seq)))
        (patch/flatten-patch patch)))

(defn behavior-anchor-qns
  "Stable qns whose behavior can verify `patch`.

   A relocation is recognizable as insert-form plus delete-form. Its deleted
   qn vanishes at the old name, so it cannot be its own POST anchor. Replace
   each such qn with its PRE Carto callers. Callers that are themselves moved
   are excluded. A missing/blind caller index yields no anchor and therefore a
   loud behavioral abstention, never a false verification. Non-relocation
   patches retain their named qns."
  [scope patch]
  (let [ops (patch/flatten-patch patch)
        relocation? (some #(= :patch/insert-form (:adt/variant %)) ops)
        moved-qns
        (if relocation?
          (into #{}
                (comp (filter #(= :patch/delete-form (:adt/variant %)))
                      (map patch/op-qn)
                      (filter (every-pred string? seq)))
                ops)
          #{})
        named-qns (patch-anchor-qns patch)
        callers
        (into #{}
              (comp (mapcat (fn [qn]
                              (r/rescue []
                                (carto/carto-callers {:qn qn :scope scope}))))
                    (keep :qn)
                    (filter (every-pred string? seq))
                    (remove moved-qns))
              (sort moved-qns))]
    (into (sorted-set)
          (concat (remove moved-qns named-qns) callers))))

(defn lineage
  "The one coordination lineage every snapshot of a world must share."
  [scope branch]
  (str scope "@" (or branch "detached")))

(defn state->world
  "Seal an observed territory state into a WorldRef."
  [scope {:keys [source carto action-algebra]}]
  (let [lin (lineage scope (:branch source))
        rev (:rev source)]
    (world/seal-world
     {:world/version 1
      :world/source (production/snapshot-ref
                     :git (:repository source) (world/sha256 source) lin rev)
      :world/carto (production/snapshot-ref
                    :carto scope (:digest carto) lin rev)
      :world/action-algebra (production/snapshot-ref
                             :action-algebra (:id action-algebra)
                             (world/sha256 action-algebra) lin
                             (str (:timestamp action-algebra)))})))

(defn rebind-metric-sources
  "Rebind each metric's evidence snapshot to the world it is claimed of. A
   metric measured on one world may not be reported against another."
  [target objective-vector]
  (into (sorted-map)
        (map (fn [[metric envelope]]
               (let [system (get-in envelope [:metric/source :snapshot/system])
                     snapshot (case system
                                :git (:world/source target)
                                :carto (:world/carto target)
                                :action-algebra (:world/action-algebra target)
                                (:world/carto target))]
                 [metric (assoc envelope :metric/source snapshot)])))
        objective-vector))

;;; ---------------------------------------------------------------------------
;;; L1 — narrow effect steps
;;; ---------------------------------------------------------------------------

(defn qn-file-resolver
  "Resolve a qn to its source file inside `scope`, or nil."
  [scope]
  (fn [qn]
    (when-let [[ns-part _] (r/rescue nil (file-ops/parse-qn qn))]
      (when-let [dir (r/rescue nil (structural/guess-project-dir scope))]
        (r/rescue nil (file-ops/resolve-ns-to-file ns-part dir))))))

(defn reconform!
  "Re-scan `files` so the Carto index describes the restored disk again."
  [scope files]
  (when (seq files)
    (r/rescue nil (scan/scan-files! {:scope scope :files (vec (sort files))}))))

(defn observe-state!
  "Observe the territory as it stands: git identity, the Carto projection
   digest over `files`, and the Action Algebra head."
  [scope repository files]
  (let [source (production/observe-source repository)]
    (if (nil? source)
      (r/err :observe/source-unobservable {:repository repository})
      (let [carto (production/observe-carto scope files)]
        (cond
          (seq (:errors carto))
          (r/err :observe/carto-unobservable {:errors (:errors carto)})

          ;; A degraded scan (warnings, e.g. forms indexed but 0 edges) is not a
          ;; valid observation basis: state->world would seal a clean-looking
          ;; WorldRef over an index the scan never fully rebuilt. Refuse, exactly
          ;; as CartoReprojector/reproject-world! does — both are observe->seal
          ;; paths and must not disagree on a degradation.
          (seq (:warnings carto))
          (r/err :observe/carto-degraded {:warnings (:warnings carto)})

          :else
          (let [head (production/observe-aa-head)]
            (if (nil? head)
              (r/err :observe/action-algebra-unborn {:scope scope})
              (r/ok {:source (assoc source :repository repository)
                     :carto carto
                     :action-algebra head}))))))))

(defn observe-world!
  "Seal a WorldRef from the territory as it stands."
  [scope repository files]
  (r/let-ok [state (observe-state! scope repository files)]
    (state->world scope state)))

(defn malli-samples
  "Argument samples for `qns`, generated from the malli function schemas the
   codebase already declares with `m/=>`. Returns {qn [[arg ...] ...]}; a qn
   without a schema is simply absent, which the oracle reports as unsamplable
   rather than as agreement."
  [qns sample-count]
  (let [schemas (r/rescue {} (m/function-schemas))]
    (reduce
     (fn [acc qn]
       (let [[ns-part name-part] (r/rescue [nil nil] (file-ops/parse-qn qn))
             schema (get-in schemas [(symbol ns-part) (symbol name-part) :schema])
             input (r/rescue nil (first (m/children schema)))
             samples (when input
                       (r/rescue nil
                                 (vec (repeatedly (or sample-count 10)
                                                  #(vec (mg/generate input))))))]
         (if (seq samples) (assoc acc qn samples) acc)))
     {}
     qns)))

(defn malli-provenance
  "Provenance of each registered function schema behind `qns`, for the qns that
   have one. A schema declaring none reads as :declared, so a hand-written
   contract keeps full weight.

   The oracle samples FROM these schemas, so their evidence kind is the
   evidence kind of any verdict it returns."
  [qns]
  (let [schemas (r/rescue {} (m/function-schemas))]
    (reduce
     (fn [acc qn]
       (let [[ns-part name-part] (r/rescue [nil nil] (file-ops/parse-qn qn))
             schema (get-in schemas [(symbol ns-part) (symbol name-part) :schema])]
         (if schema
           (assoc acc qn (r/rescue (contract/declared) (contract/provenance-of schema)))
           acc)))
     {}
     qns)))

(defn sampled-provenance
  "The weakest provenance among the schemas the oracle would sample for `qns`,
   or nil when none of them declares a contract (nothing was sampled, so there
   is nothing to cap)."
  [qns]
  (contract/weakest (vals (malli-provenance qns))))

(def ^:private image-unsafe-form
  #"\(\s*(defprotocol|definterface|deftype|defrecord|defmulti)\s")

(defn image-unsafe?
  "True when reloading `files` would redefine a protocol, type or multimethod.

   Reloading such a namespace in a LIVE image invalidates every record already
   compiled against it. These files must use the fresh-JVM behavioral path;
   they are never reloaded in the serving image."
  [files]
  (boolean
   (some (fn [path]
           (r/rescue false
                     (boolean (re-find image-unsafe-form (slurp path)))))
         files)))

(defn behavior-verdict
  "Run the behavioural oracle against the MATERIALIZED tree. Returns the
   oracle's Result, or nil when no PRE binding exists. Image-unsafe files run
   in a fresh JVM; infrastructure failure returns explicit unsamplable evidence
   and can never fall back to live reload."
  ([anchors pre-bindings files]
   (behavior-verdict nil anchors pre-bindings files))
  ([scope anchors pre-bindings files]
   (when (seq pre-bindings)
     (r/rescue nil
               (let [samples (malli-samples (vec anchors) 10)]
                 (if (image-unsafe? files)
                   (image-safe/verify!
                    {:scope scope
                     :anchor-qns anchors
                     :pre-bindings pre-bindings
                     :samples-by-qn samples
                     :changed-files files})
                   (do
                     ;; The patch is on disk; the var image still holds the old
                     ;; definitions until the changed namespaces are reloaded.
                     (biso/reload-changed-namespaces! files)
                     (biso/verify-behavior
                      {:anchor-qns anchors
                       :pre-bindings pre-bindings
                       :samples-by-qn samples
                       :changed-files files
                       :auto-gen? true}))))))))

(defn restore-var-image!
  "Reload the changed namespaces from the RESTORED files. The overlay puts the
   disk back; without this the running image would keep the preview's
   definitions. Malli's registry is additive, so each touched qn is removed
   before reload: contracts still present in restored source are registered
   again, contracts introduced only by the preview stay gone, and untouched
   sibling subjects remain intact.

   Skipped for image-unsafe files, which were never reloaded. If reload fails,
   restore the captured entries rather than losing live registry evidence."
  ([files]
   (restore-var-image! files []))
  ([files touched-qns]
   (when (and (seq files) (not (image-unsafe? files)))
     (let [captured (creg/capture touched-qns)]
       (doseq [qn touched-qns]
         (creg/deregister! qn))
       (if (r/rescue false (biso/reload-changed-namespaces! files))
         true
         (do (creg/restore! captured)
             false))))))

 (defn world-basis
  "Observation basis for a departure world: its `:world/hash`, or nil when the
   world carries none."
  [departure]
  (let [h (:world/hash departure)]
    (when (and (string? h) (seq h)) h)))

;;; ---------------------------------------------------------------------------
;;; L2 — the observation port
;;; ---------------------------------------------------------------------------

(defprotocol IPatchObserver
  (observe-patch!
    [observer patch]
    [observer patch basis]
    "Materialize `patch` once and return Result<{:observation/world
     :observation/iso :observation/behavior :observation/basis
     :observation/files}>. Cached by [`basis` patch-digest], so one patch
     reached from two departure worlds is two observations rather than one
     shared answer. The 2-arity observes under the UNBOUND basis and binds the
     result to no departure world."))

(defrecord OverlayPatchObserver [scope repository overlay-port cache]
  IPatchObserver
  (observe-patch! [this patch]
    (observe-patch! this patch nil))
  (observe-patch! [_ patch basis]
    (let [digest (world/sha256 patch)
          k [basis digest]]
      (if-let [hit (get @cache k)]
        (r/ok hit)
        (overlay/with-scope-lease
          scope
          (fn []
            ;; A waiter may find that the holder filled this cache entry.
            (if-let [hit (get @cache k)]
              (r/ok hit)
              (let [anchors (patch-anchor-qns patch)
                    behavior-anchors (behavior-anchor-qns scope patch)
                    ;; The behavioural leg compares the live var image pre vs
                    ;; post, so snapshot before the inner overlay mutates it.
                    pre-bindings
                    (r/rescue {}
                      (biso/snapshot-bindings (vec behavior-anchors)))
                    result
                    (overlay/run-overlay
                     overlay-port
                     {:overlay/patch patch}
                     (fn [{:overlay/keys [files]}]
                       ;; Order matters: the iso check collects pre-edges from
                       ;; the index BEFORE it rescans, so it must run before
                       ;; any other rescan of the materialized tree.
                       (let [iso (verify-iso/verify-isomorphism
                                  {:anchor-qns anchors
                                   :changed-files files
                                   :scope scope})
                             behavior (behavior-verdict
                                       scope behavior-anchors pre-bindings files)]
                         (r/let-ok [state (observe-state! scope repository files)
                                    sealed (state->world scope state)]
                           (r/ok {:observation/world sealed
                                  :observation/iso iso
                                  :observation/behavior behavior
                                  :observation/behavior-anchors
                                  behavior-anchors
                                  :observation/basis basis
                                  :observation/files files})))))
                    files
                    (or (get-in result [:ok :overlay/receipt :overlay/files])
                        (get-in result [:overlay/receipt :overlay/files]))]
                ;; Keep the outer lease until index and image match disk.
                (reconform! scope files)
                (restore-var-image! files anchors)
                (if (r/err? result)
                  (r/err :observe/observation-failed
                         {:patch-digest digest :basis basis :cause result})
                  (let [observation
                        (assoc (:overlay/value (:ok result))
                               :observation/receipt
                               (:overlay/receipt (:ok result)))]
                    (swap! cache assoc k observation)
                    (r/ok observation)))))))))))

(defn overlay-patch-observer
  "Observer over the live working tree of `scope`. `wrap-overlay` decorates the
   materialization port before the observer sequences it; it must return an
   ICandidateOverlay."
  ([scope repository]
   (overlay-patch-observer scope repository identity))
  ([scope repository wrap-overlay]
   (r/let-ok [overlay-port (overlay/working-tree-overlay
                            scope (qn-file-resolver scope))]
     (let [wrapped (r/rescue nil (wrap-overlay overlay-port))]
       (if (satisfies? overlay/ICandidateOverlay wrapped)
         (r/ok (->OverlayPatchObserver scope repository wrapped (atom {})))
         (r/err :observe/invalid-overlay-decorator {:wrapped wrapped}))))))
