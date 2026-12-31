;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.fixture
  "Hermetic code-start -> code-end fixture harness for the action algebra.

   A fixture case is a directory tree:

     <case>/
       before/<rel>...   start source tree (paths relative to the case)
       plan.edn          {:action {..} :ctx {..}} — ctx carries the
                         controlled rewrite bodies (:proposed/:source/:lowered)
                         and :file-of {qn rel}
       after/<rel>...    golden END source tree (regenerated w/ UPDATE_GOLDEN)
       patch.edn         golden lowered-CartoPatch projection (inner snapshot)

   `run-case` copies before/ into a throwaway temp dir, runs `aac/plan` to
   lower the Action to a CartoPatch, localises the patch's file refs onto
   the temp tree (so apply needs no carto/KG/project resolution), applies it
   via `patch-apply/apply-patch!`, and returns the resulting source tree plus
   a stable patch projection for golden comparison.

   Hermetic by construction: no carto scan, no KG, no project-dir guessing.
   plan.edn supplies every rewrite body literally — THAT is the reproducible
   control point and the spec a RED test pins. Phase 2 (live) will populate
   ctx from a carto store scanned over before/ instead; the case layout is
   unchanged."
  (:require [clojure.java.io :as io]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as pa]
            [hive-carto.artisan.action-algebra.core :as aac]
            [hive-carto.artisan.action-algebra.derive :as derive]
            [hive-carto.artisan.action-algebra.resolve-ctx :as rc]
            [hive-carto.artisan.action-algebra.tier :as tier]
            [hive-carto.artisan.carto.read :as cq]
            [hive-carto.artisan.carto.plan.resolve-qns :as rqns]
            [hive-carto.artisan.action-algebra.homoiconic :as homo]))

;; =============================================================================
;; Filesystem tree helpers (relative-path keyed maps)
;; =============================================================================

(defn- rel-files
  "Lazy seq of [rel-path ^File] for every regular file under `root`."
  [root]
  (let [base (io/file root)
        n    (count (.getPath base))]
    (->> (file-seq base)
         (filter #(.isFile ^java.io.File %))
         (map (fn [^java.io.File f]
                [(subs (.getPath f) (inc n)) f])))))

(defn slurp-tree
  "Read a source tree rooted at `root` into a {rel-path content} map.
   Missing root -> empty map."
  [root]
  (if (.exists (io/file root))
    (into (sorted-map) (map (fn [[rel ^java.io.File f]] [rel (slurp f)])) (rel-files root))
    (sorted-map)))

(defn write-tree!
  "Spit a {rel-path content} map under `root`, creating parent dirs."
  [root tree]
  (doseq [[rel content] tree]
    (let [dest (io/file root rel)]
      (io/make-parents dest)
      (spit dest content))))

(defn rm-rf!
  "Recursively delete a directory tree. Safe on a missing path."
  [root]
  (let [f (io/file root)]
    (when (.exists f)
      (doseq [^java.io.File c (reverse (file-seq f))]
        (.delete c)))))

(defn- temp-dir!
  "Create a fresh throwaway directory under java.io.tmpdir."
  []
  (let [d (io/file (System/getProperty "java.io.tmpdir")
                   (str "aa-fixture-" (System/nanoTime)))]
    (.mkdirs d)
    (.getPath d)))

;; =============================================================================
;; Case I/O
;; =============================================================================

(defn read-plan
  "Read a case's plan.edn -> {:action {..} :ctx {..}}."
  [case-dir]
  (edn/read-string (slurp (io/file case-dir "plan.edn"))))

;; =============================================================================
;; Patch projection + localisation
;; =============================================================================

(def ^:private op-keys
  "CartoPatch op fields worth pinning, in a stable order."
  [:adt/variant :qn :file :new-body :body :after :to-file
   :ns :as :name :target-qn :visibility :anchor-before :names])

(defn stable-patch
  "Deterministic EDN projection of a (flattened) CartoPatch — a vec of op
   maps holding only the present op-keys. Taken BEFORE localisation so no
   temp path leaks into the golden snapshot."
  [flat-ops]
  (mapv (fn [op]
          (into (sorted-map)
                (keep (fn [k] (when-some [v (get op k)] [k v])) op-keys)))
        flat-ops))

(defn- localize-op
  "Inject an absolute temp-tree :file onto a patch op so `apply-patch!` needs no
   project resolution. qn-keyed ops (replace/delete) take their rel from ctx
   :file-of; file-bearing ops (insert/create) already carry a relative :file.
   A POSITIONAL replace — rename's satellite-subject rewrite — instead carries
   its path at [:target :file] as an ABSOLUTE before/ path; remap that onto the
   temp tree too, else the op edits the fixture source, not the temp copy
   (SCHEMA-AA-8)."
  [op tmp before-root file-of]
  (letfn [(onto-tmp [f]
            (when f
              (let [pfx (str before-root "/")
                    rel (if (str/starts-with? f pfx) (subs f (count pfx)) f)]
                (.getPath (io/file tmp rel)))))]
    (let [rel (or (:file op) (get file-of (:qn op)))]
      (cond-> op
        rel                         (assoc :file (onto-tmp rel))
        (get-in op [:target :file]) (assoc-in [:target :file]
                                              (onto-tmp (get-in op [:target :file])))))))

;; =============================================================================
;; Live resolve-ctx — drive the REAL resolve-ctx over before/ source-as-data
;; =============================================================================
;;
;; `:derive` computes the lowering bodies directly (pure src derivations); a
;; `:resolve true` case instead puts `resolve-ctx` ITSELF in the loop — the
;; same boundary the live MCP plan handler calls. resolve-ctx reads territory
;; through the carto query surface (`cq/carto-definition|callers|callees`),
;; `rqns/resolve-qn` (the rename/inline recipes), and `tier/ns-tiers`. Rather
;; than a heavyweight, store-polluting LSP scan of before/, those reads are
;; redirected at a source-as-data index built from before/ — so resolve-ctx
;; runs its real orchestration (recipe lowering, pre-state harvest, the
;; :ctx/resolved + :ctx/missing bookkeeping) hermetically. The redef window is
;; one synchronous call, then restored.

(defn- before-index
  "Index every top-level def in before/ -> {qn {:rel :abs :text :ns}}, keyed by
   the on-disk before/ paths under `case-dir` so `resolve-qn`/`extract-form`
   read the real text. Nameless attached-schema satellites (m/=> / s/fdef) are
   skipped: their 2nd element is the SUBJECT symbol, so `top-level-forms` reads
   it as the form :name and it would shadow the subject's real defn on the same
   qn (SCHEMA-AA-8) — the satellite is found via slurp + attached-schemas, not
   the qn index."
  [before-tree case-dir]
  (into {}
        (for [[rel content] before-tree
              :when (re-find #"\.clj[cx]?$" rel)
              :let [ns-name (second (re-find #"\(ns\s+([a-zA-Z0-9_.\-]+)" content))]
              :when ns-name
              f (derive/top-level-forms content)
              :when (and (:name f)
                         (not= (:name f) ns-name)
                         (not (#{"=>" "fdef"} (name (:head f)))))]
          [(str ns-name "/" (:name f))
           {:rel rel :abs (.getPath (io/file case-dir "before" rel))
            :text (:text f) :ns ns-name}])))

(defn- callers-from-index
  "Caller rows for `qn`: every OTHER indexed form whose text references qn's
   short name. Mirrors carto-callers' shape ([{:qn ..}])."
  [idx qn]
  (let [short (subs qn (inc (str/last-index-of qn "/")))]
    (vec (for [[cqn {:keys [text]}] idx
               :when (and (not= cqn qn) (derive/form-refs? text short))]
           {:qn cqn}))))

(defn resolve-ctx-live
  "Run the REAL `resolve-ctx` for `action` against a source-as-data `idx`
   (built from before/), redirecting the carto-read boundary. Returns the
   resolved ctx with :file-of remapped from absolute before/ paths back to the
   case-relative rels the localize step expects."
  [action idx]
  (let [qn   (:qn action)
        verb (:adt/variant action)
        rel-of (fn [q] (get-in idx [q :rel]))]
    (with-redefs
      [cq/carto-definition (fn [{:keys [qn]}]
                             (when-let [e (idx qn)] [{:file (:abs e) :content (:text e)}]))
       cq/carto-callers    (fn [{:keys [qn]}] (callers-from-index idx qn))
       cq/carto-callees    (fn [_] [])
       tier/ns-tiers       (fn [_] {})
       rqns/resolve-qn     (fn [q _scope & _]
                             (if-let [e (idx q)]
                               {:qn q :file (:abs e) :line 1 :form-text (:text e) :entry-id nil}
                               {:error (str "unresolved qn in before/ index: " q)}))]
      (let [ctx (rc/resolve-ctx {:qn qn :verb verb :scope "aa-fixture-live"
                                 :new-name (:new-name action)})]
        (assoc ctx :file-of
               (into {} (for [[q _] (:file-of ctx) :when (rel-of q)] [q (rel-of q)])))))))

;; =============================================================================
;; The hermetic loop: before-source + Action -> end-source
;; =============================================================================

(defn run-case
  "Run one fixture case end-to-end in a throwaway temp dir.

   Returns:
     {:plan        the (r/ok verdict) | (r/err ..) from aac/plan
      :expect      optional expected incomplete-plan contract from plan.edn
      :patch-proj  stable EDN projection of the lowered CartoPatch
      :apply       apply-patch! result
      :before      {rel content} start tree
      :after       {rel content} END tree (the source-text golden)}"
  [case-dir]
  (let [plan     (read-plan case-dir)
        action   (:action plan)
        before   (slurp-tree (io/file case-dir "before"))
        ;; ctx comes from one of three sources, in precedence order:
        ;;   :resolve true   -> the REAL resolve-ctx, driven over before/ (live)
        ;;   :derive <kind>  -> pure src derivation of the lowering bodies
        ;;   :ctx {..}       -> hand-supplied static seed
        ctx      (cond
                   (:resolve plan) (resolve-ctx-live action (before-index before case-dir))
                   (:derive plan)  (homo/derive-ctx (:derive plan) plan before)
                   :else           (:ctx plan))
        tmp      (temp-dir!)
        ;; A resolve-mode rename's positional satellite op carries an absolute
        ;; before/ path at [:target :file]; localize-op strips this prefix to
        ;; land it on the temp tree instead of the fixture source (SCHEMA-AA-8).
        before-root (.getPath (io/file case-dir "before"))]
    (try
      (write-tree! tmp before)
      (let [v-res     (aac/plan action ctx)
            verdict   (when (r/ok? v-res) (:ok v-res))
            the-patch (:patch verdict)
            flat      (when the-patch (patch/flatten-patch the-patch))
            localized (when (seq flat)
                        (apply patch/concat-patch
                               (map #(localize-op % tmp before-root (:file-of ctx)) flat)))
            a-res     (when localized (pa/apply-patch! localized {}))]
        {:expect     (:expect plan)
         :plan       v-res
         :patch-proj (stable-patch (or flat []))
         :apply      a-res
         :before     before
         :after      (slurp-tree tmp)})
      (finally
        (rm-rf! tmp)))))
