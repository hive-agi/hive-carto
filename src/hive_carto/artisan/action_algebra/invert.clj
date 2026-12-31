;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.invert
  "Action Algebra — state-aware invertibility.

   `patch-algebra/invert-syntactic` inverts only the ops whose inverse needs
   no pre-state (add/remove-require). Everything that matters —
   replace-form, delete-form, insert-form — returns `:needs-old-state`,
   which is why `plan` reported `reversible? false` for exactly the verbs
   the north-star cares about (mem `20260520202011-4178524b`: \"tell me what
   I'm about to break while I can still take it back\").

   This ns plugs the hole patch-algebra explicitly left open. Given the
   pre-state captured at plan time, it produces a concrete INVERSE patch —
   an undo value, not just a boolean — so a committed Action can be rolled
   back to the byte.

   PURE. `pre-state` is the captured-at-plan-time snapshot, injected by
   `core` from `ctx`:

     {:bodies  {qn -> old-body-string}   ;; for replace/delete inverse
      :files   {qn -> file-string}       ;; where to re-insert a deleted form
      :created [qn ...]                   ;; qns this patch inserts, in order —
                                          ;; the inverse of an insert is a delete
      :rekey   {old-qn -> new-qn}}        ;; rename: the def's inverse targets
                                          ;; the renamed (new) qn, body keyed by old

   Inverse table (mirrors patch-algebra's reverse-then-concat shape):
     replace-form {qn b'}   → replace-form {(rekey qn) (bodies qn)}
     delete-form  {qn}      → insert-form  {file (files qn) body (bodies qn)}
     insert-form  {file b}  → delete-form  {qn (created i)}   (positional)
     add/remove-require     → delegate to patch-algebra/invert-syntactic
   Anything else (create-file, alias-def, insert-declare) → r/err :needs-state."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.artisan.action-algebra.action :as action]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.artisan.carto.algebra :as palg]
            [hive-carto.artisan.action-algebra.contract :as contract]
            [hive-carto.artisan.carto.algebra.schema :as ps]
            [malli.core :as m]
            [hive-carto.artisan.action-algebra.ctx-schema :as ctxs]))

;; =============================================================================
;; Name helpers
;; =============================================================================

(defn form-name
  "Last segment of a qn (\"a.b/foo\" -> \"foo\"); identity if unqualified."
  [qn]
  (when (string? qn)
    (if-let [i (str/last-index-of qn "/")]
      (subs qn (inc i))
      qn)))

(defn def-name
  "Best-effort name of the top-level def form in `body` (the second symbol).
   Guarded read — returns nil on unparseable / non-def input."
  [body]
  (when (string? body)
    (try
      (let [form (read-string body)]
        (when (and (seq? form) (>= (count form) 2) (symbol? (second form)))
          (name (second form))))
      (catch Exception _ nil))))

(defn requalify
  "Swap the name segment of `qn` for `new-name`, keeping its namespace
   (\"a.b/foo\" + \"bar\" -> \"a.b/bar\")."
  [qn new-name]
  (if-let [i (str/last-index-of qn "/")]
    (str (subs qn 0 i) "/" new-name)
    new-name))

;; =============================================================================
;; Per-op inverse
;; =============================================================================

(defn invert-op
  "Inverse of one atomic op given `pre-state` and (for insert-form) the
   `created-qn` matched positionally. Returns r/ok {:patch ..} | r/err
   :needs-state {:ops [op]}.

   Schema co-move (move-form): pre-state `:schemas` (qn -> [{:text :require}])
   carries the moved qn's attached (m/=> subj …)/(s/fdef subj …) satellites.
   Their forward ops invert as a UNIT so a satellite move is as reversible as a
   plain move — otherwise the nameless satellite insert has no :created qn and
   the whole inverse degrades to :needs-state:
     - the source delete-form (:with-schemas?, which stripped the satellites)
       inverts to re-insert the defn AND each satellite back into source;
     - the destination defn insert inverts to a :with-schemas? delete that
       strips the defn AND its co-moved satellite from dest in one op;
     - each satellite insert then inverts to :empty (already handled above);
     - every add-require is inverted ONLY when resolver proved it was absent
       before the move (`:added-requires`), never by guessing.

   Contract install (install-contract): pre-state `:installed` (satellite text
   -> {:qn subject :file owning-file}) names the satellite this patch ADDS. Its
   inverse is a `:schemas-only?` delete of that subject in that file, which
   strips the satellite and leaves the subject untouched — a true algebraic
   inverse, not a snapshot restore. The file is carried explicitly because the
   inverse must resolve without a second index lookup."
  [op pre-state created-qn]
  (let [{:keys [bodies files rekey schemas added-requires installed]} pre-state
        sat-texts (into #{} (for [[_ sats] schemas s sats] (:text s)))]
    (case (:adt/variant op)
      :patch/replace-form
      (if-let [b (get bodies (:qn op))]
        (r/ok {:patch (patch/carto-patch :patch/replace-form
                                         {:qn (get rekey (:qn op) (:qn op)) :new-body b})})
        (r/err :needs-state {:ops [op]}))

      :patch/delete-form
      (let [b    (get bodies (:qn op))
            f    (get files (:qn op))
            sats (get schemas (:qn op))]
        (if (and b f)
          (r/ok {:patch (apply patch/concat-patch
                               (patch/carto-patch :patch/insert-form
                                                  {:file f :body b :after nil})
                               (mapv (fn [s]
                                       (patch/carto-patch :patch/insert-form
                                                          {:file f :body (:text s) :after nil}))
                                     sats))})
          (r/err :needs-state {:ops [op]})))

      :patch/insert-form
      (if-let [{:keys [qn file]} (get installed (:body op))]
        (r/ok {:patch (patch/carto-patch :patch/delete-form
                                         (cond-> {:qn qn :schemas-only? true}
                                           file (assoc :file file)))})
        (cond
          (contains? sat-texts (:body op))
          (r/ok {:patch (patch/carto-patch :patch/empty {})})

          created-qn
          (r/ok {:patch (patch/carto-patch :patch/delete-form
                                           (cond-> {:qn created-qn}
                                             (seq sat-texts) (assoc :with-schemas? true)))})

          :else
          (r/err :needs-state {:ops [op]})))

      :patch/add-require
      (if (contains? pre-state :added-requires)
        (if (contains? added-requires [(:file op) (:ns op)])
          (palg/invert-syntactic op)
          (r/err :needs-state {:ops [op]}))
        (palg/invert-syntactic op))

      (:patch/remove-require :patch/empty)
      (palg/invert-syntactic op)

      ;; create-file / alias-def / insert-declare — not yet invertible here
      (r/err :needs-state {:ops [op]}))))

;; =============================================================================
;; Patch inverse
;; =============================================================================

(defn invert-with-state
  "State-aware inverse of a (possibly compound) patch. Reverses op order
   (undo unwinds the stack) and concats. Returns r/ok {:patch inverse} when
   EVERY op inverts, else r/err :needs-state {:ops [...]} listing the ops
   that lacked captured state — partial inverses are not silently dropped."
  [patch pre-state]
  (let [flat        (patch/flatten-patch patch)
        insert-idxs (keep-indexed
                     (fn [i op]
                       (when (= :patch/insert-form (:adt/variant op)) i))
                     flat)
        created-by  (zipmap insert-idxs
                            (concat (:created pre-state) (repeat nil)))
        inverses    (vec (map-indexed
                          (fn [i op]
                            (invert-op op pre-state (get created-by i)))
                          flat))
        errs        (filterv r/err? inverses)]
    (if (seq errs)
      (r/err :needs-state {:ops (vec (mapcat :ops errs))})
      (r/ok {:patch (apply patch/concat-patch
                           (reverse (mapv #(get-in % [:ok :patch]) inverses)))}))))

;; =============================================================================
;; Action-aware pre-state + convenience
;; =============================================================================

(defn state-for
  "Build the inverse pre-state for `action` from `ctx`.

   :bodies  = ctx :source (old form text, keyed by qn)
   :files   = ctx :file-of
   :schemas = ctx :schemas (move-form: the moved qn's attached satellites, so
              invert-op can reconstruct them — re-insert into source, strip from
              dest — instead of degrading to :needs-state on the nameless op)
   :rekey   = rename only: {old-qn -> new-qn} so the def's inverse targets the
              renamed form (the old qn no longer resolves post-rename)
   :added-requires = move / install-contract only: target libspecs proven absent
                     before planning, so their remove-require inverses cannot
                     erase pre-existing target dependencies.
   :installed = install-contract only: {satellite-text -> {:qn subject :file f}}
                for the contract this action ADDS, so its insert inverts to a
                :schemas-only? delete rather than degrading to :needs-state.
   :created = the qn(s) this action's patch inserts, derived from intent:
              - move-form: the destination qn (ctx :move/to-ns + original
                name). `:to-file` is a PATH, never a ns, so the destination
                ns is resolved upstream (resolve-ctx) into `:move/to-ns`. When
                it is absent the created qn is nil — the insert-form inverse
                then honestly returns :needs-state (reversible? false) instead
                of fabricating a path-shaped qn that no undo could resolve.
              - extract-effect-to-boundary: boundary-ns + parsed boundary name
              - others: none"
  [action ctx]
  (let [qn           (action/primary-qn action)
        variant      (:adt/variant action)
        target-file  (or (get-in ctx [:move/target :file]) (:to-file action))
        install?     (= :action/install-contract variant)
        install-tgt  (:contract/target ctx)
        install-file (or (:file install-tgt) (get-in ctx [:file-of qn]))
        install-text (when install?
                       (contract/contract-text (form-name qn)
                                               (:schema action)
                                               (:provenance action)))
        state        {:bodies  (:source ctx {})
                      :files   (:file-of ctx {})
                      :schemas (:schemas ctx {})
                      :rekey   (case variant
                                 :action/rename-symbol {qn (requalify qn (:new-name action))}
                                 {})
                      :created (case variant
                                 :action/move-form
                                 [(when-let [to-ns (:move/to-ns ctx)]
                                    (str to-ns "/" (form-name qn)))]

                                 :action/extract-effect-to-boundary
                                 (let [bn (def-name (get-in ctx [:proposed (:boundary-ns action)]))]
                                   [(when bn (str (:boundary-ns action) "/" bn))])

                                 [])}]
    (cond-> state
      (= :action/move-form variant)
      (assoc :added-requires
             (into #{} (map (fn [{:keys [ns]}] [target-file ns]))
                   (get-in ctx [:move/requirements :add-specs] [])))

      install?
      (assoc :installed (if install-text
                          {install-text {:qn qn :file install-file}}
                          {})
             :added-requires (if-let [req-ns (:ns (:require install-tgt))]
                               #{[install-file req-ns]}
                               #{})))))

(defn inverse-for
  "Convenience: inverse of `patch` produced by `action`, using `ctx`'s
   captured pre-state. r/ok {:patch undo} | r/err :needs-state."
  [action patch ctx]
  (invert-with-state patch (state-for action ctx)))

;; =============================================================================
;; Action-level inverse — a semantic inverse re-lowered at undo time
;; =============================================================================

(defn inverse-action
  "The semantic inverse of `action` as another Action value, or nil when the
   verb has no action-level inverse (only a snapshot patch undo).

   The inverse of `rename old→new` is `rename new→old`: re-lowering it at undo
   time against the LIVE territory finds the *current* callers of the new name
   and rewrites them back — preserving any edits made after the commit, which
   a snapshot patch (frozen at plan time, keyed to the new qn) would clobber.
   This is the AAMCP-F2c fix: the rename inverse is a reverse-rename, not a
   qn-stale byte-restore.

   PURE — just swaps qn/name. The re-lowering (an effect) lives in `undo`."
  [action]
  (case (:adt/variant action)
    :action/rename-symbol
    (let [qn (:qn action)]
      {:adt/type    :Action
       :adt/variant :action/rename-symbol
       :qn          (requalify qn (:new-name action))
       :new-name    (form-name qn)})

    nil))

;; =============================================================================
;; Re-lowering completeness guard — reject a stale/incomplete reverse-action
;; =============================================================================

(def ^:private form-touching-variants
  "Patch op variants that add, remove, or rewrite a top-level form."
  #{:patch/replace-form :patch/delete-form :patch/insert-form})

(defn count-form-ops
  "Number of form-touching ops (replace/delete/insert) in `patch`. Structural
   ops (add/remove-require, empty, concat wrappers) are not counted."
  [patch]
  (->> (patch/flatten-patch patch)
       (filter (comp form-touching-variants :adt/variant))
       count))

(defn relowered-covers-forward?
  "True when `inverse` touches >= as many forms as `forward`. False signals an
   incomplete re-lowering (dropped caller ops vs the forward patch) — reject the
   reverse-action so undo falls back to the byte-exact frozen inverse."
  [forward inverse]
  (>= (count-form-ops inverse) (count-form-ops forward)))

;; =============================================================================
;; Contracts
;; =============================================================================

(def PreState
  "The captured-at-plan-time snapshot `invert-op` reads (see the ns doc).
   Every key is optional: an absent fact makes the op that needs it answer
   :needs-state, never a guess."
  [:map
   [:bodies {:optional true} [:map-of :string :string]]
   [:files {:optional true} [:map-of :string :string]]
   [:schemas {:optional true} [:map-of :string [:sequential [:map {:closed false} [:text :string]]]]]
   [:rekey {:optional true} [:map-of :string :string]]
   [:created {:optional true} [:sequential [:maybe :string]]]
   [:added-requires {:optional true} [:set [:tuple [:maybe :string] [:maybe :string]]]]
   [:installed {:optional true} [:map-of :string [:map [:qn [:maybe :string]] [:file [:maybe :string]]]]]])

(m/=> form-name [:=> [:cat :any] [:maybe :string]])
(m/=> def-name [:=> [:cat :any] [:maybe :string]])
(m/=> requalify [:=> [:cat :string :string] :string])
(m/=> invert-op [:=> [:cat ps/Patch PreState [:maybe :string]] ps/PatchResult])
(m/=> invert-with-state [:=> [:cat ps/Patch PreState] ps/PatchResult])
(m/=> state-for [:=> [:cat action/ActionSchema ctxs/ctx-schema] PreState])
(m/=> inverse-for [:=> [:cat action/ActionSchema ps/Patch ctxs/ctx-schema] ps/PatchResult])
(m/=> inverse-action [:=> [:cat action/ActionSchema] [:maybe action/ActionSchema]])
(m/=> count-form-ops [:=> [:cat ps/Patch] [:int {:min 0}]])
(m/=> relowered-covers-forward? [:=> [:cat ps/Patch ps/Patch] :boolean])
