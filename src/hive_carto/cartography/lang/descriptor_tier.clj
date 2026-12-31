;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.lang.descriptor-tier
  "The adapter that turns a published LangTier DESCRIPTOR into a value the
   ports accept.

   A descriptor is a flat map crossing a library boundary, and it names its
   entry points as SYMBOLS so that reading it costs a deref. This namespace is
   the ONE promotion of that boundary map into a semantic value; every stratum
   above works on the value and never on the map, and every symbol resolves at
   CALL time so an absent tier library is a configuration rather than a
   release-build failure.

   Rationale: an earlier design decision, 20260901172602-686a86c2."
  (:require [hive-carto.cartography.lang.ports :as ports]
            [hive-carto.resolve :as hcr]))

(defmulti edit-entry
  "The descriptor path holding the entry point for edit operation `op`.

   Open by construction: a tier that ships an operation carto does not know
   registers a method here, rather than this namespace growing a case ladder
   that only its author can extend."
  identity)

(defmethod edit-entry :replace [_] [:edit :replace-decl])
(defmethod edit-entry :insert-after [_] [:edit :insert-decl-after])
(defmethod edit-entry :delete [_] [:edit :delete-decl])
(defmethod edit-entry :default [_] nil)

(defn- entry-var
  [descriptor path]
  (some-> (get-in descriptor path) hcr/try-resolve))

(defn- absent
  [what]
  {:error (str "this tier names no " what " entry") :reason :entry-absent})

(defn- guarded
  "Run `f`, turning a throw into this subsystem's refusal shape. A tier is
   another library's code; it may throw, and a throw crossing the port would
   be an unhandled failure at whatever handler happened to call."
  [reason f]
  (try (f) (catch Throwable e {:error (or (ex-message e) (str e)) :reason reason})))

(def evidence-syms
  "hive-shape's evidence facade, spelled once. Resolved at CALL time: a
   hive-shape below the version that publishes `lang.evidence` leaves the
   role answering a Failure rather than failing to load."
  {:contract 'hive-shape.lang.evidence/contract
   :provable 'hive-shape.lang.evidence/provable
   :lift     'hive-shape.lang.evidence/lift})

(defn- evidence-call
  "Call hive-shape's evidence facade `k` over `descriptor` and `decl`.

   Three refusals, each shaped like every other Failure: the descriptor
   names no `:evidence` entry; the facade is not on the classpath; the
   facade threw."
  [descriptor k decl]
  (cond
    (nil? (:evidence descriptor)) (absent ":evidence")
    :else
    (if-let [f (hcr/try-resolve (get evidence-syms k))]
      (guarded :evidence-threw #(f descriptor decl))
      {:error "hive-shape.lang.evidence is not on the classpath"
       :reason :evidence-unavailable})))

(defrecord DescriptorTier [descriptor]
  ports/ILangDialect
  (language [_] (:language descriptor))
  (claims-extension? [_ ext] (contains? (set (:extensions descriptor)) ext))

  ports/ILangRender
  (form-data? [_ v]
    (boolean
     (and (map? v)
          (when-let [valid? (entry-var descriptor [:validate])]
            (try (valid? v) (catch Throwable _ false))))))

  (render-node [_ node]
    (if-let [render (entry-var descriptor [:render :node])]
      (guarded :render-threw
               #(let [out (render node)]
                  (if (string? out)
                    out
                    {:error "the tier's renderer did not answer source text"
                     :reason :render-failed})))
      (absent ":render :node")))

  ports/ILangParse
  (parse-source [_ source]
    ;; `:parse` is the one LangTier entry that is legitimately absent, so its
    ;; absence is a refusal shaped like every other and never a throw. A
    ;; descriptor tier claims the ROLE unconditionally and refuses per ENTRY;
    ;; a tier shipping its own record is free to decline the role outright.
    (if-let [f (entry-var descriptor [:parse])]
      (guarded :parse-threw
               #(let [out (f source)]
                  (if (and (map? out) (not (:error out)) (contains? out :decls))
                    out
                    (if (:error out)
                      out
                      {:error "the tier's parser did not answer :decls"
                       :reason :parse-failed}))))
      (absent ":parse")))

  ports/ILangIndex
  (index-module [_ root opts]
    ;; Same shape as `:parse`: the role is claimed, the entry may be absent,
    ;; and absence is a refusal. A probe against an absent entry is therefore
    ;; a Failure rather than `{:available? false}`, and the analyzer reads
    ;; both as `not available`.
    (if-let [f (entry-var descriptor [:index])]
      (guarded :index-threw #(f root opts))
      (absent ":index")))

  ports/ILangRefs
  (refs-of [_ root id opts]
    (if-let [f (entry-var descriptor [:refs])]
      (guarded :refs-threw #(f root id opts))
      (absent ":refs")))

  ports/ILangCheck
  (check-module [_ root files opts]
    (if-let [f (entry-var descriptor [:check])]
      (guarded :check-threw #(f root files opts))
      (absent ":check")))

  ports/ILangPattern
  (pattern-of [_ snippet opts]
    (if-let [f (entry-var descriptor [:pattern])]
      (guarded :pattern-threw #(f snippet opts))
      (absent ":pattern")))

  ports/ILangImports
  (-edit-imports [_ source ops]
    (if-let [f (entry-var descriptor [:imports])]
      (guarded :imports-threw #(f source ops))
      (absent ":imports")))

  ports/ILangEdit
  (declaration-extent [_ source line opts]
    (if-let [f (entry-var descriptor [:extent])]
      (guarded :extent-threw #(f source line opts))
      (absent ":extent")))

  (edit-declaration [_ op source line new-text opts]
    (if-let [path (edit-entry op)]
      (if-let [f (entry-var descriptor path)]
        (guarded :edit-threw
                 ;; A delete carries no text, and the tier's entry takes none.
                 #(if (= :delete op)
                    (f source line opts)
                    (f source line new-text opts)))
        (absent (pr-str path)))
      {:error (str "no edit entry is registered for operation " (pr-str op))
       :reason :unknown-op}))

  (verify-source [_ source]
    (if-let [f (entry-var descriptor [:verify])]
      (guarded :verify-threw #(f source))
      ;; A tier that declares no verifier has no postcondition to keep. That
      ;; is a stated limit, not a failure — the caller reports the edit as
      ;; UNVERIFIED rather than refusing it or claiming a gate that never ran.
      {:skip true :reason :no-verifier})))

(defn ->tier
  "Promote a descriptor map into a tier value, or nil when it is not a map.

   A value that already satisfies `ILangDialect` is passed through: a tier
   library that ships its own record is the second real representation, and
   wrapping it would flatten it back into a map."
  [descriptor]
  (cond
    (satisfies? ports/ILangDialect descriptor) descriptor
    (map? descriptor) (->DescriptorTier descriptor)
    :else nil))

(extend-type DescriptorTier
  ports/ILangVerifyInput
  (verify-source-input [t source opts]
    (if-let [f (entry-var (:descriptor t) [:verify])]
      (guarded :verify-threw
               ;; A :verify entry published before the input arity takes the
               ;; candidate alone.
               #(try (f source opts)
                     (catch clojure.lang.ArityException _ (f source))))
      {:skip true :reason :no-verifier})))

(extend-type DescriptorTier
  ports/ILangEvidence
  (contract-of [t decl] (evidence-call (:descriptor t) :contract decl))
  (provable-of [t decl] (evidence-call (:descriptor t) :provable decl))
  (lift-of [t decl] (evidence-call (:descriptor t) :lift decl)))
