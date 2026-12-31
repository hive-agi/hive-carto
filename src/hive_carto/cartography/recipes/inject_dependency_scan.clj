;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipes.inject-dependency-scan
  "Scanner for the `inject-dependency` recipe: the dependency-inversion (DIP)
   FINDER.

   `make-pure` and `extract-effect-to-boundary` both dispatch to
   `hive-shape.rewrite.effect-scan/scan-file`, so they emit the same hits. This
   recipe answers a different question: not `is this defn effectful?` but
   `which collaborator should arrive as a PORT PARAMETER?`.

   ## What counts as a dependency

   A call written through a namespace (`db/read`, `http/get`) whose member is a
   root of the EFFECTIVE vocabulary, minus the built-in roots another recipe
   already owns:

     clojure.core       atom, swap!, println, slurp   -> make-pure
     clojure.java.*     io / shell                    -> make-pure
     System, java.time  clocks                        -> ttrack-port-*
     java.net.*         sockets                       -> platform, not a component

   What survives is a call into ANOTHER COMPONENT (a store read, an HTTP
   client), which is exactly the thing a port would name. `component-qn?` is the
   one place that classification lives.

   ## Kinds (both REVIEW-ONLY, no `:new-body`)

     :unanchored-effect-dependency 0.7
       The body reaches a component effect through a namespace while the defn
       takes no parameter for it. Injecting that collaborator as a parameter is
       the DIP move.

     :asymmetric-seam 0.6
       The defn ALREADY takes a collaborator as a parameter (it invokes one of
       its params as a function) and STILL reaches another one through a
       namespace. The seam exists and is half-applied; the reason names both
       sides.

   A defn whose only collaborators are its parameters is CLEAN and produces no
   hit: a recipe that reports work already done teaches its reader to ignore it.

   ## Why no `:new-body`

   Inserting a parameter changes the arity, so every call site outside this file
   must change with it, and `scan-file` sees one file. The transform is
   `action_plan verb=extract-effect-to-boundary`, which carries the law gate and
   the undo this scanner does not."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-shape.parse.forms :as forms]
            [hive-shape.rewrite.effect-scan :as effect-scan]
            [hive-shape.rewrite.effect-vocab :as vocab]
            [malli.core]
            [rewrite-clj.zip :as z]))

;; =============================================================================
;; Constants
;; =============================================================================

(def unanchored-confidence
  "Confidence of the injected-port finder. Clearly above the review band, still
   well under the apply pipeline's 0.85 auto-approve threshold."
  0.7)

(def asymmetric-confidence
  "Confidence of the half-applied-seam finder."
  0.6)

(def ^:private platform-ns-prefixes
  "Namespace prefixes whose calls are the PLATFORM or another recipe's
   territory, never an injectable component."
  ["clojure.core" "clojure.lang" "clojure.java." "java." "javax." "jdk."])

(def ^:private defn-form-types
  "The form types `hive-shape.parse.forms/file-outline` reports for a fn
   definition."
  #{:defn :defn-})

;; =============================================================================
;; Pure: vocabulary classification
;; =============================================================================

(defn qn-namespace
  "The namespace (or class) part of a vocabulary qn string, or nil when the qn
   is not `ns/name` or `Class/member` shaped."
  [qn]
  (when (string? qn)
    (let [i (str/last-index-of qn "/")]
      (when (and i (pos? i)) (subs qn 0 i)))))

(defn component-qn?
  "True when vocabulary root `qn` names ANOTHER COMPONENT: a real namespace (it
   holds a dot, so it is a fully-qualified ns rather than a bare class), and not
   one of the platform or built-in-effect prefixes."
  [qn]
  (let [ns-part (qn-namespace qn)]
    (boolean
     (and ns-part
          (str/includes? ns-part ".")
          (not (some #(str/starts-with? ns-part %) platform-ns-prefixes))))))

(defn component-tags
  "member-name -> effect tag, restricted to COMPONENT roots of `roots`.

   Built on `effect-scan/short->tag` so this scanner and the file-local effect
   finder can never disagree about what a short name maps to, then narrowed by
   `component-qn?` so the platform and built-in effects keep their own recipes.
   Projected at CALL TIME: a root registered after load is seen immediately."
  ([] (component-tags (vocab/effective-roots)))
  ([roots]
   (let [names (into #{}
                     (keep (fn [[qn _]]
                             (when (component-qn? qn)
                               (last (str/split qn #"[/.]")))))
                     roots)]
     (select-keys (effect-scan/short->tag roots) names))))

;; =============================================================================
;; Pure: body analysis
;; =============================================================================

(defn form-sexprs
  "Every sexpr of `form-text` in source order, or nil when it does not parse.
   An element the reader rejects comes back as `::unreadable` rather than
   dropping the whole form."
  [form-text]
  (r/rescue nil
    (let [zloc (z/of-string (str form-text))]
      ;; z/next never answers nil: past the last node it returns an
      ;; END-marked zipper, and z/next on that returns it again. Stop on
      ;; z/end?, as effect-scan does, or the loop never terminates.
      (loop [z zloc acc []]
        (if (or (nil? z) (z/end? z))
          acc
          (recur (z/next z)
                 (conj acc (r/rescue ::unreadable (z/sexpr z)))))))))

(defn alias-call?
  "True when `x` is a symbol written through a namespace (`db/read`). The reader
   already splits it: namespace `db`, name `read`. A bare symbol (`read`) has no
   namespace. A CLASS member (`System/currentTimeMillis`) reads the same way,
   which is why the caller also filters on `component-tags`."
  [x]
  (and (symbol? x) (some? (namespace x))))

(defn member-name
  "The member part of a namespace-qualified call symbol: `db/read` -> `read`."
  [sym]
  (name sym))

(defn call-heads
  "The head symbol of every list sexpr in `sexprs`, in source order."
  [sexprs]
  (keep (fn [x] (when (and (seq? x) (symbol? (first x))) (first x))) sexprs))

(defn component-calls
  "The DISTINCT component calls in `form-text`, as a sorted vector of the source
   spelling (`db/read`, `http/get`).

   Sorted so a hit is deterministic; distinct so re-invoking one root twice does
   not read as two dependencies."
  ([form-text] (component-calls form-text (component-tags)))
  ([form-text tags]
   (->> (call-heads (form-sexprs form-text))
        (filter alias-call?)
        (filter #(contains? tags (member-name %)))
        (mapv str)
        distinct
        sort
        vec)))

(defn parameterised-collaborators
  "The parameters of `args` that are INVOKED as functions in `form-text`: the
   seam that already exists.

   `args` is the RAW SOURCE spelling of each parameter, exactly as
   `hive-shape.parse.forms/file-outline` reports it (`\"a\"`, `\"{:keys [a b]}\"`,
   `\"& rest\"` all appear verbatim), so comparison happens on strings. A
   destructuring form or a rest marker never equals a call head, which is the
   exclusion without needing to parse it."
  [args form-text]
  (let [params (set (or args []))
        heads  (into #{} (map str) (call-heads (form-sexprs form-text)))]
    (into (sorted-set) (filter heads) params)))

(defn first-arity-args
  "The parameter spellings of a row's FIRST arity: the only vector in play for a
   single-arity defn, and the one a reviewer reads first otherwise. Empty when
   the row declares no arity."
  [{:keys [arities]}]
  (vec (:args (first arities))))

;; =============================================================================
;; Pure: classification
;; =============================================================================

(defn classify
  "Classify one defn from its shape.

   ctx: {:params [str] :component-calls [str] :parameterised #{str}}

   Returns {:kind :confidence :details}, or nil when the defn has no dependency
   to inject."
  [{:keys [params component-calls parameterised]}]
  (let [calls (vec component-calls)]
    (cond
      ;; Clean: every collaborator is already a parameter.
      (empty? calls)
      nil

      ;; The seam exists and is half-applied.
      (seq parameterised)
      {:kind       :asymmetric-seam
       :confidence asymmetric-confidence
       :details    {:component-calls calls
                    :injected        (vec parameterised)
                    :why             (str "already takes "
                                          (str/join ", " parameterised)
                                          " as collaborator parameters but still reaches "
                                          (str/join ", " calls) " directly")}}

      ;; No collaborator parameter at all: the DIP move.
      :else
      {:kind       :unanchored-effect-dependency
       :confidence unanchored-confidence
       :details    {:component-calls calls
                    :param-count     (count params)
                    :suggested-port  (first calls)
                    :why             (str "reaches " (str/join ", " calls)
                                          " through a namespace; take it as a parameter "
                                          "so the decision is testable without the component")}})))

(defn suggest
  "Review-only suggestion for a classified candidate. `:new-body` is ALWAYS nil:
   injecting a parameter is an arity change, so the transform belongs to
   `action_plan`, not to this scanner."
  [{:keys [kind confidence details]}]
  (case kind
    :unanchored-effect-dependency
    {:new-body   nil
     :confidence confidence
     :kind       kind
     :reason     (str "inject-dependency: " (:why details)
                      ". Apply via action_plan verb=extract-effect-to-boundary"
                      " (law-checked, undoable); every call site gains one argument.")}

    :asymmetric-seam
    {:new-body   nil
     :confidence confidence
     :kind       kind
     :reason     (str "inject-dependency: " (:why details)
                      ". Half-applied seam: take "
                      (first (:component-calls details))
                      " the way the existing collaborator parameters are taken.")}

    nil))

;; =============================================================================
;; Pure: scan
;; =============================================================================

(defn- hit-for
  "One hit map for an outline row, or nil when the defn has nothing to report."
  [file tags {:keys [type line col body-str] :as row}]
  (when (and (contains? defn-form-types type) body-str)
    (let [args (first-arity-args row)]
      (when-let [cls (classify {:params        args
                                :component-calls (component-calls body-str tags)
                                :parameterised (parameterised-collaborators args body-str)})]
        {:file           file
         :line           line
         :col            (or col 1)
         :old-body-str   body-str
         :enclosing-fn   (:name row)
         :classification cls
         :suggestion     (suggest cls)}))))

(defn scan-source
  "Pure: walk the defns of `source-str` and return a vec of review-only DIP
   candidates. `:file` threads a path onto each hit. Returns [] for unparseable
   source.

   The effective vocabulary is projected ONCE per scan, so every form in one
   file is judged against the same tags."
  [source-str & {:keys [file]}]
  (or (r/rescue
       []
       (let [tags (component-tags)]
         (->> (:forms (forms/file-outline source-str))
              (keep #(hit-for file tags %))
              vec)))
      []))

;; =============================================================================
;; IO: file -> hits (recipes.core/run-recipe dispatch target)
;; =============================================================================

(defn scan-file
  "Read `file`, run `scan-source` over it.
   Input:  {:file str}
   Output: vec of hit maps, or {:error str} when unreadable."
  [{:keys [file]}]
  (if (str/blank? (str file))
    {:error "inject-dependency scan-file: missing :file param"}
    (if-let [src (r/rescue nil (slurp file))]
      (scan-source src :file file)
      {:error (str "Unreadable file: " file)})))

;; =============================================================================
;; Contracts
;; =============================================================================

(malli.core/=> qn-namespace [:=> [:cat :any] [:maybe :string]])

(malli.core/=> component-qn? [:=> [:cat :any] :boolean])

(malli.core/=> component-tags
               [:function
                [:=> [:cat] [:map-of :string :keyword]]
                [:=> [:cat [:maybe [:map-of :string :keyword]]] [:map-of :string :keyword]]])

(malli.core/=> member-name [:=> [:cat :any] :string])

(malli.core/=> component-calls
               [:function
                [:=> [:cat :any] [:sequential :string]]
                [:=> [:cat :any [:maybe [:map-of :string :keyword]]] [:sequential :string]]])

(malli.core/=> parameterised-collaborators
               [:=> [:cat [:maybe [:sequential :any]] :any] [:set :any]])

(malli.core/=> first-arity-args [:=> [:cat :map] [:sequential :any]])

(malli.core/=> classify [:=> [:cat :map] [:maybe :map]])

(malli.core/=> suggest [:=> [:cat [:maybe :map]] [:maybe :map]])

(malli.core/=> scan-file [:=> [:cat :map] :any])
