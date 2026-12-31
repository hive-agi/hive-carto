;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.rewrite
  "U1.3 Edit-Script DSL — declarative match-rewrite over rewrite-clj zippers.

   The LLM expresses tree rewriting as DATA, not as imperative
   write-form/insert-form fn calls. The engine pattern-matches over the
   AST, substitutes captures into a template, and emits a CartoPatch that
   the existing `patch-apply/apply-patch!` engine commits with snapshot
   + rollback + verify-isomorphism.

   ## Spec shape

       {:where {:in-file \"*.clj\"                         ;; OR :paths [...]
                :pattern '(swap! ?a (fn [_] ?expr))         ;; sexpr w/ ?vars + _
                :guard   {:ns-not-in #{\"core.test\"}        ;; optional
                          :ns-in     #{\"foo.bar\"}}}
        :to    '(reset-vals! ?a ?expr)                       ;; same ?vars
        :ensure-require [{:ns \"hive-dsl.atoms\" :as nil}]}    ;; vec of maps

   ## Pipeline

     1. expand `:in-file` glob OR `:paths` → seq of files
     2. for each file: outline → top-level forms with name + body-str
     3. on each named def-form: walk via `rewrite-clj.zip/postwalk`,
        match `:pattern` at every zloc using `structural-search/match-pattern`,
        z/replace matched zloc with parsed substituted `:to` template
     4. if form changed: emit `:patch/replace-form {:qn ns/name :new-body new-body}`
     5. for each `:ensure-require` entry: emit `:patch/add-require`
     6. compose all via `concat-patch`, apply via `patch-apply/apply-patch!`

   Phase 1 milestone of the Carto Utopic EPIC (atomicity layer).
   Composes with U1.1 Refactor Tx (apply-patch! gives transactional
   semantics) and registers as the M1.3 recipe `:match` interpreter."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.cartography.structural-search :as ss]
            [hive-shape.parse.forms :as forms]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-system.fs.core :as fs]
            [rewrite-clj.zip :as z]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.config :as cfg]
            [hive-shape.fs.source-exts :as ext]
            [hive-carto.artisan.carto.kernel.target :as target]
            [clojure.walk :as walk]
            [hive-carto.cartography.pattern-source :as ps]
            [rewrite-clj.node :as node]
            [hive-carto.carto-editing.read-back :as read-back]
            [hive-carto.carto-editing.rewrite-explain :as rewrite-explain]
            [malli.core :as m]))

;; =============================================================================
;; Pure — capture collection + template substitution
;; =============================================================================

(defn capture-sym?
  "True if `x` is a `?foo` capture symbol (length > 1, leading ?)."
  [x]
  (and (symbol? x)
       (let [s (name x)]
         (and (> (count s) 1)
              (= \? (first s))))))

(defn collect-captures
  "Walk `template` (any Clojure form), return a distinct vec of every
   `?cap` symbol found. Does not include the bare `_` wildcard.

   Example:
     (collect-captures '(reset-vals! ?a ?expr))
       => [?a ?expr]"
  [template]
  (->> (tree-seq coll? seq template)
       (filter capture-sym?)
       distinct
       vec))

(defn- positional-placeholder?
  "True for a symbol a `#()` binds by position: `%`, `%&` or `%N`."
  [x]
  (and (symbol? x)
       (nil? (namespace x))
       (let [n (name x)]
         (and (str/starts-with? n "%")
              (let [tail (subs n 1)]
                (or (= "&" tail)
                    (every? #(Character/isDigit ^char %) tail)))))))

(defn- free-placeholder?
  "True when the capture text `text` holds a positional placeholder that no
   `#()` INSIDE `text` binds: `(:id %)` does, `#(inc %)` does not."
  [text]
  (let [root (z/of-string* text)]
    (boolean
     (some (fn [loc]
             (and (= :token (z/tag loc))
                  (positional-placeholder? (r/rescue nil (z/sexpr loc)))
                  (not-any? #(= :fn (z/tag %))
                            (take-while some? (iterate z/up (z/up loc))))))
           (take-while #(and % (not (z/end? %))) (iterate z/next root))))))

(def ^:dynamic *reader-fn-context?*
  "True while rendering the replacement for a match site INSIDE a source `#()`
   that survives the replacement; `rewrite-source` binds it per site."
  false)

(defn substitute-template
  "Render template form `template` with capture bindings filled in, through
   `pattern-source/emit-source-pattern`. Returns the rendered source string.

   `template` is pattern DATA (a form built in Clojure, or source text a
   boundary parsed with `pattern-source/parse-source-pattern`); a string in it
   is a string literal. Reader forms render as their syntax, so the template
   alone decides what is emitted: `#(…)`, a list or a scalar.

   opts (optional): {:text :column}. When :text, the SOURCE TEXT `template`
   was parsed from, is given, the template renders through
   `pattern-source/emit-source-text` instead: the layout the caller wrote
   (line breaks, literals as written) is kept, and its continuation lines are
   shifted to :column, the 1-based column of the match site. Without :text
   the data renders on one line.

   `bindings` is `{kw string}` — the shape returned by
   `structural-search/match-pattern` (each binding is the source-text of the
   matched subform, not a parsed sexpr; a segment's text holds every form of
   its span). A capture reads its bare name: `?x` and `?&x` both read `:x`.

   Substitution replaces capture SYMBOLS only: `?ab` is never clobbered by a
   shorter `?a`, and capture-like text inside a string is left alone.

   Throws ex-info (`rewrite-source` reports each as a per-site refusal):
   - a capture in the template has no binding (:reason :rewrite/missing-capture);
   - a capture's text holds a positional placeholder (`%`, `%N`, `%&`) that no
     `#()` inside it binds, rendered outside any `#()` and outside a surviving
     source `#()` (`*reader-fn-context?*`) (:reason :rewrite/escaped-placeholder)."
  ([template bindings] (substitute-template template bindings nil))
  ([template bindings {:keys [text column]}]
   (let [opts {:reader-fn?   *reader-fn-context?*
               :capture-text (fn [capture in-reader-fn?]
                               (let [capture-text (get bindings (ss/capture-name capture))]
                                 (when (nil? capture-text)
                                   (throw (ex-info "Missing binding for capture in template"
                                                   {:reason   :rewrite/missing-capture
                                                    :capture  capture
                                                    :template template
                                                    :bindings bindings})))
                                 (when (and (not in-reader-fn?) (free-placeholder? capture-text))
                                   (throw (ex-info (str "Capture " capture " holds the #() placeholder in "
                                                        (pr-str capture-text) " and the template emits it outside any #()")
                                                   {:reason  :rewrite/escaped-placeholder
                                                    :capture capture
                                                    :text    capture-text})))
                                 capture-text))}]
     (if (string? text)
       (ps/emit-source-text text (assoc opts :column column))
       (ps/emit-source-pattern template opts)))))

(defprotocol IReplacementStrategy
  "Turn one structural match into replacement source, or nil to skip it.\n\n   AST traversal depends on this role, not a recipe representation."
  (replacement-text [this match]))

(defrecord TemplateReplacement [template template-text]
  IReplacementStrategy
  (replacement-text [_ match]
    (substitute-template template (:bindings match)
                         {:text template-text :column (:col match)})))

(defrecord RefusedReplacement [refusal]
  IReplacementStrategy
  (replacement-text [_ _match] nil))

(defn strategy-refusal
  "The refusal a strategy carries as a value ({:reason :message}), or nil.
   Only a `RefusedReplacement` carries one; `site-outcome` reports it per site
   instead of rendering anything."
  [strategy]
  (when (instance? RefusedReplacement strategy)
    (:refusal strategy)))

(defrecord CallbackReplacement [rewrite-fn]
  IReplacementStrategy
  (replacement-text [_ match]
    (let [replacement (rewrite-fn match)]
      (when-not (or (nil? replacement) (string? replacement))
        (throw (ex-info "Rewrite callback must return source text or nil"
                        {:type        ::invalid-replacement
                         :replacement replacement
                         :match       match})))
      replacement)))

(defn- replacement-strategy
  "Normalize an edit-script representation to IReplacementStrategy. A STRING
   :to is source text that reached the engine unparsed: it becomes a
   `RefusedReplacement` (:reason :rewrite/string-template), a refusal value
   every site reports, never an exception.

   A data :to may travel with :to-text, the source text the boundary parsed it
   from; the template then renders with the layout that text was written in
   (`substitute-template`)."
  [spec]
  (cond
    (satisfies? IReplacementStrategy (:replacement-strategy spec))
    (:replacement-strategy spec)

    (ifn? (:rewrite-fn spec))
    (->CallbackReplacement (:rewrite-fn spec))

    (string? (:to spec))
    (->RefusedReplacement
     {:reason  :rewrite/string-template
      :message (str "A :to template is pattern DATA; the string " (pr-str (:to spec))
                    " reached the engine unparsed. Parse source text at the boundary"
                    " with pattern-source/parse-source-pattern")})

    (contains? spec :to)
    (->TemplateReplacement (:to spec) (when (string? (:to-text spec)) (:to-text spec)))

    :else nil))

(defn- structural-match
  "Project a zipper match into the stable callback contract."
  [spec zloc match-result]
  (let [[relative-line relative-col] (z/position zloc)
        {:keys [file enclosing-form form-line form-col]} (:match-context spec)
        line (+ (dec (or form-line 1)) relative-line)
        col  (if (= 1 relative-line)
               (+ (dec (or form-col 1)) relative-col)
               relative-col)]
    (cond-> {:line      line
             :col       col
             :match-str (z/string zloc)
             :bindings  (:bindings match-result)}
      file           (assoc :file file)
      enclosing-form (assoc :enclosing-form enclosing-form))))

;; =============================================================================
;; Pure — guard predicates
;; =============================================================================

(defn ns-of-source
  "Extract the namespace name string from a Clojure source string. Nil
   when the source has no `(ns ...)` form or parsing fails. Pure."
  [source-str]
  (when (and (string? source-str) (not (str/blank? source-str)))
    (r/rescue nil (:ns (forms/file-outline source-str)))))

(defn file-passes-guard?
  "True iff the file's namespace satisfies the `guard` map.

   Recognised keys:
     :ns-in     — set of strings; file's ns must be IN this set
     :ns-not-in — set of strings; file's ns must NOT be in this set

   Empty / nil guard returns true. Files with no resolvable ns name
   pass `:ns-not-in` (nothing to exclude) and FAIL `:ns-in` (nothing to
   include)."
  [source-str guard]
  (let [{:keys [ns-in ns-not-in]} guard
        the-ns (ns-of-source source-str)
        ns-in-ok?     (or (empty? ns-in)     (contains? ns-in the-ns))
        ns-not-in-ok? (or (empty? ns-not-in) (not (contains? ns-not-in the-ns)))]
    (and ns-in-ok? ns-not-in-ok?)))

;; =============================================================================
;; Pure — source-level rewrite (pattern-walk + substitute + replace)
;; =============================================================================

(defn skip-set
  "The qns a spec refuses to touch, as a set of strings.

   Callers name them as strings (over the wire) or symbols (from the REPL), so
   both normalize to the same member. Nil or empty means: skip nothing."
  [spec]
  (into #{} (comp (remove nil?) (map str)) (:skip-qns spec)))

(defn skipped-qn?
  "True when `qn` is one the spec was told not to rewrite."
  [spec qn]
  (and (some? qn) (contains? (skip-set spec) (str qn))))

(defn self-referencing?
  "True when substituting `to-form` into the form named `qn` would make that
   form refer to itself.

   This is the shape that turned a new dynamic var into infinite recursion:
   `:to '(*eval-fn* ?code)` applied to the very def of `*eval-fn*`. Compares
   the qualified name and the bare name, since a template is written with the
   name as the reader sees it inside that namespace."
  [qn to-form]
  (boolean
   (when (and (some? qn) (some? to-form))
     (let [qn-str  (str qn)
           slash   (.lastIndexOf qn-str "/")
           bare    (if (neg? slash) qn-str (subs qn-str (inc slash)))
           symbols (atom #{})]
       (walk/postwalk
        (fn [node]
          (when (symbol? node) (swap! symbols conj (str node)))
          node)
        to-form)
       (or (contains? @symbols qn-str) (contains? @symbols bare))))))

(defn form-guard-verdict
  "Whether the form named `qn` may be rewritten under `spec`: :rewrite, :skip,
   or :refuse/self-reference.

   The ONE place a form's eligibility is decided, and it is consulted BEFORE
   the replacement is produced. A guard that only reached the report is the
   defect this family exists to close, where a skipped qn was listed under
   :hits with a replacement count and edited anyway. A third guard of this
   family adds its predicate above and one clause here."
  [spec qn]
  (cond
    (skipped-qn? spec qn)             :skip
    (self-referencing? qn (:to spec)) :refuse/self-reference
    :else                             :rewrite))

(defn replacement-node
  "Parse replacement source as the ONE rewrite-clj node that replaces the
   matched node. The template, not the matched source container, decides its
   syntax: `#(…)` stays a fn literal, a list a list, a scalar a scalar.
   Text holding no form or several (a bare segment capture where one node
   stood) throws ex-info with :reason :rewrite/several-forms."
  [_zloc text]
  (let [forms (->> (z/of-string* text) z/down (iterate z/right) (take-while some?) vec)]
    (if (= 1 (count forms))
      (z/node (first forms))
      (throw (ex-info (str "Replacement must be exactly one form; the template rendered "
                           (count forms) ": " (pr-str text))
                      {:reason :rewrite/several-forms
                       :text   text})))))

(defn- site-outcome
  "The replacement for one match site as a value: {:node n}, {:skip true} when
   the strategy declined, or {:refused {:reason :message :match-str :line :col}}
   when the strategy carries a refusal (`strategy-refusal`, read as data), when
   rendering it threw, or when the rendered node would nest a `#()` inside
   another `#()` (:reason :rewrite/nested-reader-fn, `read-back/nested-reader-fn?`,
   the rule the recipe applicator shares), which no reader accepts."
  [strategy zloc match]
  (let [in-fn?  (read-back/inside-reader-fn? zloc)
        refusal (fn [reason message]
                  {:refused {:reason    reason
                             :message   message
                             :match-str (:match-str match)
                             :line      (:line match)
                             :col       (:col match)}})]
    (if-let [{:keys [reason message]} (strategy-refusal strategy)]
      (refusal reason message)
      (try
        (binding [*reader-fn-context?* in-fn?]
          (if-let [new-text (replacement-text strategy match)]
            (let [new-node (replacement-node zloc new-text)]
              (if (read-back/nested-reader-fn? new-node in-fn?)
                (refusal :rewrite/nested-reader-fn
                         (str "Replacement " (pr-str new-text)
                              " would nest a #() inside another #(), which the reader rejects"))
                {:node new-node}))
            {:skip true}))
        (catch Exception e
          (refusal (or (:reason (ex-data e)) :rewrite/invalid-template)
                   (ex-message e)))))))

(defn rewrite-source
  "Walk source-str via rewrite-clj.zip/postwalk and replace every structural
   match using the normalized replacement strategy.

   Matching is STRICT: a seq pattern matches only a list (or a `#()` form when
   the pattern head is `fn*`), never a vector, so `(foo ?x)` cannot rewrite a
   binding vector `[foo x]`, and never another `#()`: a fn literal is matched
   by an explicit `(?reader-fn …)` pattern only (source `#(…)`).

   Specs may provide either :to (a data template) or :rewrite-fn (a callback
   receiving {:file :line :col :match-str :bindings :enclosing-form}). A
   callback may return nil to skip a match. The rendered replacement replaces
   the matched node as written: the template decides the container.

   A STRING :to is never parsed here (source text is parsed at the boundary):
   it becomes a `RefusedReplacement`, and each of its sites is refused, as a
   value, with :reason :rewrite/string-template.


   Returns {:source new-source-str :replacements N}, plus :refused — a vector
   of {:reason :message :match-str :line :col} — when a site's replacement was
   refused (see `substitute-template`, `replacement-node`); a refused site
   keeps its source and never aborts its siblings. Pure: no IO. Malformed
   source returns unchanged with zero replacements."
  [source-str spec]
  (let [{:keys [pattern]} (:where spec)
        strategy  (replacement-strategy spec)
        counter   (atom 0)
        refusals  (atom [])
        unchanged {:source source-str :replacements 0}
        strict    {:strict-containers? true}]
    (or
     (r/rescue
      unchanged
      (let [root  (z/of-string* source-str {:track-position? true})
            final (if-not strategy
                    root
                    (z/postwalk
                     root
                     (fn [zloc] (some? (ss/match-pattern pattern zloc strict)))
                     (fn [zloc]
                       (let [match-result (ss/match-pattern pattern zloc strict)
                             match        (structural-match spec zloc match-result)
                             {:keys [node refused]} (site-outcome strategy zloc match)]
                         (cond
                           refused (do (swap! refusals conj refused) zloc)
                           node    (do (swap! counter inc) (z/replace zloc node))
                           :else   zloc)))))]
        (cond-> {:source       (z/root-string final)
                 :replacements @counter}
          (seq @refusals) (assoc :refused @refusals))))
     unchanged)))

;; =============================================================================
;; IO — file → CartoPatch
;; =============================================================================

(def ^:private non-rewritable-form-types
  "Outline form types never replaced as one structural unit."
  #{:ns :comment})

(defn- wraps-named-form?
  "True when `form`'s source span encloses an outline entry that NAMES
   something — the descend-wrapper case (`(when guard (defn f …))`), where the
   nested definition is the addressable unit and the wrapper stands aside."
  [forms {:keys [line end-line]}]
  (boolean
   (when (number? line)
     (let [last-line (if (number? end-line) end-line line)]
       (some (fn [{other-name :name other-line :line other-end :end-line}]
               (and (string? other-name)
                    (number? other-line)
                    (number? other-end)
                    (<= line other-line)
                    (<= other-end last-line)))
             forms)))))

(defn- rewritable-form?
  "True when an outline form may be replaced as one structural unit.

   `non-rewritable-form-types` are never eligible. A NAMED form is addressed by
   its qn. A NAMELESS one — a bare `(m/=> subj …)` / `(t/ann subj …)` contract
   spine — is addressed by file position, which requires numeric coordinates and
   a span wrapping no named form."
  [forms {:keys [type name body-str line col] :as form}]
  (and (not (non-rewritable-form-types type))
       (string? body-str)
       (if (string? name)
         true
         (and (number? line)
              (number? col)
              (not (wraps-named-form? forms form))))))

(defn- form-address
  "Project an outline form to its stable patch address and public anchor.

   A form that only REFERS to a name — a contract spine, whatever a registered
   `:reference` grammar names — is addressed by file position like a nameless
   one: the name it carries belongs to the definition it constrains, so a
   name-keyed op would resolve somewhere else or nowhere at all."
  [file file-ns {:keys [type name dispatch line col] :as form}]
  (let [qn (when (and (string? file-ns) (string? name)
                      (forms/definition-form? form))
             (str file-ns "/" name))
        dispatch-id (some-> dispatch str (str/replace #"^:+" ""))]
    (cond
      (and qn (= :defmethod type) (some? dispatch-id))
      {:qn         (target/dispatch-qn qn dispatch-id)
       :patch-args {:qn qn
                    :file file
                    :target (target/dispatch-target
                             {:qn qn :dispatch dispatch-id})}}

      qn
      {:qn qn :patch-args {:qn qn :file file}}

      :else
      {:qn         (str file ":" line ":" col)
       :patch-args {:file file
                    :target (target/file-position-target
                             {:file file :line line :col col})}})))

(defn- ensure-require->op
  "Translate one `:ensure-require` entry to a `:patch/add-require` op.
   Entry shape: `{:ns string :as string-or-nil}` OR a bare ns symbol/string.
   Returns nil for malformed entries — caller drops nils."
  [file entry]
  (cond
    (map? entry)
    (when-let [ns-name (:ns entry)]
      (patch/carto-patch :patch/add-require
                         {:file file
                          :ns   (str ns-name)
                          :as   (when-let [a (:as entry)] (str a))}))

    (symbol? entry)
    (patch/carto-patch :patch/add-require
                       {:file file
                        :ns   (str entry)
                        :as   nil})

    (string? entry)
    (patch/carto-patch :patch/add-require
                       {:file file
                        :ns   entry
                        :as   nil})))

(defn- planned-form
  "Fold one rewritten form into the plan accumulator `acc`: a :hits entry plus
   its replace-form op when `read-back/gate-rewrite` passes the rewrite of
   `original` into `source`, else a :refused entry naming the reader error
   (:reason :rewrite/unreadable), so a rewrite that makes a readable form
   unreadable is never planned."
  [acc qn patch-args original source replacements]
  (let [gated (read-back/gate-rewrite original source)]
    (if (r/err? gated)
      (update acc :refused conj {:qn      qn
                                 :reason  :rewrite/unreadable
                                 :message (str "Rewritten form does not read: " (:message gated))})
      (-> acc
          (update :hits conj {:qn qn :replacements replacements})
          (update (if (:qn patch-args) :named-ops :positional-ops)
                  conj
                  (patch/carto-patch
                   :patch/replace-form
                   (assoc patch-args :new-body source)))))))

(defn rewrite-file->patch
  "Read one file and plan whole-form CartoPatch operations.

   Every outline form is eligible except `non-rewritable-form-types`, and
   except one the spec's per-form guards exclude: a qn in `:skip-qns` is
   SKIPPED, and a rewrite whose `:to` would make the form refer to itself is
   REFUSED. Both verdicts are taken before the replacement is produced, so a
   guarded form can never appear under `:hits`.

   Every rewritten form is read back (`read-back/read-source`, `*read-eval*`
   false) before its op is planned; a form that no longer reads is REFUSED with
   :reason :rewrite/unreadable and a message naming the reader error.

   Nested rewrites fold into the enclosing form before an op is emitted. Thus
   one form always yields at most one replace-form, regardless of match count.
   defmethod forms use dispatch-qualified CodeTargets. A NAMELESS top-level
   form, a bare `(m/=> subj …)` / `(t/ann subj …)` contract spine, is addressed
   by file position, and its op precedes the qn-addressed ops of the same file
   so no earlier edit can shift the line it names.

   Returns {:file :patch :hits [{:qn :replacements}] :ns}, plus `:skipped` and
   `:refused` when a guard fired or a site of a form to rewrite was refused
   (`rewrite-source` :refused, each with its :qn); read failures are isolated
   as an empty patch with :error :read-failed."
  [file spec]
  (or
   (r/rescue
    {:file file :patch patch/empty-patch :hits [] :ns nil :error :read-failed}
    (let [source (slurp file)
          guard  (get-in spec [:where :guard])]
      (if-not (file-passes-guard? source guard)
        {:file file :patch patch/empty-patch :hits [] :ns (ns-of-source source)}
        (let [{:keys [ns forms]} (forms/file-outline source)
              file-ns ns
              {:keys [hits skipped refused positional-ops named-ops]}
              (reduce
               (fn [acc {:keys [body-str line col] :as form}]
                 (if (rewritable-form? forms form)
                   (let [{:keys [qn patch-args]} (form-address file file-ns form)
                         verdict     (form-guard-verdict spec qn)
                         scoped-spec (assoc spec :match-context
                                            {:file           file
                                             :enclosing-form qn
                                             :form-line      line
                                             :form-col       col})
                         ;; One rewrite-source call, whatever the verdict: for
                         ;; :rewrite it produces the edit, for a guarded form it
                         ;; only reports what WOULD have matched, and the source
                         ;; it produced is discarded. Its refused sites count
                         ;; only for a form that would be rewritten.
                         {:keys [source replacements refused]}
                         (rewrite-source body-str scoped-spec)
                         acc (if (and (seq refused) (= :rewrite verdict))
                               (update acc :refused into
                                       (map #(assoc % :qn qn) refused))
                               acc)]
                     (cond
                       (zero? replacements) acc

                       (= :skip verdict)
                       (update acc :skipped conj {:qn qn :would-have-replaced replacements})

                       (= :refuse/self-reference verdict)
                       (update acc :refused conj {:qn qn :reason :rewrite/self-reference})

                       :else
                       (planned-form acc qn patch-args body-str source replacements)))
                   acc))
               {:hits [] :skipped [] :refused [] :positional-ops [] :named-ops []}
               forms)
              ops        (into positional-ops named-ops)
              ensure-ops (when (seq hits)
                           (->> (:ensure-require spec)
                                (keep (partial ensure-require->op file))
                                vec))
              composed (apply patch/concat-patch (concat ops ensure-ops))]
          (cond-> {:file file
                   :patch composed
                   :hits hits
                   :ns file-ns}
            (seq skipped) (assoc :skipped skipped)
            (seq refused) (assoc :refused refused))))))
   {:file file :patch patch/empty-patch :hits [] :ns nil :error :read-failed}))

;; =============================================================================
;; IO — path expansion
;; =============================================================================

(def ^:private clj-exts ext/tracked-source-exts-bare)

(defn- under-root
  "Resolve a possibly-relative `path` against `root`. Blank path -> `root`;
   absolute path (leading '/') -> verbatim; else joined under `root`."
  [root path]
  (cond
    (str/blank? path)           root
    (str/starts-with? path "/") path
    :else                       (str root "/" path)))

(defn- glob-paths
  "Resolve a glob pattern relative to `root` (the scope project dir).

   Implementation: walk all .clj/.cljs/.cljc files under `root`, filter by
   the glob translated to a regex. Supports `*` (single segment) and `**`
   (any depth). A non-glob `:in-file` is treated as a literal path resolved
   under `root`."
  [root glob]
  (if (str/includes? (or glob "") "*")
    (let [pat (-> glob
                  (str/replace #"\." "\\\\.")
                  (str/replace #"\*\*" ".__DOUBLE_STAR__")
                  (str/replace #"\*" "[^/]*")
                  (str/replace "__DOUBLE_STAR__" "*")
                  re-pattern)]
      (->> (fs/expand-path root clj-exts)
           (filter #(re-find pat %))
           vec))
    (vec (fs/expand-path (under-root root glob) clj-exts))))

(defn expand-paths
  "Resolve `:in-file` glob OR `:paths` vec into a seq of absolute file paths
   under `root`, filtering to .clj/.cljs/.cljc only. Relative `:paths`, a
   relative `:in-file`, and the no-selector default resolve against `root`
   (the scope project dir), never the server cwd."
  [root spec]
  (let [{:keys [paths in-file]} (:where spec)]
    (cond
      (seq paths)
      (->> paths
           (mapcat #(fs/expand-path (under-root root %) clj-exts))
           distinct
           vec)

      in-file
      (glob-paths root in-file)

      :else
      (vec (fs/expand-path root clj-exts)))))

(defn- resolve-root
  "On-disk root that path expansion is confined to. Prefers explicit
   `:root`, else derives it from `:scope` via the carto scope resolver
   (walks up to .hive-project.edn), else the server cwd."
  [{:keys [root scope]}]
  (or (when (and (string? root) (not (str/blank? root))) root)
      (cfg/scope->project-dir (cfg/resolve-scope-or-pwd scope))
      (System/getProperty "user.dir")))

(defn plan-edit-script
  "Plan an edit script as immutable CartoPatch data; never writes files.

   This is the Promote/Plan layer shared by the MCP edit-script API and legacy
   find-and-rewrite recipes. `:file-results` keeps every file with a hit or a
   refused site, so the boundary can report both."
  [spec opts]
  (let [files          (expand-paths (resolve-root opts) spec)
        file-results   (mapv #(rewrite-file->patch % spec) files)
        relevant       (filterv (fn [result] (or (seq (:hits result)) (seq (:refused result))))
                                file-results)
        with-hits      (filterv (fn [result] (seq (:hits result))) file-results)
        total          (reduce + 0
                               (map #(reduce + 0 (map :replacements (:hits %)))
                                    with-hits))
        composed-patch (apply patch/concat-patch (map :patch with-hits))]
    {:file-results       (mapv #(dissoc % :patch) relevant)
     :patch              composed-patch
     :total-replacements total
     :files-with-hits    (count with-hits)
     :files-scanned      (count files)}))

;; =============================================================================
;; Public — top-level entry
;; =============================================================================

(def patch-apply-opt-keys
  "Edit-script opts the engine forwards untouched to `apply-patch!` — the
   isomorphism-gate controls a caller needs to declare an intended call-graph
   change or to opt out of the gate entirely."
  [:allowed-new-edges :allowed-missing-requires :verify? :skip-verify?])

(defn patch-apply-opts
  "Options for the transactional apply: `scope` plus every supplied
   `patch-apply-opt-keys` entry of `opts`. Keys absent (or nil) in `opts` stay
   absent, so apply-patch! sees exactly what the caller declared."
  [scope opts]
  (into {:scope scope}
        (filter (fn [[_ v]] (some? v)))
        (select-keys opts patch-apply-opt-keys)))

(defn write-outcome
  "How many of an applied edit script's ops actually WROTE, as a calculation
   over `apply-result`'s `:results`.

   `hive-shape.fs.ops/write-form-file` answers `:unchanged? true` when the
   spliced text came out byte-identical to the file on disk: no spit happened,
   and its contract states that a caller counting writes must not count it.
   Only form-writing ops report the distinction; every other op result counts
   as written.

   Returns {:forms-written n :forms-unchanged n :unchanged [{:qn :file}]}."
  [apply-result]
  (let [results   (->> (:results apply-result)
                       (mapcat (fn [x] (if (sequential? x) x [x])))
                       (filter map?))
        unchanged (filterv :unchanged? results)]
    {:forms-written   (- (count results) (count unchanged))
     :forms-unchanged (count unchanged)
     :unchanged       (mapv #(select-keys % [:qn :file]) unchanged)}))

(defn refused-forms
  "Every per-form refusal the plan collected, across files. Pure over a plan."
  [plan]
  (into []
        (mapcat (fn [file-result]
                  (map #(assoc % :file (:file file-result)) (:refused file-result))))
        (:file-results plan)))

(defn- explain-plan
  "Attach `:explain` to a ZERO-replacement `plan`: the pattern's near-misses
   per scanned file. A plan with hits is returned unchanged."
  [plan spec opts]
  (if (pos? (:total-replacements plan 0))
    plan
    (assoc plan :explain
           (rewrite-explain/explain-files
            (expand-paths (resolve-root opts) spec)
            (get-in spec [:where :pattern])
            (or (:explain-limit opts) 5)))))

(defn apply-edit-script!
  "Plan a declarative edit script, then preview it or apply it transactionally.

   opts: {:scope project-id, :root path, :preview? boolean} plus every key of
   `patch-apply-opt-keys`, forwarded verbatim to `patch-apply/apply-patch!`.
   Preview is read-only and returns the same plan consumed by the applying
   interpreter.

   A plan carrying a per-form REFUSAL is never applied: a `:to` that would make
   a form refer to itself is refused for the whole run, not silently dropped
   for that one form, because the caller asked for a substitution whose meaning
   is not what they wrote. The refusal is a value, `:error :rewrite/refused`
   with the offending qns, not an exception.

   `:total-replacements` is a PLAN-rung number: how many sites the pattern
   matched. On an apply the result additionally carries `:write-outcome`,
   the measured rung — how many of those ops reached the disk. The two
   disagree exactly when a template reproduced the text it replaced.

   With `:explain? true` in opts, a plan of ZERO replacements carries
   `:explain` — per-file near-misses of the pattern
   (`rewrite-explain/explain-files`): same-named heads that missed on arity,
   namespace spelling, or a literal symbol where a `?x` wildcard was meant."
  [spec opts]
  (let [{:keys [scope preview? explain?]} opts
        plan    (cond-> (plan-edit-script spec opts)
                  explain? (explain-plan spec opts))
        refused (refused-forms plan)]
    (log/debug "apply-edit-script!: scanned" (:files-scanned plan) "files,"
               (:files-with-hits plan) "with hits, total"
               (:total-replacements plan) "replacements")
    (cond
      (seq refused)
      (assoc plan :error :rewrite/refused :refused refused)

      preview?
      (assoc plan :preview? true)

      :else
      (let [applied (patch-apply/apply-patch! (:patch plan)
                                              (patch-apply-opts scope opts))]
        (cond-> (assoc plan :apply-result applied)
          (r/ok? applied) (assoc :write-outcome (write-outcome (:ok applied))))))))

;; =============================================================================
;; Contracts. Patterns and templates are Clojure forms; Spec / Plan are open
;; maps named by the keys the engine reads. Pools keep generated templates and
;; sources on the match / no-match / refuse branches.
;; =============================================================================

(def Template
  "A `:to` data template: any form, ?captures marking holes."
  [:any {:gen/elements ['(bar ?x) '(f ?a [?b ?a]) 'plain '[?x ?x] '(g) 42 nil]}])

(def Source
  "Clojure source text."
  [:string {:gen/elements ["(ns a.b) (foo 1) (foo 2)" "(ns a.b)\n(defn f [] (foo [x]))" "(foo 1)" "" "(ns" "(ns c.d) (bar 1)"]}])

(def Spec
  "An edit-script spec (open)."
  [:map
   [:where {:optional true} [:map
                             [:pattern {:optional true} :any]
                             [:paths {:optional true} [:sequential :string]]
                             [:in-file {:optional true} :string]
                             [:guard {:optional true} map?]]]
   [:to {:optional true} :any]
   [:rewrite-fn {:optional true} ifn?]
   [:skip-qns {:optional true} [:maybe [:sequential :any]]]
   [:ensure-require {:optional true} [:sequential :any]]])

(def GenSpec
  "Spec with generators: a fixed pattern over the Source pool, templates drawn from Template."
  [:map
   [:where [:map [:pattern [:any {:gen/elements ['(foo ?x) '(bar _) '(nope)]}]]]]
   [:to Template]
   [:skip-qns {:optional true} [:maybe [:vector [:any {:gen/elements ["a.b/f" 'a.b/g nil]}]]]]])

(def RewriteResult
  "`rewrite-source` answer."
  [:map [:source :string] [:replacements [:int {:min 0}]]
   [:refused {:optional true} [:vector [:map [:reason :keyword]]]]])

(def Plan
  "`plan-edit-script` answer."
  [:map [:file-results [:vector map?]] [:patch :any]
   [:total-replacements [:int {:min 0}]] [:files-with-hits [:int {:min 0}]]
   [:files-scanned [:int {:min 0}]]])

(def NsGuard
  "A file namespace guard."
  [:maybe [:map
           [:ns-in {:optional true} [:maybe [:set [:string {:gen/elements ["a.b" "c.d"]}]]]]
           [:ns-not-in {:optional true} [:maybe [:set [:string {:gen/elements ["a.b" "c.d"]}]]]]]])

(m/=> write-outcome [:=> [:cat [:maybe map?]]
                     [:map [:forms-written [:int {:min 0}]] [:forms-unchanged [:int {:min 0}]] [:unchanged [:vector map?]]]])
(m/=> ns-of-source [:=> [:cat [:maybe :string]] [:maybe :string]])
(m/=> expand-paths [:=> [:cat :string Spec] [:vector :string]])
(m/=> substitute-template [:function
                           ;; bindings are keyword-keyed captures ({:a "x"}), as
                           ;; structural-search answers them
                           [:=> [:cat Template [:map-of [:or :keyword :symbol] :any]] :string]
                           [:=> [:cat Template [:map-of [:or :keyword :symbol] :any] [:maybe map?]] :string]])
(m/=> replacement-node [:=> [:cat :any :string] :any])
(m/=> plan-edit-script [:=> [:cat Spec map?] Plan])
(m/=> rewrite-file->patch [:=> [:cat :string Spec] [:map [:file :string] [:hits [:sequential map?]]]])
(m/=> strategy-refusal [:=> [:cat :any] [:maybe [:map [:reason :keyword] [:message :string]]]])
(m/=> patch-apply-opts [:=> [:cat :any [:maybe map?]] [:map [:scope :any]]])
(m/=> skipped-qn? [:=> [:cat Spec :any] :boolean])
(m/=> form-guard-verdict [:=> [:cat [:or GenSpec Spec] :any] [:enum :rewrite :skip :refuse/self-reference]])
(m/=> apply-edit-script! [:=> [:cat Spec map?] map?])
(m/=> self-referencing? [:=> [:cat :any Template] :boolean])
(m/=> refused-forms [:=> [:cat [:map [:file-results {:optional true} [:sequential map?]]]] [:vector map?]])
(m/=> skip-set [:=> [:cat Spec] [:set :string]])
(m/=> capture-sym? [:=> [:cat :any] :boolean])
(m/=> rewrite-source [:=> [:cat Source GenSpec] RewriteResult])
(m/=> file-passes-guard? [:=> [:cat Source NsGuard] :boolean])
(m/=> collect-captures [:=> [:cat Template] [:vector :symbol]])
