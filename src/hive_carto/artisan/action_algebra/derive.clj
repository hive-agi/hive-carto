;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.derive
  "Action Algebra — homoiconic lowering: COMPUTE a verb's rewrite bodies from
   the territory (the current source text) instead of accepting hand-supplied
   `:proposed` strings.

   The leverage (north-star `20260520202011-4178524b`): Clojure is data, so a
   MECHANICAL, behaviour-preserving refactor is a pure function from
   old-code-as-data to new-code-as-data — no LLM in the loop, the new code is
   COMPUTED, not generated.

   This is the ONE src home for all MECHANICAL homoiconic lowerings — `rename`
   (`derive-rename-lowered`, single-file) and `extract-effect`
   (`extract-effect-bodies`) — so the live `resolve-ctx` boundary, the carto
   recipes, and the fixture harness share one derivation. The test-side
   `action-algebra.homoiconic` ns that originally prototyped derived rename is
   now a thin `derive-ctx` caller over these fns.

   ## extract-effect-to-boundary — the MECHANICAL subset

   A defn body is an implicit `do`: `(defn f [args] e1 e2 .. en)` evaluates
   e1..e(n-1) for side effects (values DISCARDED) and returns en. Extracting
   the effect = hoist the non-tail (value-discarded) statement-position forms
   into a new boundary defn, leaving the source defn with only its tail (the
   pure return).

       (defn charge [amount]            (defn charge [amount]     (defn charge-io [amount]
         (send-payment! amount)    ->     :ok)                      (send-payment! amount))
         :ok)                            ; pure source            ; hoisted boundary

   `:effects` GATES that an extraction is intended + names the boundary-fn
   suffix; it does NOT select WHICH forms — selection is the purely SYNTACTIC
   'non-tail statement position' (the purity-taint detector cannot classify a
   project-local effect fn like `send-payment!`; mem note: effect-of-callee is
   a clojure.core/java known-roots lookup, returns nil for app fns).

   Returns nil — never fabricates — when the form is OUTSIDE the mechanical
   subset, so the caller falls back to the supplied-`:proposed` path honestly:
     - effects empty (no extraction declared)
     - not a single-arity `(defn name [args] ...)` (multi-arity / malformed)
     - arglist has destructuring (not all simple symbols)
     - < 2 body forms (nothing to hoist, or no pure tail left)
     - any non-tail form is not a call `(...)` list
     - a non-tail form reads a local of the source defn that is not a param
       (`free-syms`): the boundary defn would not have it

   The boundary arglist keeps only the params the hoisted forms read.

   Genuinely SEMANTIC cases stay out by construction and keep the supplied
   path: an effect whose RESULT is used (not discarded) and let-bound effects."
  (:require [clojure.string :as str]
            [rewrite-clj.zip :as z]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-shape.parse.meta :as pmeta]
            [hive-carto.artisan.action-algebra.free-syms :as free-syms]
            [malli.core :as m]
            [hive-shape.emit.render :as render]
            [hive-carto.artisan.action-algebra.defn-form :as defn-form]
            [hive-carto.artisan.action-algebra.stage-name :as naming]
            [hive-carto.artisan.action-algebra.zip :as zip]))

(defn- single-arity
  "The arity of `zdefn` when it is a single-arity `(defn name [args] ...)`,
   else nil."
  [zdefn]
  (let [[arity & more] (defn-form/arities zdefn)]
    (when (and arity (nil? more) (= [] (:path arity)))
      arity)))

(defn- body-forms
  "Ordered vec of the body-form zlocs of `arity` (a `defn-form/arities` value)."
  [arity]
  (mapv :loc (:body arity)))

(defn- fn-name
  "The defn's fn-name token text (\"charge\"), with any metadata stripped."
  [zdefn]
  (pmeta/unwrap-meta-name (-> zdefn z/down z/right)))

(defn- drop-non-tail-forms
  "`source` (a single-arity defn string) with every non-tail body form
   removed, keeping head/name/arglist + the final (tail) form. Lossless via
   `z/root-string`; `z/remove` strips one adjacent newline so no double-blank
   gap appears. Re-parses each pass to keep zipper positions clean."
  [source]
  (loop [s source]
    (let [bf (body-forms (single-arity (z/of-string s)))]
      (if (> (count bf) 1)
        (recur (-> (first bf) z/remove z/root-string))
        s))))

(defn- effect-suffix
  "Boundary-fn name suffix from the effect set: sorted, name'd, '-'-joined
   (#{:io} -> \"io\"; #{:io :state} -> \"io-state\")."
  [effects]
  (str/join "-" (map name (sort effects))))

(defn- hoistable-reads
  "The params the `non-tail` forms read, or nil when one of them reads a
   local the boundary defn would not have: a symbol it does not bind itself
   that the source defn binds as a local somewhere (`all-body` is every body
   form). Any other free symbol is a var, as before. nil too when a form does
   not read as data."
  [params non-tail all-body]
  (try
    (let [forms  (mapv z/sexpr non-tail)
          free   (into #{} (mapcat free-syms/free-syms) forms)
          locals (into #{} (mapcat (comp free-syms/bound-syms z/sexpr)) all-body)
          stray  (remove (set params) free)]
      (when-not (some locals stray)
        (into #{} (filter (set params)) free)))
    (catch Throwable _unreadable-form nil)))

(defn- narrowed-arglist
  "Arglist text for the boundary defn: `al`'s own text when every param is
   `used`, else only the used params in source order, each with its own text
   (type hints kept). A rest param keeps its `&` only when it is used."
  [al used]
  (let [items (->> (z/down al) (iterate z/right) (take-while some?)
                   (mapv (fn [zl] [(z/sexpr zl) (z/string zl)])))
        rest? (fn [i] (and (pos? i) (= '& (first (nth items (dec i))))))
        kept  (keep-indexed (fn [i [sym text]]
                              (cond
                                (= '& sym)       nil
                                (not (used sym)) nil
                                (rest? i)        (str "& " text)
                                :else            text))
                            items)]
    (if (= (count kept) (count (remove #(= '& (first %)) items)))
      (z/string al)
      (str "[" (str/join " " kept) "]"))))

(defn extract-effect-bodies
  "PURE. Derive the homoiconic lowering of `extract-effect-to-boundary` for the
   MECHANICAL subset (see ns docstring).

   Input map:
     :source       defn source text (the form being made pure) — REQUIRED
     :effects      non-empty set of effect keywords — REQUIRED (gates intent +
                   names the suffix)
     :boundary-fn  optional explicit boundary fn name (overrides the default
                   `<source-fn-name>-<effect-suffix>`)

   A hoisted form that reads a non-param local of the source defn refuses the
   derivation; the boundary arglist keeps only the params the hoisted forms
   read.

   Returns {:pure-body str :boundary-body str :boundary-fn str} on the
   mechanical subset, else nil (caller falls back to supplied :proposed)."
  [{:keys [source effects boundary-fn]}]
  (when (and (string? source) (not (str/blank? source)) (seq effects))
    (let [zd    (z/of-string source)
          arity (single-arity zd)
          al    (:arglist arity)]
      (when al
        (let [params   (try (z/sexpr al) (catch Throwable _unreadable ::unreadable))
              bf       (body-forms arity)
              non-tail (butlast bf)
              used     (when (and (vector? params)
                                  (every? simple-symbol? params)
                                  (>= (count bf) 2)
                                  (seq non-tail)
                                  (every? #(= :list (z/tag %)) non-tail))
                         (hoistable-reads params non-tail bf))]
          (when used
            (let [bname (or boundary-fn (str (fn-name zd) "-" (effect-suffix effects)))]
              {:pure-body     (drop-non-tail-forms source)
               :boundary-body (str "(defn " bname " " (narrowed-arglist al used) "\n  "
                                   (str/join "\n  " (map z/string non-tail)) ")")
               :boundary-fn   bname})))))))

(def ^:private method-spec-heads
  "Unqualified heads whose list children are method or fn specs, not
   expressions."
  '#{reify proxy deftype defrecord extend-type extend-protocol
     definterface defprotocol})

(defn- method-spec?
  "True when `loc` is, or lies inside, a method spec of a `method-spec-heads`
   form, or is a fn spec in a `letfn` binding vector. A `letfn` fn body is not
   a method spec."
  [loc]
  (let [spec? (fn [l]
                (let [parent (z/up l)]
                  (and parent
                       (or (contains? method-spec-heads (zip/core-head parent))
                           (and (= :vector (z/tag parent))
                                (= 'letfn (some-> (z/up parent) zip/core-head))
                                (= l loc))))))]
    (boolean (some spec? (take-while some? (iterate z/up loc))))))

(defn cut-point-loc
  "Find the descendant at a nonempty vector of zero-based, non-trivia child indices, or nil."
  [root path]
  (when (and (vector? path) (seq path) (every? nat-int? path))
    (reduce (fn [loc idx]
              (or (nth (zip/children loc) idx nil)
                  (reduced nil)))
            root path)))

(def ^:private implicit-do-body-start
  "Index of the first body child of heads whose body is an implicit do."
  '{do 1 let 2 letfn 2 binding 2 with-open 2 when 2 when-not 2 when-let 2
    when-some 2 when-first 2 doseq 2 dotimes 2 locking 2})

(defn body-start
  "Index of the first implicit-do body child of the loc at `parent-path` in
   `root`: a defn arity container's first body form, or an
   `implicit-do-body-start` head's body; nil when its children are no
   implicit-do body."
  [root parent-path]
  (or (some (fn [{:keys [path body]}]
              (when (= path parent-path) (some-> body first :path peek)))
            (defn-form/arities root))
      (some->> (if (seq parent-path) (cut-point-loc root parent-path) root)
               zip/core-head
               (get implicit-do-body-start))))

(defn- cut-members
  "Locs a cut lifts: the loc at `cut-point`, or with `cut-end` every sibling
   from it through child index `cut-end` of the same parent. nil when they do
   not resolve or `cut-end` is not past the cut point's index."
  [root cut-point cut-end]
  (when-let [loc (cut-point-loc root cut-point)]
    (if (nil? cut-end)
      [loc]
      (let [start (peek cut-point)
            parent (pop cut-point)]
        (when (and (nat-int? cut-end) (> cut-end start))
          (let [locs (mapv #(cut-point-loc root (conj parent %)) (range start (inc cut-end)))]
            (when (every? some? locs) locs)))))))

(defn- line-offsets
  "Offset of the first char of each line of `s`."
  [^String s]
  (into [0] (keep-indexed (fn [i c] (when (= \newline c) (inc i)))) s))

(defn- member-span
  "[start end) char offsets in `source` spanning `members` (first to last),
   or nil when a node carries no position or the span does not hold the
   members' own text."
  [source members]
  (let [{:keys [row col]} (meta (z/node (first members)))
        {:keys [end-row end-col]} (meta (z/node (peek members)))
        offs (line-offsets source)]
    (when (and row col end-row end-col (<= end-row (count offs)))
      (let [a (+ (nth offs (dec row)) (dec col))
            b (+ (nth offs (dec end-row)) (dec end-col))
            text (when (<= 0 a b (count source)) (subs source a b))]
        (when (and text
                   (str/starts-with? text (z/string (first members)))
                   (str/ends-with? text (z/string (peek members))))
          [a b])))))

(defn- unsupported-parent?
  "True when a parent of `loc` is quoted, reader or thread syntax, where a
   subform is no standalone expression."
  [loc]
  (some (fn [p]
          (or (#{:fn :quote :syntax-quote :reader-macro} (z/tag p))
              (and (= :list (z/tag p))
                   (#{"->" "->>" "some->" "some->>" "cond->" "cond->>" "doto"}
                    (some-> p z/down z/string)))))
        (take-while some? (iterate z/up (z/up loc)))))

(def ^:private known-binder-heads
  "Heads whose binding vectors free-syms reads as bindings."
  '#{let let* loop loop* when-let if-let when-some if-some when-first binding
     with-open with-redefs dotimes with-local-vars for doseq letfn fn fn* defn defn-})

(defn- vector-syms
  "Every symbol in a binding-vector loc `v`, at any depth."
  [v]
  (into #{} (filter symbol?) (tree-seq coll? seq (z/sexpr v))))

(defn- binder-candidates
  "Symbols an enclosing list `p` with an unknown head may bind: every symbol
   in its vector children, and its third child when that is a bare symbol
   (the `as->` name)."
  [p]
  (let [kids (vec (zip/children p))
        third (get kids 2)]
    (cond-> (into #{} (comp (filter #(= :vector (z/tag %))) (mapcat vector-syms)) kids)
      (and third (symbol? (z/sexpr third))) (conj (z/sexpr third)))))

(defn- unknown-binding?
  "True when the lifted `members` read a symbol that is no local in `scope`
   yet an enclosing list whose head is not in `known-binder-heads` may bind
   (see `binder-candidates`), so it is a local free-syms cannot see."
  [members scope]
  (let [free (remove scope (free-syms/free-syms (cons 'do (map z/sexpr members))))
        hidden (into #{}
                     (comp (filter #(= :list (z/tag %)))
                           (remove #(contains? known-binder-heads (zip/core-head %)))
                           (mapcat binder-candidates))
                     (take-while some? (iterate z/up (z/up (first members)))))]
    (boolean (some hidden free))))

(defn- reader-sensitive?
  "True when a lifted member holds syntax-quote, unquote or a reader
   conditional, whose read form differs from the text it would carry."
  [members]
  (some (fn [m]
          (some #(contains? #{:syntax-quote :unquote :unquote-splicing :reader-macro} (z/tag %))
                (take-while (complement z/end?) (iterate z/next (z/of-node (z/node m))))))
        members))

(defn- member-refusal
  "Refusal for lifting `members` (locs) of `root` at `cut-point`, or nil when
   they form one standalone expression or one run of an implicit-do body."
  [root cut-point members]
  (let [forms (map z/sexpr members)
        range? (next members)]
    (cond
      (reader-sensitive? members)
      {:error :unsupported-cut-point :message "the cut holds syntax-quote, unquote or a reader conditional"}

      (some #(and (seq? %) (= 'recur (first %))) (mapcat #(tree-seq coll? seq %) forms))
      {:error :recur-cut-point :message "selected subform contains recur; its loop or function target cannot be extracted"}

      (and range? (or (not (some-> (body-start root (pop cut-point)) (<= (peek cut-point))))
                      (some #(= :uneval (z/tag %)) members)))
      {:error :unsupported-cut-point :message "a cut range must select contiguous forms of one implicit-do body"}

      (or (and (not range?) (not (seq? (first forms))))
          (some #(and (seq? %) (#{'catch 'finally} (first %))) forms)
          (unsupported-parent? (first members)))
      {:error :unsupported-cut-point :message "cut-point must select a standalone list expression (not binding, quoted, reader or thread syntax)"})))

(defn- symbol-names
  "Name of every symbol occurring anywhere in `form`, qualified ones by their
   unqualified name."
  [form]
  (into #{} (comp (filter symbol?) (map name)) (tree-seq coll? seq form)))

(defn- stage-symbol
  "Result of the stage name: `stage-name` when given and valid, else one
   derived from the lifted `forms` and free of `taken`, the caller's name, the
   locals in `scope` and every symbol in the source defn `whole`. Error
   :invalid-stage-name when no derived or fallback name is free."
  [stage-name forms caller scope taken whole]
  (let [blocked (-> (set taken) (conj caller) (into (map str) scope) (into (symbol-names whole)))]
    (cond
      (nil? stage-name)
      (if-let [nm (naming/pick-name (naming/derive-name forms) (naming/fallback-name caller) blocked)]
        {:ok nm}
        {:error :invalid-stage-name :message "no free stage name; pass :stage-name"})

      (not (and (string? stage-name) (re-matches #"[A-Za-z_][A-Za-z0-9_?!*+<>=.'-]*" stage-name)))
      {:error :invalid-stage-name :message "stage-name must be an unqualified function name"}

      (or (special-symbol? (symbol stage-name)) (= stage-name caller) (contains? scope (symbol stage-name)))
      {:error :invalid-stage-name :message "stage-name conflicts with the caller, a local, or a special form"}

      :else {:ok stage-name})))

(defn- lift
  "The stage that lifts `members` (locs parsed from `source`) as `stage` over
   the locals `scope`: {:stage-name :helper-body :proposed :lifted-lines}, or a
   refusal when a range's source span cannot be located."
  [source members stage scope]
  (let [forms (map z/sexpr members)
        params (->> (free-syms/free-syms (cons 'do forms)) (filter scope) sort vec)
        call (cons (symbol stage) params)
        span (member-span source members)
        text (if span (apply subs source span) (z/string (first members)))]
    (if (and (next members) (nil? span))
      {:error :unsupported-cut-point :message "cut range has no source position"}
      {:ok {:stage-name stage
            :helper-body (render/render-form (list 'defn- (symbol stage) params (render/raw text)))
            :lifted-lines (count (str/split-lines text))
            :proposed (if (next members)
                        (let [[a b] span] (str (subs source 0 a) (pr-str call) (subs source b)))
                        (z/root-string (z/replace (first members) call)))}})))

(defn extract-stage-bodies
  "Derive a private stage and rewritten defn for one cut: the expression at
   `cut-point`, or with `cut-end` the siblings from it through child index
   `cut-end`, which must be a run of one implicit-do body. The stage is named
   `stage-name` when given, else from the lifted forms, avoiding the strings
   in `taken`. Return {:ok {:stage-name :helper-body :proposed :lifted-lines}}
   or {:error :message}."
  [{:keys [source cut-point cut-end stage-name taken]}]
  (try
    (let [root (when (string? source) (z/of-string source))
          members (when (and root (not (z/right root))) (cut-members root cut-point cut-end))]
      (cond
        (not members)
        {:error :invalid-cut-point :message "cut-point does not resolve in the current source"}

        (not (defn-form/defn-loc? root))
        {:error :unsupported-cut-point :message "cut-point must select an expression inside a defn"}

        (some method-spec? members)
        {:error :unsupported-cut-point :message "cut-point is not in an expression position (method or fn spec)"}

        :else
        (or (member-refusal root cut-point members)
            (let [marker (gensym "carto-cut-point-")
                  marked (-> (first members) (z/replace marker) z/root z/of-node z/sexpr)
                  scope (free-syms/locals-at marked marker)
                  stage (when scope
                          (stage-symbol stage-name (map z/sexpr members) (fn-name root) scope taken
                                        (z/sexpr root)))]
              (cond
                (nil? scope) {:error :unsupported-cut-point :message "cut-point is not in an expression position"}
                (unknown-binding? members scope)
                {:error :unsupported-cut-point
                 :message "the cut reads a local bound by a form carto does not know (r/let-ok, as->, a macro); its stage would lose it"}
                (:error stage) stage
                :else (lift source members (:ok stage) scope))))))
    (catch Exception e
      {:error :unreadable-cut-point :message (str "could not read cut-point source: " (ex-message e))})))

(defn extract-stages-bodies
  "Derive one private stage per cut of `cuts` ({:cut-point :cut-end?}) and the
   defn rewritten to call them all. Cuts apply in order, each path addressing
   the source the earlier cuts left; stage names are distinct. `stage-name`
   names a lone cut. Return {:ok {:stages [{:stage-name :helper-body
   :lifted-lines :cut-point :cut-end?}] (application order) :proposed}} or the
   first refusing cut's refusal, with its :cut-point."
  [{:keys [source cuts stage-name]}]
  (if (empty? cuts)
    {:error :invalid-cut-point :message "cuts must be a nonempty vector of cut points"}
    (loop [[cut & more] cuts src source stages []]
      (if-not cut
        {:ok {:stages stages :proposed src}}
        (let [res (extract-stage-bodies {:source src :cut-point (:cut-point cut) :cut-end (:cut-end cut)
                                         :stage-name (when (= 1 (count cuts)) stage-name)
                                         :taken (set (map :stage-name stages))})]
          (if-let [ok (:ok res)]
            (recur more (:proposed ok)
                   (conj stages (merge (dissoc ok :proposed) (select-keys cut [:cut-point :cut-end]))))
            (assoc res :cut-point (:cut-point cut))))))))

;; =============================================================================
;; rename-symbol — single-file derivation
;;
;; The MECHANICAL rename subset: every top-level form in ONE file that
;; references the old short name is rewritten by swapping the symbol token,
;; rendered back losslessly (comments/formatting on untouched code survive).
;; Multi-file / project rename stays the live carto recipe's job
;; (`composites/rename-symbol`, store/KG-backed); this is the pure store-free
;; lowering the fixture harness and a same-file fast-path can share.
;; =============================================================================

(defn rename-sym
  "Render `src` with every occurrence of the symbol token `old` rewritten to
   `new`. Whitespace, comments and untouched forms round-trip byte-exact.
   `z/of-string*` roots at the :forms node so ALL top-level forms are walked."
  [src old new]
  (let [old-sym (symbol old) new-sym (symbol new)]
    (-> (z/of-string* src)
        (z/prewalk
         (fn [zl] (and (= :token (z/tag zl)) (symbol? (z/sexpr zl)) (= (z/sexpr zl) old-sym)))
         (fn [zl] (z/replace zl new-sym)))
        z/root-string)))

(defn top-level-forms
  "Seq of {:head sym :name str :text str} for each top-level list form in
   `src` (def/defn-shaped: head symbol, name = 2nd element)."
  [src]
  (loop [zl (some-> (z/of-string* src) z/down) acc []]
    (if (nil? zl)
      acc
      (let [acc' (if (= :list (z/tag zl))
                   (let [head (-> zl z/down z/sexpr)
                         nm   (when (symbol? head) (-> zl z/down z/right z/sexpr))]
                     (conj acc {:head head
                                :name (when (symbol? nm) (str nm))
                                :text (z/string zl)}))
                   acc)]
        (recur (z/right zl) acc')))))

(defn form-refs?
  "True when `form-text` mentions the symbol `sym` as a token."
  [form-text sym]
  (let [target (symbol sym)]
    (boolean (some #(and (= :token (z/tag %)) (= (z/sexpr %) target))
                   (->> (iterate z/next* (z/of-string* form-text))
                        (take-while #(and % (not (z/end? %)))))))))

(defn split-qn
  "Split a qn (\"ns/name\") into [ns-part short-name] on the LAST '/'."
  [qn]
  (let [i (.lastIndexOf ^String qn "/")]
    [(subs qn 0 i) (subs qn (inc i))]))

(defn derive-rename-lowered
  "Pure. Derive the `:lowered` composite CartoPatch that renames `qn`'s short
   name to `new-name`, computed from `text` (the source of the file owning qn).
   Every top-level form referencing the old short name becomes a replace-form
   whose new body is the rewrite-clj-renamed form. Returns a ctx fragment:

     {:lowered {qn <composite-patch>}
      :file-of {<each affected qn> rel ...}}

   Nameless attached-schema satellites (`(m/=> old …)` / `(s/fdef old …)`) are
   NOT co-renamed here: `top-level-forms` reads their SUBJECT symbol as the form
   :name, so emitting them as qn-keyed replaces would collide with the subject's
   own defn on one qn (SCHEMA-AA-8b). The `:derive` single-file path therefore
   leaves satellites untouched by design — the store-backed `:resolve` composite
   (`recipes.rename/rename-symbol`) is the satellite-co-carrying path, and every
   rename-with-schema golden routes through it."
  [{:keys [text qn new-name rel]}]
  (let [[ns-part old-short] (split-qn qn)
        affected (filter #(and (:name %)
                               (not (#{"=>" "fdef"} (name (:head %))))
                               (form-refs? (:text %) old-short))
                         (top-level-forms text))
        ops      (mapv (fn [{:keys [name text]}]
                         (patch/carto-patch :patch/replace-form
                                            {:qn       (str ns-part "/" name)
                                             :new-body (rename-sym text old-short new-name)}))
                       affected)
        file-of  (into {} (map (fn [{:keys [name]}] [(str ns-part "/" name) rel])) affected)]
    {:lowered {qn (apply patch/concat-patch ops)}
     :file-of file-of}))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private Source
  "defn / file source text. Generates real defns so the zipper paths run."
  [:string {:gen/elements ["(defn f [x] (println x) (inc x))"
                           "(defn g [a b] (swap! st inc) (spit \"f\" a) (+ a b))"
                           "(defn h [x] (let [y x] (println y) y))"
                           "(defn k [x] x)"
                           "(ns a.b)\n(defn f [x] x)\n(defn g [] (f 1))\n(m/=> f [:=> [:cat :int] :int])"]}])

(def ^:private Qn
  "A qualified name \"ns/name\"."
  [:re {:gen/elements ["a.b/f" "a.b/g" "x/y"]} #"^[^/]+/.+$"])

(def ^:private CutPoint
  "A cut-point path: zero-based, non-trivia child indices from the outer form.
   Admits out-of-range and empty paths, which resolve to nothing."
  [:maybe [:vector {:gen/elements [[3] [3 2] [3 1 1] [9] []]} :int]])

(def ^:private StageResult
  "extract-stage-bodies' answer: the derived stage, or a typed refusal."
  [:or
   [:map [:ok [:map [:stage-name :string] [:helper-body :string] [:proposed :string]
               [:lifted-lines pos-int?]]]]
   [:map [:error :keyword] [:message :string]]])

(def ^:private StagesResult
  "extract-stages-bodies' answer: the derived stages, or a typed refusal."
  [:or
   [:map [:ok [:map [:stages [:vector [:map [:stage-name :string] [:helper-body :string]
                                      [:lifted-lines pos-int?] [:cut-point [:vector :int]]]]]
               [:proposed :string]]]]
   [:map [:error :keyword] [:message :string]]])

(def ^:private CutEnd
  "Last sibling index of a range cut; absent for a single-form cut."
  [:maybe [:int {:gen/elements [2 3 4 9]}]])

(m/=> cut-point-loc [:=> [:cat zip/Loc CutPoint] [:maybe zip/Loc]])
(m/=> body-start [:=> [:cat zip/Loc [:vector {:gen/elements [[] [3] [3 2]]} nat-int?]] [:maybe nat-int?]])
(m/=> extract-stage-bodies
      [:=> [:cat [:map [:source {:optional true} [:maybe Source]]
                  [:cut-point {:optional true} CutPoint]
                  [:cut-end {:optional true} CutEnd]
                  [:taken {:optional true} [:maybe [:set :string]]]
                  [:stage-name {:optional true} [:maybe [:string {:gen/elements ["stage" "f" "x" "bad name"]}]]]]]
       StageResult])
(m/=> extract-stages-bodies
      [:=> [:cat [:map [:source {:optional true} [:maybe Source]]
                  [:cuts [:vector [:map [:cut-point CutPoint] [:cut-end {:optional true} CutEnd]]]]
                  [:stage-name {:optional true} [:maybe :string]]]]
       StagesResult])
(m/=> extract-effect-bodies
      [:=> [:cat [:map [:source {:optional true} [:maybe Source]]
                  [:effects {:optional true} [:maybe [:set {:gen/elements [#{:io} #{:state :io}]} :keyword]]]
                  [:boundary-fn {:optional true} [:maybe :string]]]]
       [:maybe [:map [:pure-body :string] [:boundary-body :string] [:boundary-fn :string]]]])
(m/=> rename-sym [:=> [:cat Source [:string {:gen/elements ["f" "x" "g"]}]
                        [:string {:gen/elements ["renamed" "z"]}]] :string])
(m/=> top-level-forms [:=> [:cat Source]
                       [:vector [:map [:head :any] [:name [:maybe :string]] [:text :string]]]])
(m/=> form-refs? [:=> [:cat Source [:string {:gen/elements ["f" "x" "nope"]}]] :boolean])
(m/=> split-qn [:=> [:cat Qn] [:tuple :string :string]])
(m/=> derive-rename-lowered
      [:=> [:cat [:map [:text Source] [:qn Qn] [:new-name [:string {:gen/elements ["renamed" "z"]}]]
                  [:rel {:optional true} [:maybe :string]]]]
       [:map [:lowered [:map-of :string :map]] [:file-of [:map-of :string [:maybe :string]]]]])
