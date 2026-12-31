;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.rewrites
  "Rewrite-strategy registry: :hive.formula.rewrite/* keyword -> the pure
   behaviour that redirects EXISTING forms onto a formula's generated code.
   The keyword indirection keeps EDN formulas zero-eval, exactly as
   `formulas.edges` does for allowed-new-edges.

   A strategy is DATA — a map of pure fns:

     :enrich  (fn [{:keys [bindings facts]}] -> r/ok bindings | r/err)
              OPTIONAL. Runs ONCE before rendering. May add render-only
              bindings harvested from the rewrite targets' source.
     :rewrite (fn [{:keys [rewrite form names ns-by-role port-ns bindings]}]
                -> r/ok {:ops [...] :edges [{:from-ns :to-ns}]} | r/err)
              REQUIRED. Runs per `:rewrites` entry; `form` is the target's
              carto fact, already resolved by the planner; `ns-by-role` maps
              each blueprint row's `:role` to its planned namespace.

   `formulas.plan` owns the LOOP (resolve each target, fold, short-circuit on
   the first refusal); a strategy owns what a rewrite PRODUCES. A new brownfield
   shape is a new registered strategy plus `:rewrite-fn` on the formula entry —
   never an edit to `plan`.

   Ships three strategies. The first two address generated code through an
   aliased require; the third generates nothing and edits the target in place:
     :hive.formula.rewrite/delegate-to-multi    — harvest the target's
       case-ladder into per-variant defmethod bodies, then rewrite the target
       to delegate onto the generated open multi.
     :hive.formula.rewrite/delegate-to-boundary — hoist the target's body into
       the generated boundary ns, then rewrite the target to delegate onto it
       with every argument passed through.
     :hive.formula.rewrite/narrow-visibility    — flip a public def to
       private, leaving everything but the visibility token byte-identical."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-dsl.result :as r :refer [rescue]]
            [hive-carto.cartography.formulas.schema]
            [rewrite-clj.node :as rnode]
            [rewrite-clj.zip :as z]
            [hive-shape.parse.meta :as pmeta]
            [hive-shape.parse.tokens :as ptokens]
            [rewrite-clj.parser :as rparser]))

(def ^:private result-of
  "Result shape for m/=> contracts (registry-free)."
  [:or [:map [:ok :any]] [:map [:error :qualified-keyword]]])

;; =============================================================================
;; Registry (OCP/DIP seam)
;; =============================================================================

(defonce rewrite-strategies
  (atom {}))

(defn register!
  "Register rewrite strategy `strategy` under keyword `k`. Returns `k`."
  [k strategy]
  (swap! rewrite-strategies assoc k strategy)
  k)

(defn unregister!
  "Drop the strategy registered under `k`. Returns `k`. The symmetric half of
   `register!` — a test that injects a stub strategy removes it again rather
   than leaving the shared registry mutated."
  [k]
  (swap! rewrite-strategies dissoc k)
  k)

(defn known?
  "True iff `k` has a registered rewrite strategy."
  [k]
  (contains? @rewrite-strategies k))

(m/=> known? [:=> [:cat :any] :boolean])

(defn strategy
  "Registered strategy map for `k` | nil."
  [k]
  (get @rewrite-strategies k))

(defn enrich-for
  "Run `k`'s :enrich against ctx {:bindings :facts}. A strategy with no
   :enrich passes the bindings through unchanged.
   r/ok bindings | r/err :formula/unknown-rewrite-fn | strategy error."
  [k {:keys [bindings] :as ctx}]
  (if-let [s (strategy k)]
    (if-let [f (:enrich s)]
      (f ctx)
      (r/ok bindings))
    (r/err :formula/unknown-rewrite-fn {:rewrite-fn k})))

(defn rewrite-for
  "Run `k`'s :rewrite against ctx {:rewrite :form :names :port-ns :bindings}.
   r/ok {:ops :edges} | r/err :formula/unknown-rewrite-fn | strategy error."
  [k ctx]
  (if-let [f (:rewrite (strategy k))]
    (f ctx)
    (r/err :formula/unknown-rewrite-fn {:rewrite-fn k})))

;; =============================================================================
;; qn / source helpers (pure)
;; =============================================================================

(defn- qn-ns   [qn] (subs qn 0 (str/last-index-of qn "/")))
(defn- qn-name [qn] (subs qn (inc (str/last-index-of qn "/"))))

(defn private-defn?
  "True when defn `source` is private, by head syntax (`defn-`) or by
   metadata on the defn's NAME (`^:private`, `^{:private true}`, stacked,
   legacy `#^:private`). Unparsable source reads as public."
  [source]
  (boolean
   (rescue nil
     (when-let [head (some-> source z/of-string z/down)]
       (or (= 'defn- (ptokens/safe-sexpr head))
           (pmeta/private-name? (z/right head)))))))

;; =============================================================================
;; delegate-to-multi strategy
;; =============================================================================

(defn delegating-defn-source
  "Source of `form-name` rewritten to a one-line delegation
   `(alias/target call-args...)`, preserving the original defn visibility.
   `doc` is the replacement docstring."
  [form-name args doc alias target call-args private?]
  (str "(defn" (when private? "-") " " form-name "\n"
       "  \"" doc "\"\n"
       "  [" (str/join " " args) "]\n"
       "  (" alias "/" target
       (when (seq call-args) (str " " (str/join " " call-args)))
       "))"))

(m/=> delegating-defn-source
  [:=> [:cat :string [:vector :symbol] :string :string :string
        [:sequential :any] :boolean]
   :string])

(defn delegate-source
  "Source of `form-name` rewritten to delegate to the open multi,
   preserving the original defn visibility."
  [form-name args subject multi-name private?]
  (delegating-defn-source form-name args "Delegates to the open multi."
                          "multi" multi-name [subject] private?))

(m/=> delegate-source
  [:=> [:cat :string [:vector :symbol] :symbol :string :boolean] :string])

(defn harvest-ladder
  "Extract the (case (dispatch-key arg) ...) ladder from defn `source`.
   :private? is true for `defn-` syntax OR `^:private` name metadata.
   r/ok {:private? boolean :bodies {const source-str} :default source-str|nil}
   | r/err :formula/no-ladder."
  [source dispatch-key]
  (let [private? (private-defn? source)
        case-loc (loop [loc (z/of-string source)]
                   (cond
                     (or (nil? loc) (z/end? loc)) nil

                     (and (= :list (z/tag loc))
                          (let [head (z/down loc)]
                            (and head
                                 (= 'case (z/sexpr head))
                                 (let [disp (z/right head)]
                                   (and disp
                                        (seq? (z/sexpr disp))
                                        (= dispatch-key
                                           (first (z/sexpr disp))))))))
                     loc

                     :else (recur (z/next loc))))]
    (if (nil? case-loc)
      (r/err :formula/no-ladder {:dispatch-key dispatch-key})
      (let [branch-locs (->> (z/down case-loc)
                             z/right z/right
                             (iterate z/right)
                             (take-while some?))
            default-loc (when (odd? (count branch-locs)) (last branch-locs))
            pairs (partition 2 branch-locs)]
        (r/ok {:private? private?
               :bodies (into {}
                             (map (fn [[k v]] [(z/sexpr k) (z/string v)]))
                             pairs)
               :default (some-> default-loc z/string)})))))

(defn- variant-bodies
  "Per declared variant: its harvested branch source, else the ladder's
   default branch, else no entry (renders a throwing stub)."
  [harvest variants]
  (into {}
        (keep (fn [{:keys [key]}]
                (when-let [body (or (get (:bodies harvest) key)
                                    (:default harvest))]
                  [key body])))
        variants))

(defn- enrich-from-ladder
  "Harvest the FIRST rewrite target's case ladder into render-only bindings
   (:variant-bodies, :default-body, :harvest-arg, :harvest-requires) plus the
   audit-only record of what the ladder ITSELF answered (:harvest-variant-keys,
   :harvest-default?). No rewrites -> bindings unchanged. r/ok bindings |
   r/err :formula/unknown-qn | :formula/missing-args | :formula/no-ladder.

   `:default-body` is the ladder's own default branch. Carrying it is what
   keeps the conversion behaviour-preserving on the dispatch values the ladder
   already answered: without it an unanticipated value stops falling through to
   the ladder's fallback and starts returning an error instead.

   `:harvest-variant-keys` is the ladder's OWN branch key set, before
   `variant-bodies` filters it down to the declared variants. The two differ
   exactly when a branch was declared away, which is what
   `:hive.formula.law/preserves-total-domain` exists to catch."
  [{:keys [bindings facts]}]
  (let [qn (:qn (first (:rewrites bindings)))]
    (if (nil? qn)
      (r/ok bindings)
      (let [form (get-in facts [:forms qn])]
        (cond
          (nil? form)           (r/err :formula/unknown-qn {:qn qn})
          (empty? (:args form)) (r/err :formula/missing-args {:qn qn})
          :else
          (r/map-ok
           (harvest-ladder (:source form) (:dispatch-key bindings))
           (fn [harvest]
             (cond-> (assoc bindings
                            :variant-bodies       (variant-bodies harvest (:variants bindings))
                            :harvest-arg          (first (:args form))
                            :harvest-requires     (vec (:requires form))
                            :harvest-variant-keys (vec (sort (keys (:bodies harvest))))
                            :harvest-variant-bodies (:bodies harvest)
                            :harvest-default?     (some? (:default harvest)))
               (:default harvest) (assoc :default-body (:default harvest))))))))))

(defn- delegate-rewrite
  "Redirect one existing defn onto the generated open multi: require the port
   under the `multi` alias and replace the body with a delegation, preserving
   visibility. r/ok {:ops :edges} | r/err :formula/no-port-row |
   :formula/missing-args."
  [{:keys [rewrite form names port-ns]}]
  (let [{:keys [qn subject-arg]} rewrite]
    (cond
      (nil? port-ns)        (r/err :formula/no-port-row {:qn qn})
      (empty? (:args form)) (r/err :formula/missing-args {:qn qn})
      :else
      (let [args     (vec (:args form))
            subject  (or subject-arg (first args))
            private? (private-defn? (:source form))]
        (r/ok {:ops   [{:op :add-require :file (:file form)
                        :ns port-ns :as "multi"}
                       {:op :rewrite-form :qn qn :file (:file form)
                        :source (delegate-source (qn-name qn) args subject
                                                 (:multi-name names) private?)}]
               :edges [{:from-ns (qn-ns qn) :to-ns port-ns}]})))))

(m/=> delegate-rewrite [:=> [:cat :map] result-of])

;; =============================================================================
;; delegate-to-boundary strategy
;; =============================================================================

(defn harvest-body
  "Extract a SINGLE-ARITY defn's arg vector and body from `source`.
   r/ok {:private? boolean :args [string] :body source-str}
   | r/err :formula/unparsable-target | :formula/multi-arity-unsupported
   | :formula/destructured-args."
  [source]
  (or (rescue nil
        (let [head (some-> source z/of-string z/down)
              nm   (some-> head z/right)
              tail (when nm
                     (->> (iterate z/right (z/right nm))
                          (take-while some?)))
              tail (->> tail
                        (drop-while #(string? (ptokens/safe-sexpr %)))
                        (drop-while #(map? (ptokens/safe-sexpr %))))
              argv (first tail)]
          (cond
            (nil? argv)
            (r/err :formula/unparsable-target {})

            (not= :vector (z/tag argv))
            (r/err :formula/multi-arity-unsupported {})

            (not (every? simple-symbol? (z/sexpr argv)))
            (r/err :formula/destructured-args
                   {:args (mapv str (z/sexpr argv))})

            (empty? (rest tail))
            (r/err :formula/unparsable-target {})

            :else
            (r/ok {:private? (private-defn? source)
                   :args     (mapv str (z/sexpr argv))
                   :body     (str/join "\n" (map z/string (rest tail)))}))))
      (r/err :formula/unparsable-target {})))

(defn- enrich-from-effects
  "Harvest the FIRST rewrite target's arg vector and body into render-only
   bindings (:harvest-args, :boundary-body, :harvest-requires). No rewrites ->
   bindings unchanged. r/ok bindings | r/err :formula/unknown-qn |
   :formula/unparsable-target | :formula/multi-arity-unsupported
   | :formula/destructured-args."
  [{:keys [bindings facts]}]
  (let [qn (:qn (first (:rewrites bindings)))]
    (if (nil? qn)
      (r/ok bindings)
      (let [form (get-in facts [:forms qn])]
        (if (nil? form)
          (r/err :formula/unknown-qn {:qn qn})
          (r/map-ok
           (harvest-body (:source form))
           (fn [harvest]
             (assoc bindings
                    :harvest-args     (:args harvest)
                    :boundary-body    (:body harvest)
                    :harvest-requires (vec (:requires form))))))))))

(defn- boundary-rewrite
  "Redirect one existing defn onto the generated boundary fn: require the
   boundary ns under the `boundary` alias and replace the body with a
   delegation passing every argument through, preserving visibility.
   r/ok {:ops :edges} | r/err :formula/no-boundary-row |
   :formula/missing-args."
  [{:keys [rewrite form names ns-by-role]}]
  (let [qn          (:qn rewrite)
        boundary-ns (:boundary ns-by-role)]
    (cond
      (nil? boundary-ns)    (r/err :formula/no-boundary-row {:qn qn})
      (empty? (:args form)) (r/err :formula/missing-args {:qn qn})
      :else
      (let [args     (vec (:args form))
            private? (private-defn? (:source form))]
        (r/ok {:ops   [{:op :add-require :file (:file form)
                        :ns boundary-ns :as "boundary"}
                       {:op :rewrite-form :qn qn :file (:file form)
                        :source (delegating-defn-source
                                 (qn-name qn) args "Delegates to the boundary."
                                 "boundary" (:fn-name names) args private?)}]
               :edges [{:from-ns (qn-ns qn) :to-ns boundary-ns}]})))))

(m/=> boundary-rewrite [:=> [:cat :map] result-of])

(defn privatize-source
  "Public `defn`/`def` `source` rewritten private: `defn` -> `defn-`,
   `def` -> `def ^:private`. Only the visibility token moves; docstring,
   metadata, arglist and body are left byte-identical.
   r/ok source-str | r/err :formula/already-private
   | :formula/unsupported-def-form."
  [source]
  (or (rescue nil
        (if (private-defn? source)
          (r/err :formula/already-private {})
          (let [head (some-> source z/of-string z/down)
                sym  (some-> head ptokens/safe-sexpr)
                nm   (some-> head z/right)]
            (cond
              (= 'defn sym)
              (r/ok (z/root-string (z/replace head 'defn-)))

              (and (= 'def sym) (some? nm))
              (r/ok (z/root-string
                     (z/replace nm (rnode/meta-node (rnode/keyword-node :private)
                                                    (z/node nm)))))

              :else
              (r/err :formula/unsupported-def-form {:head (str sym)})))))
      (r/err :formula/unsupported-def-form {})))

(m/=> privatize-source [:=> [:cat :string] result-of])

(defn- narrow-visibility-rewrite
  "Flip one public def to private in place. Generates nothing and declares no
   edge — narrowing visibility cannot introduce a dependency.
   r/ok {:ops :edges} | r/err :formula/already-private
   | :formula/unsupported-def-form."
  [{:keys [rewrite form]}]
  (let [qn (:qn rewrite)]
    (r/map-ok
     (privatize-source (str (:source form)))
     (fn [src]
       {:ops   [{:op :rewrite-form :qn qn :file (:file form) :source src}]
        :edges []}))))

(m/=> narrow-visibility-rewrite [:=> [:cat :map] result-of])

(defn grow-schema-arity
  "Malli function-schema `schema-text` with `n` `:any` placeholders appended to
   its `[:cat …]` argument list. Everything else — the head alias, the subject,
   the return schema, the existing arg schemas, properties and formatting — is
   left byte-identical. A properties map on the `:=>` is skipped, since
   `[:=> props [:cat …] ret]` is as legal as `[:=> [:cat …] ret]`.
   r/ok source-str | r/err :formula/schema-shrink-unsupported
   | :formula/unsupported-schema-shape."
  [schema-text n]
  (or (rescue nil
        (if-not (pos? n)
          (r/err :formula/schema-shrink-unsupported {:delta n})
          (let [fn-schema (some-> schema-text z/of-string z/down z/right z/right)
                after-=>  (when (and fn-schema
                                     (= :vector (z/tag fn-schema))
                                     (= :=> (ptokens/safe-sexpr (z/down fn-schema))))
                            (z/right (z/down fn-schema)))
                cat-loc   (if (and after-=> (= :map (z/tag after-=>)))
                            (z/right after-=>)
                            after-=>)]
            (if-not (and cat-loc
                         (= :vector (z/tag cat-loc))
                         (= :cat (ptokens/safe-sexpr (z/down cat-loc))))
              (r/err :formula/unsupported-schema-shape {})
              (r/ok (z/root-string
                     (reduce (fn [loc _] (z/insert-right loc :any))
                             (z/rightmost (z/down cat-loc))
                             (range n))))))))
      (r/err :formula/unsupported-schema-shape {})))

(m/=> grow-schema-arity [:=> [:cat :string :int] result-of])

(defn- repair-schema-arity-rewrite
  "Grow one drifted malli satellite in place. The op is POSITION-addressed —
   an `(m/=> subj …)` form has no qn, so `:qn` rides along as the anchor and
   `:at` carries the satellite's own line/col. Generates nothing and declares
   no edge: widening an argument list cannot introduce a dependency.

   Refuses when the subject's real arglist disagrees with the row's
   `:defn-arity`, which is what a stale detector row looks like.
   r/ok {:ops :edges} | r/err :formula/stale-arity
   | :formula/schema-shrink-unsupported | :formula/unsupported-schema-shape."
  [{:keys [rewrite form]}]
  (let [{:keys [qn schema-text schema-line schema-col schema-arity defn-arity]} rewrite
        observed (count (:args form))]
    (if (and (seq (:args form)) (not= observed defn-arity))
      (r/err :formula/stale-arity {:qn qn :row defn-arity :observed observed})
      (r/map-ok
       (grow-schema-arity (str schema-text) (- defn-arity schema-arity))
       (fn [src]
         {:ops   [{:op     :rewrite-form
                   :qn     qn
                   :file   (:file form)
                   :source src
                   :at     {:line schema-line :col schema-col}}]
          :edges []})))))

(m/=> repair-schema-arity-rewrite [:=> [:cat :map] result-of])

(defn stub-method-source
  "Source of one not-implemented protocol method: the declared `arglist`
   verbatim, a body that throws `ex-info` naming the method and protocol."
  [method-name protocol-name arglist]
  (str "(" method-name " " arglist "\n"
       "  (throw (ex-info \"not-implemented\"\n"
       "                  {:method \"" method-name "\"\n"
       "                   :protocol \"" protocol-name "\"})))"))

(m/=> stub-method-source [:=> [:cat :string :string :string] :string])

(defn- protocol-marker-loc
  "The child of impl-form `zloc` that names `protocol-name` — a bare symbol
   whose short name matches, so an aliased or fully-qualified marker still
   resolves. nil when the impl form does not list that protocol."
  [zloc protocol-name]
  (->> (iterate z/right (z/down zloc))
       (take-while some?)
       (some (fn [loc]
               (let [v (ptokens/safe-sexpr loc)]
                 (when (and (= :token (z/tag loc))
                            (symbol? v)
                            (= protocol-name (name v)))
                   loc))))))

(defn insert-protocol-methods
  "Impl `source` with a throwing stub appended for every entry of
   `missing-signatures` ({method-name [arglist-source …]}), spliced into the
   section that follows `protocol-name`'s marker symbol rather than at the end
   of the form — an impl may list several protocols, and a method appended
   after the wrong marker belongs to the wrong one.

   Existing methods, fields, metadata and formatting are untouched; each stub
   starts on its own line.
   r/ok source-str | r/err :formula/protocol-marker-not-found
   | :formula/no-missing-signatures | :formula/unparsable-target."
  [source protocol-name missing-signatures]
  (or (rescue nil
        (let [stubs (for [[m arglists] (sort-by key missing-signatures)
                          a            arglists]
                      (stub-method-source m protocol-name a))]
          (if (empty? stubs)
            (r/err :formula/no-missing-signatures {:protocol protocol-name})
            (let [zloc   (z/of-string source)
                  marker (protocol-marker-loc zloc protocol-name)]
              (if (nil? marker)
                (r/err :formula/protocol-marker-not-found {:protocol protocol-name})
                (let [tail    (->> (iterate z/right (z/right marker))
                                   (take-while some?)
                                   (take-while #(= :list (z/tag %))))
                      anchor  (or (last tail) marker)
                      planted (reduce (fn [loc s]
                                        (-> loc
                                            (z/insert-right* (rparser/parse-string s))
                                            (z/insert-right* (rnode/newlines 1))
                                            z/right))
                                      anchor
                                      stubs)]
                  (r/ok (z/root-string planted))))))))
      (r/err :formula/unparsable-target {})))

(m/=> insert-protocol-methods [:=> [:cat :string :string :map] result-of])

(defn- implement-protocol-methods-rewrite
  "Splice a throwing stub per unimplemented method into one existing impl
   form. Generates nothing and declares no edge — the impl already depends on
   the protocol it fails to satisfy.
   r/ok {:ops :edges} | r/err :formula/protocol-marker-not-found
   | :formula/no-missing-signatures | :formula/unparsable-target."
  [{:keys [rewrite form]}]
  (let [{:keys [qn protocol-qn missing-signatures]} rewrite]
    (r/map-ok
     (insert-protocol-methods (str (:source form))
                              (qn-name protocol-qn)
                              missing-signatures)
     (fn [src]
       {:ops   [{:op :rewrite-form :qn qn :file (:file form) :source src}]
        :edges []}))))

(m/=> implement-protocol-methods-rewrite [:=> [:cat :map] result-of])

(defn- remove-dead-form-rewrite
  "Delete one unreachable private def. The ONLY destructive strategy, so it
   re-reads the target before emitting: the head symbol in the file must match
   the row's `:form-type`, and the form must still be private. Either
   disagreement is what a stale index looks like, and a stale index must never
   drive a deletion.

   Generates nothing and declares no edge.
   r/ok {:ops :edges} | r/err :formula/stale-form-type
   | :formula/target-not-private | :formula/unparsable-target."
  [{:keys [rewrite form]}]
  (let [{:keys [qn form-type]} rewrite
        source (str (:source form))
        head   (rescue nil (some-> source z/of-string z/down ptokens/safe-sexpr))]
    (cond
      (nil? head)
      (r/err :formula/unparsable-target {:qn qn})

      (not= (str head) (str form-type))
      (r/err :formula/stale-form-type {:qn qn :row form-type :observed (str head)})

      (not (private-defn? source))
      (r/err :formula/target-not-private {:qn qn})

      :else
      (r/ok {:ops   [{:op :delete-form :qn qn :file (:file form)}]
             :edges []}))))

(m/=> remove-dead-form-rewrite [:=> [:cat :map] result-of])

(defn- remove-orphaned-schema-rewrite
  "Delete one dangling function-schema satellite. POSITION-addressed — the
   form has no qn, so `:qn` is the (unresolvable) subject it names.

   Destructive, so it re-reads the target before emitting: the head must
   still be the declared `=>`/`fdef` and the subject symbol must still be the
   one the row reports. Either disagreement means the file moved under the
   index, and a stale index must never drive a deletion.
   r/ok {:ops :edges} | r/err :formula/not-a-schema-form
   | :formula/stale-schema-subject | :formula/unparsable-target."
  [{:keys [rewrite form]}]
  (let [{:keys [qn subject schema-head schema-line schema-col]} rewrite
        head-loc (rescue nil (some-> (str (:source form)) z/of-string z/down))
        head     (some-> head-loc ptokens/safe-sexpr)
        subj     (some-> head-loc z/right ptokens/safe-sexpr)]
    (cond
      (not (symbol? head))
      (r/err :formula/unparsable-target {:qn qn})

      (not= (str schema-head) (name head))
      (r/err :formula/not-a-schema-form {:qn qn :observed (str head)})

      (not= (str subject) (str subj))
      (r/err :formula/stale-schema-subject
             {:qn qn :row subject :observed (str subj)})

      :else
      (r/ok {:ops   [{:op   :delete-form
                      :qn   qn
                      :file (:file form)
                      :at   {:line schema-line :col schema-col}}]
             :edges []}))))

(m/=> remove-orphaned-schema-rewrite [:=> [:cat :map] result-of])

(defn- token-locs
  "Every zipper loc in `source` that is a bare token reading as `sym`."
  [source sym]
  (loop [loc (z/of-string source) acc []]
    (if (or (nil? loc) (z/end? loc))
      acc
      (recur (z/next loc)
             (if (and (= :token (z/tag loc)) (= sym (ptokens/safe-sexpr loc)))
               (conj acc loc)
               acc)))))

(defn- call-site-locs
  "Every zipper loc in `source` that is a list whose HEAD reads as `sym`."
  [source sym]
  (loop [loc (z/of-string source) acc []]
    (if (or (nil? loc) (z/end? loc))
      acc
      (recur (z/next loc)
             (if (and (= :list (z/tag loc))
                      (= sym (some-> loc z/down ptokens/safe-sexpr)))
               (conj acc loc)
               acc)))))

(defn inlined-form-source
  "The source that replaces one `(callee arg-exprs…)` call: the callee's `body`
   with its arglist bound to the call's argument expressions.

   A nullary callee has nothing to bind, so it inlines to its body alone —
   wrapped in `do` when the body is more than one form, since a call site is
   ONE expression."
  [arg-names arg-exprs body]
  (if (seq arg-names)
    (str "(let [" (str/join "\n      "
                            (map (fn [n e] (str n " " e)) arg-names arg-exprs))
         "]\n  " body ")")
    (let [forms (rescue 2 (count (remove rnode/whitespace-or-comment?
                                         (rnode/children
                                          (rparser/parse-string-all body)))))]
      (if (= 1 forms) body (str "(do " body ")")))))

(m/=> inlined-form-source
  [:=> [:cat [:sequential :string] [:sequential :string] :string] :string])

(defn inline-into-source
  "Caller `source` with EVERY `(callee-name …)` call replaced by the callee's
   `body`, its `arg-names` bound to that call's argument expressions.

   Refuses rather than guesses:
   - the callee appearing anywhere that is not a call head means it is used as
     a VALUE, and deleting it would break that use
   - a call whose argument count differs from the arglist is not this callee
   r/ok source-str | r/err :formula/callee-used-as-value
   | :formula/no-call-site | :formula/call-arity-mismatch
   | :formula/unparsable-target."
  [source callee-name arg-names body]
  (or (rescue nil
        (let [sym    (symbol callee-name)
              tokens (count (token-locs source sym))
              sites  (call-site-locs source sym)]
          (cond
            (not= tokens (count sites))
            (r/err :formula/callee-used-as-value
                   {:callee callee-name :tokens tokens :calls (count sites)})

            (zero? (count sites))
            (r/err :formula/no-call-site {:callee callee-name})

            (some (fn [loc]
                    (not= (count arg-names)
                          (count (take-while some?
                                             (iterate z/right (z/right (z/down loc)))))))
                  sites)
            (r/err :formula/call-arity-mismatch
                   {:callee callee-name :arity (count arg-names)})

            :else
            (loop [src source, remaining (count sites)]
              (if (zero? remaining)
                (r/ok src)
                (let [loc (first (call-site-locs src sym))]
                  (if (nil? loc)
                    (r/ok src)
                    (let [exprs (->> (iterate z/right (z/right (z/down loc)))
                                     (take-while some?)
                                     (mapv z/string))]
                      (recur (z/root-string
                              (z/replace loc (rparser/parse-string
                                              (inlined-form-source arg-names exprs body))))
                             (dec remaining))))))))))
      (r/err :formula/unparsable-target {})))

(m/=> inline-into-source
  [:=> [:cat :string :string [:sequential :string] :string] result-of])

(defn- inline-into-caller-rewrite
  "Fold a single-caller private fn into its one caller and delete it. TWO ops
   over TWO forms, which is why the smell carries the caller under
   `:related-qns`: the rewrite target is the CALLER, the callee rides in the
   rewrite entry.

   Refuses a RECURSIVE callee — inlining a fn into itself does not terminate —
   and defers every other refusal to `harvest-body` / `inline-into-source`.
   r/ok {:ops :edges} | r/err :formula/recursive-callee | harvest or inline
   error."
  [{:keys [rewrite form]}]
  (let [{:keys [qn callee-qn callee-name callee-source callee-file]} rewrite]
    (r/bind
     (harvest-body (str callee-source))
     (fn [{:keys [args body]}]
       (if (seq (token-locs body (symbol callee-name)))
         (r/err :formula/recursive-callee {:callee callee-qn})
         (r/map-ok
          (inline-into-source (str (:source form)) callee-name args body)
          (fn [src]
            {:ops   [{:op :rewrite-form :qn qn :file (:file form) :source src}
                     {:op :delete-form :qn callee-qn :file callee-file}]
             :edges []})))))))

(m/=> inline-into-caller-rewrite [:=> [:cat :map] result-of])

(defn unalias-source
  "Caller `source` with every `alias/fn-name` token rewritten to a bare
   `fn-name` — what a call site reads like once the fn it reached through
   `alias` lives in this namespace.
   r/ok source-str | r/err :formula/no-call-site | :formula/unparsable-target."
  [source alias fn-name]
  (or (rescue nil
        (let [old (symbol alias fn-name)
              new (symbol fn-name)]
          (loop [loc (z/of-string source), root nil, n 0]
            (cond
              (or (nil? loc) (z/end? loc))
              (if (zero? n)
                (r/err :formula/no-call-site {:symbol (str old)})
                (r/ok (z/root-string (or root loc))))

              (and (= :token (z/tag loc)) (= old (ptokens/safe-sexpr loc)))
              (let [loc' (z/replace loc new)]
                (recur (z/next loc') loc' (inc n)))

              :else (recur (z/next loc) root n)))))
      (r/err :formula/unparsable-target {})))

(m/=> unalias-source [:=> [:cat :string :string :string] result-of])

(defn alias-for-ns
  "The `:as` alias bound to `ns-str` in `requires`, or nil when the namespace
   is not required (or is required without an alias)."
  [requires ns-str]
  (some (fn [{:keys [ns as]}] (when (and (= ns ns-str) (seq (str as))) (str as)))
        requires))

(defn refers-name?
  "True when `requires` pulls `fn-name` in by `:refer` from `ns-str`."
  [requires fn-name ns-str]
  (boolean (some (fn [{:keys [ns refer]}]
                   (and (= ns ns-str) (some #(= fn-name (str %)) refer)))
                 requires)))

(defn- relocate-to-caller-ns-rewrite
  "One entry of a relocation. A `:move` entry emits the `:move-forms` op that
   carries the form out of its namespace; a `:caller` entry emits the
   `:rewrite-form` that un-aliases that caller's call sites.

   Refuses a caller that pulled the fn in by `:refer` — the call site already
   reads bare, so the edit is to the ns FORM rather than the body, which this
   strategy does not do.
   r/ok {:ops :edges} | r/err :formula/refer-not-supported
   | :formula/no-require-of-source-ns | :formula/no-call-site
   | :formula/unparsable-target | :formula/unknown-relocate-role."
  [{:keys [rewrite form]}]
  (let [{:keys [role qn]} rewrite]
    (case role
      :move
      (r/ok {:ops   [{:op          :move-forms
                      :slot        :relocate
                      :qns         [qn]
                      :target-ns   (:target-ns rewrite)
                      :target-file (:target-file rewrite)
                      :moves       [{:qn     qn
                                     :file   (:file form)
                                     :source (:source form)}]}]
             :edges []})

      :caller
      (let [{:keys [source-ns fn-name]} rewrite
            requires (:requires form)]
        (cond
          (refers-name? requires fn-name source-ns)
          (r/err :formula/refer-not-supported {:qn qn :fn-name fn-name})

          (nil? (alias-for-ns requires source-ns))
          (r/err :formula/no-require-of-source-ns {:qn qn :ns source-ns})

          :else
          (r/map-ok
           (unalias-source (str (:source form))
                           (alias-for-ns requires source-ns)
                           fn-name)
           (fn [src]
             {:ops   [{:op :rewrite-form :qn qn :file (:file form) :source src}]
              :edges []}))))

      (r/err :formula/unknown-relocate-role {:role role :qn qn}))))

(defn adt-case-source
  "Defn `source` with its `(case (dispatch-key subject) ...)` ladder rewritten
   to an exhaustive `adt-case` over the generated sum. The discriminator is
   folded into `:adt/variant` at the one place the sum is entered,
   `(assoc subject :adt/variant (dispatch-key subject))`, so the map the
   ladder switched on keeps working unchanged and every branch body stays
   byte-identical.

   Refuses rather than guesses:
   - a ladder with a DEFAULT branch is an open dispatch, not a closed sum
   - a branch constant that is not a keyword cannot name a variant
   - a branch set that differs from the declared variants would either fail
     `adt-case`'s own exhaustiveness check at macroexpansion or silently drop
     a branch
   r/ok source-str | r/err :formula/no-ladder | :formula/ladder-has-default
   | :formula/non-keyword-branch | :formula/variants-not-closed.
   `dsl-alias` aliases hive-dsl.adt, `adt-alias` the generated sum's ns."
  [source dispatch-key variant-keys adt-alias adt-name dsl-alias]
  (or (rescue nil
        (let [case-loc (loop [loc (z/of-string source)]
                         (cond
                           (or (nil? loc) (z/end? loc)) nil

                           (and (= :list (z/tag loc))
                                (let [head (z/down loc)]
                                  (and head
                                       (= 'case (ptokens/safe-sexpr head))
                                       (let [disp (z/right head)
                                             s    (some-> disp ptokens/safe-sexpr)]
                                         (and (seq? s) (= 2 (count s))
                                              (= dispatch-key (first s))
                                              (symbol? (second s)))))))
                           loc

                           :else (recur (z/next loc))))]
          (if (nil? case-loc)
            (r/err :formula/no-ladder {:dispatch-key dispatch-key})
            (let [head        (z/down case-loc)
                  disp        (z/right head)
                  subject     (second (ptokens/safe-sexpr disp))
                  branch-locs (->> (z/right disp)
                                   (iterate z/right)
                                   (take-while some?))
                  ladder-keys (mapv (comp ptokens/safe-sexpr first)
                                    (partition 2 branch-locs))]
              (cond
                (odd? (count branch-locs))
                (r/err :formula/ladder-has-default {:dispatch-key dispatch-key})

                (not-every? keyword? ladder-keys)
                (r/err :formula/non-keyword-branch {:keys ladder-keys})

                (not= (set ladder-keys) (set variant-keys))
                (r/err :formula/variants-not-closed
                       {:ladder (set ladder-keys) :declared (set variant-keys)})

                :else
                (r/ok (-> head
                          (z/replace (symbol dsl-alias "adt-case"))
                          (z/insert-right (symbol adt-alias (str adt-name)))
                          z/right
                          z/right
                          (z/replace (rparser/parse-string
                                      (str "(assoc " subject " :adt/variant ("
                                           dispatch-key " " subject "))")))
                          z/root-string)))))))
      (r/err :formula/unparsable-target {})))

(m/=> adt-case-source
  [:=> [:cat :string :keyword [:sequential :keyword] :string :string :string]
   result-of])

(defn- adt-sum-rewrite
  "Redirect one existing case ladder onto the generated sum: require the sum's
   ns under `adt` and hive-dsl.adt under `dsl-adt`, then rewrite the defn with
   its ladder as an `adt-case`.
   r/ok {:ops :edges} | r/err :formula/no-adt-row | :formula/missing-args
   | any `adt-case-source` refusal."
  [{:keys [rewrite form names ns-by-role bindings]}]
  (let [qn     (:qn rewrite)
        adt-ns (:value-objects ns-by-role)]
    (cond
      (nil? adt-ns)         (r/err :formula/no-adt-row {:qn qn})
      (empty? (:args form)) (r/err :formula/missing-args {:qn qn})
      :else
      (r/map-ok
       (adt-case-source (str (:source form)) (:discriminator bindings)
                        (mapv :key (:variants bindings))
                        "adt" (:adt-name names) "dsl-adt")
       (fn [src]
         {:ops   [{:op :add-require :file (:file form) :ns adt-ns :as "adt"}
                  {:op :add-require :file (:file form) :ns "hive-dsl.adt"
                   :as "dsl-adt"}
                  {:op :rewrite-form :qn qn :file (:file form) :source src}]
          :edges [{:from-ns (qn-ns qn) :to-ns adt-ns}]})))))

(m/=> adt-sum-rewrite [:=> [:cat :map] result-of])

(m/=> relocate-to-caller-ns-rewrite [:=> [:cat :map] result-of])

(def registered-rewrite-fns
  "The rewrite-strategy keys this ns registers."
  [(register! :hive.formula.rewrite/delegate-to-multi
              {:enrich  #'enrich-from-ladder
               :rewrite #'delegate-rewrite})
   (register! :hive.formula.rewrite/delegate-to-boundary
              {:enrich  #'enrich-from-effects
               :rewrite #'boundary-rewrite})
   (register! :hive.formula.rewrite/narrow-visibility
              {:rewrite #'narrow-visibility-rewrite})
   (register! :hive.formula.rewrite/repair-schema-arity
              {:rewrite #'repair-schema-arity-rewrite})
   (register! :hive.formula.rewrite/implement-protocol-methods
              {:rewrite #'implement-protocol-methods-rewrite})
   (register! :hive.formula.rewrite/remove-dead-form
              {:rewrite #'remove-dead-form-rewrite})
   (register! :hive.formula.rewrite/remove-orphaned-schema
              {:rewrite #'remove-orphaned-schema-rewrite})
   (register! :hive.formula.rewrite/inline-into-caller
              {:rewrite #'inline-into-caller-rewrite})
   (register! :hive.formula.rewrite/relocate-to-caller-ns
              {:rewrite #'relocate-to-caller-ns-rewrite})
   (register! :hive.formula.rewrite/adt-sum
              {:rewrite #'adt-sum-rewrite})])
