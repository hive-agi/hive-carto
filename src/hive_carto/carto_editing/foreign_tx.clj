;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.foreign-tx
  "Collect → Promote for a TRANSACTION over declarations a foreign tier owns.

   Promote  `normalize-op` `validate-ops`   what the caller meant
            `plan-tx`                       every file's new content, planned
                                            pure and gated by the tier's own
                                            formatter, applied BOTTOM-UP per
                                            file so an earlier op never moves
                                            a later op's extent
            `splice-sites`                  a rename, as the byte splices the
                                            tier's reference sites name
            `edge-diff`                     what a module's graph lost or
                                            gained that no op owns and nobody
                                            declared: the isomorphism gate
   Boundary `handlers.foreign-tx`           the only frame that writes

   Nothing here touches the filesystem and nothing here names a language.

   Rationale: an earlier design decision (the tier as analyzer), and
   an earlier bug report (the transaction this closes)."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [hive-carto.carto-editing.foreign-form :as foreign]
            [hive-carto.cartography.lang.ports :as ports]
            [hive-carto.cartography.lang.schema :as ls]
            [malli.core :as m]
            [hive-shape.lang.schema :as ls-schema]))

;; =============================================================================
;; Ops
;; =============================================================================

(def op->tier-op
  "The caller's verb -> the edit operation the tier is asked for.

   `:edit-imports` maps to itself: it does not go through `edit-declaration`
   at all, because a dependency header has no extent to address."
  {:write-form :replace :insert-form :insert-after :delete-form :delete
   :edit-imports :edit-imports})

(defn- coerce-op
  [o]
  (cond
    (keyword? o) o
    (string? o)  (keyword (str/replace o #"^:" ""))
    :else        nil))

(defn normalize-op
  "One caller op-spec -> TxOp-shaped map. Accepts every spelling the other
   verbs accept: `:replace-form` for `:write-form`, `:function` for `:qn`,
   `:after` for an insert's anchor, `:body` for `:new-body`. Pure; a shape
   that cannot be normalized comes back with a nil `:op` or `:qn` and
   `validate-ops` names it.

   `:edit-imports` is the one op addressed by FILE rather than by qn, because
   a dependency header is not a declaration and no extent locates it. It
   carries `:imports` (hive-shape's ImportOps); `:remove` / `:add` given at
   the top level are folded into it, so the flat spelling works too."
  [spec]
  (let [op   (get {:replace-form :write-form} (coerce-op (:op spec)) (coerce-op (:op spec)))
        qn   (or (:qn spec) (:function spec)
                 (when (= :insert-form op) (:after spec)))
        body (or (:new-body spec) (:body spec))]
    (if (= :edit-imports op)
      (let [ops (or (:imports spec)
                    (cond-> {}
                      (seq (:remove spec)) (assoc :remove (vec (:remove spec)))
                      (seq (:add spec))    (assoc :add (vec (:add spec)))))]
        {:op op :file (:file spec) :imports ops})
      (cond-> {:op op :qn qn}
        (string? body) (assoc :new-body body)))))

(defn validate-ops
  "nil when every normalized op is well-formed, else a Failure naming the
   first that is not: an unknown op, a write or insert without a body, an
   import edit without a file or with a shape that is not ImportOps, or two
   ops on one declaration (which no order could make unambiguous).

   The duplicate check reads QNs only. An `:edit-imports` op has none, and two
   of them on one file are still refused, by file."
  [ops]
  (or (first
       (keep-indexed
        (fn [i {:keys [op qn new-body file imports]}]
          (cond
            (not (contains? op->tier-op op))
            {:error (str "op #" i ": unknown :op " (pr-str op)
                         " on the foreign tier; valid: :write-form, :insert-form,"
                         " :delete-form, :edit-imports")
             :reason :unknown-op}

            (= :edit-imports op)
            (cond
              (or (not (string? file)) (str/blank? file))
              {:error (str "op #" i " (edit-imports): :file required — a dependency"
                           " header is addressed by file, not by qn")
               :reason :missing-file}

              (not (ls-schema/valid-import-ops? (or imports {})))
              {:error (str "op #" i " (edit-imports " file "): :imports must be"
                           " ImportOps {:remove [path] :add [path]}, got "
                           (pr-str imports))
               :reason :bad-import-ops})

            (or (not (string? qn)) (str/blank? qn))
            {:error (str "op #" i ": :qn required") :reason :missing-qn}

            (and (not= :delete-form op) (or (not (string? new-body)) (str/blank? new-body)))
            {:error (str "op #" i " (" (name op) " " qn "): :new-body required")
             :reason :missing-body}))
        ops))
      (let [dup (->> ops (keep :qn) frequencies (filter #(> (val %) 1)) (map key) first)]
        (when dup
          {:error (str "two ops target " dup
                       "; a transaction applies bottom-up per file, so a second op on one"
                       " declaration would address an extent the first already moved")
           :reason :duplicate-target}))
      (let [dup (->> ops
                     (filter #(= :edit-imports (:op %)))
                     (map :file) frequencies (filter #(> (val %) 1)) (map key) first)]
        (when dup
          {:error (str "two :edit-imports ops target " dup
                       "; one header is edited once, with both :remove and :add")
           :reason :duplicate-target}))))

;; =============================================================================
;; The tier
;; =============================================================================

(defn one-tier
  "The single tier every target belongs to, or a Failure: a transaction is
   one language, because its gates are that language's.

   `extra-tiers` carries tiers claimed by ops that resolve to NO target. A
   file-addressed op such as `:edit-imports` names a file and never a qn, so
   an imports-only transaction has no target to read a tier from and would
   otherwise report `:no-targets` and fall through to the Clojure path."
  ([targets] (one-tier targets nil))
  ([targets extra-tiers]
   (let [tiers (distinct (concat (map (comp ports/language :tier) (vals targets))
                                 (map ports/language extra-tiers)))]
     (cond
       (empty? tiers)      {:error "no foreign target" :reason :no-targets}
       (> (count tiers) 1) {:error (str "ops span " (pr-str (vec tiers))
                                        "; a transaction is one language")
                            :reason :mixed-tiers}
       :else (or (:tier (first (vals targets))) (first extra-tiers))))))

;; =============================================================================
;; The plan
;; =============================================================================

(defn- plan-file
  "Fold the ops of ONE file over its content, highest target line first, so
   every op still addresses the extent the index recorded for it.

   An `:edit-imports` op is applied LAST, after every declaration op in the
   file. It has no extent to be moved by its neighbours, and it is the op that
   answers what they orphaned, so it must see the content they produced."
  [tier content ops targets]
  (let [decl-ops (remove #(= :edit-imports (:op %)) ops)
        imp-ops  (filter #(= :edit-imports (:op %)) ops)]
    (reduce
     (fn [{:keys [content] :as acc} {:keys [op qn new-body imports] :as o}]
       (if (= :edit-imports op)
         (let [plan (ports/edit-imports tier content (or imports {}))]
           (if (ls/failure? plan)
             (reduced (assoc plan :file (:file o) :op op))
             (-> acc
                 (assoc :content (:ok plan))
                 (update :ops conj {:op op :file (:file o) :imports (or imports {})}))))
         (let [{:keys [line end-line]} (get targets qn)
               plan (foreign/plan tier (op->tier-op op) content line end-line new-body
                                  (when-let [f (or (:file o) (:file (get targets qn)))]
                                    {:path f}))]
           (if (ls/failure? plan)
             (reduced (assoc plan :qn qn :op op))
             (-> acc
                 (assoc :content (:new-content plan))
                 (update :ops conj (cond-> {:op op :qn qn
                                            :replaced-lines (:replaced-lines plan)
                                            :rendered? (:rendered? plan)}
                                     (:deleted-text plan) (assoc :deleted-text (:deleted-text plan))))
                 (update :verified? #(and % (:verified? plan))))))))
     {:content content :ops [] :verified? true}
     (concat (sort-by (fn [{:keys [qn]}] (- (:line (get targets qn)))) decl-ops)
             imp-ops))))

(defn plan-tx
  "Normalized ops + {qn ForeignTarget} + {file content} -> TxPlan | Failure.

   Pure. Every file is planned in full and every op's own gate has run;
   nothing has been written. Ops are grouped by the file their target lives
   in and applied bottom-up within it; across files order is immaterial.

   An `:edit-imports` op names its file directly, since a dependency header
   has no qn, and is grouped with whatever declaration ops that same file
   already carries so one file is still planned exactly once.

   The 4-arity takes the tier the CALLER already resolved. Re-deriving it from
   `targets` alone reports `:no-targets` for a transaction whose every op is
   file-addressed, which is the one case that has no target to derive from."
  ([ops targets sources] (plan-tx ops targets sources (one-tier targets)))
  ([ops targets sources tier]
   (if (ls/failure? tier)
     tier
     (let [file-of (fn [{:keys [op qn file]}]
                     (if (= :edit-imports op) file (:file (get targets qn))))
           by-file (group-by file-of ops)]
       (reduce
        (fn [acc [file file-ops]]
          (let [content (get sources file)]
            (if-not (string? content)
              (reduced {:error (str "no source for " file) :reason :unreadable})
              (let [out (plan-file tier content file-ops targets)]
                (if (ls/failure? out)
                  (reduced out)
                  (-> acc
                      (assoc-in [:files file] (:content out))
                      (update :ops into (map #(assoc % :file file) (:ops out)))
                      (update :verified? #(and % (:verified? out)))))))))
        {:ok true :files {} :ops [] :verified? true}
        by-file)))))

;; =============================================================================
;; Rename: sites -> splices
;; =============================================================================

(defn- splice-line
  [line {:keys [col end-col text]} new-name]
  (let [c (dec col) e (dec end-col)]
    (if (and (<= 0 c) (<= e (count line)) (= text (subs line c e)))
      (str (subs line 0 c) new-name (subs line e))
      {:error (str "site text " (pr-str text) " is not at " col "-" end-col
                   " of " (pr-str line) "; the index is stale for this file")
       :reason :site-mismatch})))

(defn splice-sites
  "One file's content + its reference sites + the new name -> new content, or
   a Failure. Sites are spliced last-first so no splice moves another; a site
   whose text is not where the tier said refuses the whole file, because a
   rename that lands beside its target is worse than none."
  [content sites new-name]
  (let [lines (vec (str/split-lines content))
        term? (str/ends-with? content "\n")
        out   (reduce
               (fn [lines {:keys [line] :as site}]
                 (if (or (< line 1) (> line (count lines)))
                   (reduced {:error (str "site line " line " is outside the file")
                             :reason :site-mismatch})
                   (let [l (splice-line (nth lines (dec line)) site new-name)]
                     (if (map? l) (reduced l) (assoc lines (dec line) l)))))
               lines
               (sort-by (juxt (comp - :line) (comp - :col)) sites))]
    (if (map? out)
      out
      (cond-> (str/join "\n" out) term? (str "\n")))))

(defn renamed-qn
  "The address a declaration has after its NAME changes: the last dotted
   segment of the name half is replaced, so a method keeps its receiver."
  [qn new-name]
  (let [slash (str/last-index-of qn "/")
        ns    (subs qn 0 slash)
        nm    (subs qn (inc slash))
        dot   (str/last-index-of nm ".")]
    (str ns "/" (if dot (str (subs nm 0 (inc dot)) new-name) new-name))))

(defn short-name
  "The identifier half of a qn: `Memory.Save` -> `Save`, `NewMemory` -> `NewMemory`."
  [qn]
  (let [nm (subs qn (inc (str/last-index-of qn "/")))]
    (subs nm (inc (or (str/last-index-of nm ".") -1)))))

(defn rename-set
  "Which declarations a rename of `qn` must carry along, read off the module's
   `:inherits` edges between METHODS: renaming an interface method renames
   every method that satisfies it, since the satisfaction is by name. Renaming
   one implementer alone would silently stop it satisfying its interface, so
   that is refused unless `force?`."
  [qn {:keys [edges]} force?]
  (let [method? #(str/includes? (subs % (inc (str/last-index-of % "/"))) ".")
        inherits (filter #(= :inherits (:rel %)) edges)
        implementers (into [] (comp (filter #(and (= qn (:to %)) (method? (:from %)))) (map :from)) inherits)
        satisfies    (into [] (comp (filter #(and (= qn (:from %)) (method? (:to %)))) (map :to)) inherits)]
    (cond
      (seq implementers) {:ids (into [qn] implementers) :follows implementers}
      (and (seq satisfies) (not force?))
      {:error (str qn " satisfies " (str/join ", " satisfies)
                   "; renaming it alone would break that. Rename the interface method"
                   " instead (it follows to every implementer), or pass :force? true")
       :reason :implements-interface-method}
      :else {:ids [qn] :follows []})))

;; =============================================================================
;; The isomorphism gate
;; =============================================================================

(defn- edge-set [answer] (into #{} (map (juxt :from :to :rel)) (:edges answer)))
(defn- node-set [answer] (into #{} (map :id) (:nodes answer)))

(defn edge-diff
  "before/after IndexAnswers -> EdgeDiff.

   Removed first: every edge an op OWNS. An edge FROM a rewritten or newly
   inserted declaration is that op's business (a new body calls what it
   calls); an edge touching a DELETED declaration goes with it. Then every
   edge the caller DECLARED, as [from to rel] or [from to] for any rel. For a
   rename, `renamed` {old new} is applied to the before-graph first, so the
   relabelling itself is not a change. What is left is a violation: the graph
   changed somewhere nobody touched and nobody declared."
  [before after {:keys [touched deleted allowed renamed]
                 :or   {touched #{} deleted #{} allowed #{} renamed {}}}]
  (let [relabel   (fn [[f t r]] [(get renamed f f) (get renamed t t) r])
        b         (into #{} (map relabel) (edge-set before))
        a         (edge-set after)
        new-nodes (set/difference (node-set after) (into #{} (map #(get renamed % %)) (node-set before)))
        owned?    (fn [[from to _]]
                    (or (contains? touched from) (contains? new-nodes from)
                        (contains? deleted from) (contains? deleted to)))
        declared? (fn [[from to rel]]
                    (or (contains? allowed [from to rel]) (contains? allowed [from to])))
        added     (set/difference a b)
        removed   (set/difference b a)
        violations (into [] (remove #(or (owned? %) (declared? %))) (concat added removed))]
    {:added      (vec (sort added))
     :removed    (vec (sort removed))
     :violations (vec (sort violations))
     :ok         (empty? violations)}))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(m/=> normalize-op [:=> [:cat :map] :map])
(m/=> validate-ops [:=> [:cat [:sequential :map]] [:maybe ls/Failure]])
(m/=> plan-tx [:=> [:cat [:sequential ls/TxOp] [:map-of :string ls/ForeignTarget] [:map-of :string :string]]
               [:or ls/TxPlan ls/Failure]])
(m/=> splice-sites [:=> [:cat :string [:sequential :map] :string] [:or :string ls/Failure]])
(m/=> renamed-qn [:=> [:cat :string :string] :string])
(m/=> short-name [:=> [:cat :string] :string])
(m/=> edge-diff [:=> [:cat :map :map :map] ls/EdgeDiff])
