;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipes.builtin
  "Built-in recipes registered into `recipes.core` at load time.

   These are the two recipes that previously lived as a hardcoded
   `(def ^:private recipes …)` map in `cartography.handlers.recipes`.
   Migrating them to the registry proves back-compat for the M1.3
   refactor and provides reference shapes for future code-defined recipes.

   Future EDN-defined recipes (resources/carto/recipes/*.edn) and
   memory-tagged recipes (`recipe:carto`) will register through the
   loader (M1.3-followup) using the same `register!` call shape."
  (:require [hive-carto.cartography.recipes.core :as registry]
            [hive-dsl.result :as r]
            [hive-shape.rewrite.try-catch :as try-catch]
            [hive-shape.rewrite.try-finally :as try-finally]
            [hive-shape.rewrite.effect-scan :as effect-scan]
            [hive-carto.cartography.recipes.loader :as loader]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.recipes.concurrency-scan :as concurrency-scan]
            [hive-carto.cartography.recipes.param-object-scan :as param-object-scan]
            [hive-carto.cartography.recipes.inject-dependency-scan :as inject-dependency-scan]
            [hive-carto.cartography.recipes.result-railway-scan :as result-railway-scan]
            [hive-carto.cartography.recipes.namespaced-keys-scan :as namespaced-keys-scan]))

;; ============================================================================
;; Built-in registrations
;; ============================================================================

(defonce ^:private registered? (atom false))

(defn- register-builtins! []
  (registry/register!
   :try-catch-to-hive-dsl
   {:name        "try-catch-to-hive-dsl"
    :description "Replace bare try/catch with hive-dsl macros (rescue, rescue-log, guard, try-effect)"
    :patterns    ["(try body (catch Exception _ nil)) → (rescue nil body)"
                  "(try body (catch Ex e (log ..) fb)) → (rescue-log \"label\" fb body)"
                  "(try body (catch Throwable _ fb))   → (rescue fb body)"
                  "(try body (catch ExClass _ fb))     → (guard ExClass fb body)"
                  "(try (ok body) (catch ..))          → (try-effect body)"]
    :scan-fn     try-catch/scan-file-for-try-catch
    :require-by-kind {:rescue           {:ns "hive-dsl.result" :refer ["rescue"]}
                      :rescue-log       {:ns "hive-dsl.result" :refer ["rescue-log"]}
                      :rescue-interrupt {:ns "hive-dsl.result" :refer ["rescue-interrupt"]}
                      :guard            {:ns "hive-dsl.result" :refer ["guard"]}
                      :try-effect       {:ns "hive-dsl.result" :refer ["try-effect"]}}})

  (registry/register!
   :try-finally-to-with-open
   {:name        "try-finally-to-with-open"
    :description "Replace try/finally with with-open or hive-dsl with-resource"
    :patterns    ["(try body (finally (.close x)))     → (with-open [x ...] body)"
                  "(try body (finally (.close x) ..))  → (with-resource [...] body)"]
    :scan-fn     try-finally/scan-file-for-finally})

  ;; Raw concurrency → hive-weave. Only `pmap` is mechanical; every `future`
  ;; kind is REVIEW-ONLY (nil :new-body).
  (registry/register!
   :raw-concurrency-to-hive-weave
   {:name        "raw-concurrency-to-hive-weave"
    :description (str "Find raw concurrency primitives that lack a bound. `pmap` "
                      "rewrites mechanically to weave/bounded-pmap; every `future` "
                      "kind is a REVIEW-ONLY finder — the right primitive depends "
                      "on whether the result is awaited, fanned out over a "
                      "collection, or detached. core.async go/go-loop are NOT "
                      "reported: since core.async 1.7 they already convey bindings "
                      "across parks, so hive-weave.async adds nothing. Skips "
                      "hive-weave's own namespaces.")
    :patterns    ["(pmap f coll)             → (weave/bounded-pmap {:concurrency 4 :timeout-ms 10000} f coll)"
                  "(if p pmap mapv)          → REVIEW: (partial weave/bounded-pmap opts) — opts is positional"
                  "@(future body)            → REVIEW: (weave/safe-future {:timeout-ms N} body) | with-pool-await"
                  "(map #(future ..) coll)   → REVIEW: (weave/bounded-pmap opts f coll) | (weave/fan-out opts f coll)"
                  "(future body) detached    → REVIEW: (weave/safe-future ..) | (weave/bound-future ..) | weave/submit!"]
    :scan-fn     concurrency-scan/scan-file
    :require-by-kind {:pmap {:ns "hive-weave.core" :as "weave"}}})

  ;; DDD/SOLID stratification FINDERS. These surface effect-mixed defns as
  ;; candidates; they are REVIEW-ONLY (no :suggestion/new-body, 0.7 confidence)
  ;; — the actual transform is the law-gated action verb (action_plan), which
  ;; carries the stratification guardrails (effect-flows-inward) a blind rewrite
  ;; would bypass. Registering them makes the SOLID moves discoverable via
  ;; `recipe list` / MCP help alongside the syntactic recipes (kanban 7d66809d).
  (registry/register!
   :make-pure
   {:name        "make-pure"
    :description (str "FIND defns that directly invoke effects (atom/swap!/IO/"
                      "clock/network) — candidates to strip effects from the "
                      "core (SRP). Review-only finder; apply via action_plan "
                      "verb=make-pure (law-checked, undoable). Not auto-rewritten.")
    :patterns    ["(defn f [x] (swap! a ..) (compute x)) → make-pure: pure core + effect at the seam"]
    :scan-fn     effect-scan/scan-file})

  (registry/register!
   :extract-effect-to-boundary
   {:name        "extract-effect-to-boundary"
    :description (str "FIND defns mixing effects with computation — candidates "
                      "to HOIST the effect into a boundary ns (SRP + DIP: pure "
                      "decision, effect at the edge). Review-only finder; apply "
                      "via action_plan verb=extract-effect-to-boundary "
                      "(law-checked, undoable). Not auto-rewritten.")
    :patterns    ["(defn f [x] (let [y (db/read x)] (decide y))) → pure decide + boundary read"]
    :scan-fn     effect-scan/scan-file})

  ;; Canonical refactor #1 of four (kanban 20260506233727): parameter object.
  ;; PREVIEW-ONLY — the suggestion carries 0.8 confidence, under the apply
  ;; pipeline's 0.85 auto-approve threshold, because folding a param group into
  ;; a map is a SIGNATURE change the scanner cannot follow into other files'
  ;; call sites. `recipe apply?` preview shows the edit; it only mutates when a
  ;; caller opts in with :review-threshold <= 0.8.
  (registry/register!
   :parameter-object
   {:name        "parameter-object"
    :description (str "FIND a defn whose LEADING params are forwarded as one "
                      "contiguous, in-order argument group — the caller spells "
                      "the same tuple everywhere. Suggests {:keys [...]} "
                      "destructuring instead. PREVIEW-ONLY: the edit is a "
                      "signature change, so apply needs an explicit "
                      ":review-threshold <= 0.8. Refuses (review-only) on "
                      "multi-arity, an `&` rest param, or a non-symbol prefix.")
    :patterns    ["(defn f [a b c d] (g a b c d …)) → (defn f [{:keys [a b c d]}] (g a b c d …))  PREVIEW"
                  "(defn f [a b c d] …) with no forwarded group           → REVIEW: is the tuple real?"]
    :preview-only true
    :scan-fn     param-object-scan/scan-file})

  ;; Canonical refactor #3 of four (kanban 20260506233727): result railway.
  ;; REVIEW-ONLY: moving a function onto a Result railway changes its return
  ;; shape, which involves every caller. Never reports a SINGLE try/catch, which
  ;; is try-catch-to-hive-dsl's subject; its subject is the repetition.
  (registry/register!
   :result-railway
   {:name        "result-railway"
    :description (str "FIND hand-built error LADDERS that hive-dsl.result "
                      "expresses as a railway: two or more try/catch steps in "
                      "one arity, a try inside a catch, or two or more nil "
                      "guards in one arity. A single try/catch is NOT reported "
                      "(try-catch-to-hive-dsl owns it), and counting is per "
                      "arity. REVIEW-ONLY: no suggested body, because a Result "
                      "railway changes the return shape for every caller.")
    :patterns    ["(let [a (try .. (catch ..)) b (try .. (catch ..))] ..) -> REVIEW: (let-ok [a (try-effect* :step/a ..) b (try-effect* :step/b ..)] ..)"
                  "(try .. (catch E e (try .. (catch ..))))               -> REVIEW: return (err ..) or a rescue fallback"
                  "(if (nil? a) .. (when-not b ..))                       -> REVIEW: some-> or let-ok"]
    :scan-fn     result-railway-scan/scan-file})

  ;; Canonical refactor #2 of four (kanban 20260506233727): dependency inversion.
  ;; The `parameter-object` recipe above is slice 1; this is the DIP slice.
  ;; REVIEW-ONLY: injecting a parameter changes the arity, so every call site
  ;; outside the scanned file must change with it, and `scan-file` sees one file.
  ;; The suggested body is therefore always nil and the transform stays with
  ;; action_plan verb=extract-effect-to-boundary (law-checked, undoable).
  (registry/register!
   :inject-dependency
   {:name        "inject-dependency"
    :description (str "FIND a defn that reaches ANOTHER COMPONENT through a "
                      "namespace (db/read, http/get) instead of taking it as a "
                      "parameter - the dependency-inversion move. Excludes the "
                      "built-in effect roots (atom, swap!, println, slurp, "
                      "clocks, sockets) that make-pure and ttrack-port-* already "
                      "own, so it does not re-report their territory. REVIEW-ONLY: "
                      "no suggested body, because injecting a parameter is an "
                      "arity change. Apply via action_plan "
                      "verb=extract-effect-to-boundary.")
    :patterns    ["(defn f [x] (db/read x))            -> REVIEW: (defn f [read x] (read x))"
                  "(defn f [fetch sku] (db/transact (fetch sku))) -> REVIEW: half-applied seam, inject db/transact the same way"]
    :scan-fn     inject-dependency-scan/scan-file})

  ;; Canonical refactor #4 of four (kanban 20260506233727): namespaced keys.
  ;; REVIEW-ONLY: qualifying a key renames it at every consumer, and those sit
  ;; in other files. File-local tier only; the cross-namespace confirmation
  ;; (built in one ns, read in another) is a KG detector, not this recipe.
  (registry/register!
   :namespaced-keys
   {:name        "namespaced-keys"
    :description (str "FIND a PUBLIC def/defn whose value or returned form is a "
                      "map literal keyed by two or more UNQUALIFIED keywords "
                      "(:id :name) - bare keys collide silently across a "
                      "codebase, qualified keys (:order/id) do not. Skips malli "
                      "[:map ..] schemas, records, private vars, already-qualified "
                      "maps, {:keys [..]} destructuring, one-key maps and a map "
                      "passed as an argument (a payload, not a contract). "
                      "REVIEW-ONLY: no suggested body, because qualifying a key "
                      "renames it at every consumer.")
    :patterns    ["(defn ->order [id] {:id id :sku s})       -> REVIEW: {:order/id id :order/sku s}"
                  "(def defaults {:status :new :total 0})    -> REVIEW: {:order/status :new :order/total 0}"]
    :scan-fn     namespaced-keys-scan/scan-file})

  ;; Regex literals a named predicate states exactly (2026-11-26 census: 5,815
  ;; literals in the workspace). The scanner lives in hive-shape and is
  ;; SOFT-resolved: a hive-shape that predates it leaves this recipe absent
  ;; and every other recipe working. Automatic only in truth positions; the
  ;; rewritten code needs hive-system.text / hive-system.pattern.common on the
  ;; target's classpath, which :require-by-kind adds to its ns form.
  (when-let [scan (some-> (r/rescue nil (requiring-resolve
                                         'hive-shape.rewrite.regex-literal/scan-file-for-regex-literals))
                          deref)]
    (registry/register!
     :regex-literal-to-named-predicate
     {:name        "regex-literal-to-named-predicate"
      :description (str "Replace a re-find / re-matches over a regex LITERAL that a named "
                        "predicate states exactly: clojure.string (prefix, suffix, includes), "
                        "hive-system.text (any-of, extension set, path root, ASCII "
                        "case-insensitive) or hive-system.pattern.common (hex64, uuid, "
                        "memory-id, digits, slug). Automatic only where the call's value is "
                        "used as a truth value; an end-anchored re-find grades 0.8 because "
                        "Java's $ also matches before a final line terminator.")
      :patterns    ["(if (re-find #\"^claude-\" x) ..)          -> (if (str/starts-with? x \"claude-\") ..)"
                    "(is (re-find #\"boom\" out))                 -> (is (str/includes? out \"boom\"))"
                    "(filter #(re-find #\"\\.(clj|cljs)$\" %) fs) -> (filter #(text/extension-in? % [\"clj\" \"cljs\"]) fs)"
                    "(when (re-matches #\"\\d+\" n) ..)            -> (when (pc/matches? :hive.pattern/digits n) ..)"
                    "(re-find #\"bar\" x) as a value              -> REVIEW: the match string is used"]
      :scan-fn     scan
      :require-by-kind {:string  {:ns "clojure.string" :as "str"}
                        :text    {:ns "hive-system.text" :as "text"}
                        :catalog {:ns "hive-system.pattern.common" :as "pc"}}}))

  ;; EDN-defined recipes (resources/carto/recipes/*.edn).
  ;; Loader walks the classpath, registers each entry via the same
  ;; registry/register! call shape — no eval, no class-loading.
  (let [{:keys [files registered skipped]} (loader/load-edn-recipes!)]
    (when (seq files)
      (log/info "carto recipes EDN load:"
                {:files (count files) :registered registered
                 :skipped (count skipped)}))
    (when (seq skipped)
      (log/warn "carto recipes EDN: skipped entries" skipped))))

(when (compare-and-set! registered? false true)
  (register-builtins!))
