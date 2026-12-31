;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.dead-code
  "Dead-code detector — reachability BFS from a known entry-point set.

   Algorithm
   ---------
   1. Enumerate every def in `:scope` via the edge source's `enumerate-forms`.
   2. Fetch every call/def-alias/implements edge for the whole qn universe in
      ONE batched `edge-maps` call (returns {:qn->callees :qn->callers
      :qn->implements}); `:qn->callers` unions the reachability relations.
   3. Identify entry-points (defs that anchor the live graph):
        - functions named `-main`
        - `deftest` forms (form-type \"deftest\" or name matching `^test-`)
        - `gen-class` ns hosts (surfaced via `:gen-class` form-type when the
          scanner emits it — tolerant if absent)
        - MCP tool registrations (defs whose callees include a
          `register-tool!` / `tool/register!` invocation)
        - `IAddon` implementers (an :implements edge into IAddon)
   4. Reverse BFS over `:qn->callers` from every non-entry def: if it reaches
      an entry the def is reachable, else it is a dead-code candidate.
   5. Score confidence:
        0.9  — zero callers + not an entry-point
        0.7  — private with no callers
        0.5  — public, no external callers, but ns is exported (could
               be public API consumed across project / addon boundary)
        0.3  — degraded when a multimethod sits upstream (dynamic
               dispatch hides edges, so the candidate may secretly be
               live).

   Output shape (per `core/register!` contract)
     {:qn :file :line :reason :confidence}

   All KG access is routed through the `DeadCodeEdgeSource` seam so the whole
   scan issues ONE batched edge fetch (never a per-row query). The seam is a
   protocol: production binds `default-edge-source`; tests inject a stub.

   The detector tolerates missing carto-store data: an empty scope
   yields `[]` rather than throwing."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as core]
            [hive-dsl.result :refer [rescue]]
            [hive-carto.cartography.detectors.scope-defs :as scope-defs]
            [malli.core :as m]))

;; =============================================================================
;; Constants
;; =============================================================================

(def ^:private addon-protocol-qn
  "Qualified name of the addon protocol used as an entry-point anchor. This is
   the standalone leaf contract that hive-knowledge's addon reifies implement
   (hive-mcp re-exports it identical? via shim)."
  "hive-addon.protocol/IAddon")

(def ^:private register-tool-fragments
  "Substrings that, when present in a callee qn, mark the calling def as
   an MCP tool registration (entry-point)."
  ["register-tool!" "tool/register!" "register-mcp-tool!"])

(def ^:private bfs-budget
  "Hard cap on nodes visited per BFS to keep run-fn bounded."
  2000)

(def ^:private reachability-relations
  "Incoming edge kinds that preserve liveness. A def alias points from the
   re-exporting def to its target def, so reverse traversal reaches facades."
  [:depends-on :def-alias])

;; =============================================================================
;; Name helpers
;; =============================================================================

(defn- short-name
  "Return the fn-name portion of a qualified name (`ns/name` -> `name`).
   Returns the input unchanged when no `/` is present."
  [qn]
  (if-let [i (and (string? qn) (str/last-index-of qn "/"))]
    (subs qn (inc i) (count qn))
    qn))

(defn- main-name?
  "True when `qn` names a `-main` (or `*-main`) entrypoint fn."
  [qn]
  (let [n (short-name qn)]
    (or (= n "-main")
        (and (string? n) (str/ends-with? n "-main")))))

(defn- test-name?
  "True when `qn` is named like a test (form-type \"deftest\" is more
   authoritative; this is a name-based fallback)."
  [qn]
  (let [n (short-name qn)]
    (and (string? n)
         (or (str/starts-with? n "test-")
             (str/ends-with? n "-test")))))

;; =============================================================================
;; Edge-source seam (DIP) — the single batched KG fetch
;; =============================================================================

(defprotocol DeadCodeEdgeSource
  "The KG-access seam for the dead-code scan. Two operations only: enumerate
   the scope's forms, and fetch every reachability/entry-point edge for the
   whole qn universe in ONE batched call."
  (enumerate-forms [this scope]
    "Return carto-search hit rows `[{:qn :file :line :type :visibility} ...]`
     for every def in `scope`. Empty vec on failure.")
  (edge-maps [this qns scope]
    "ONE batched edge fetch for `qns`. Returns
       {:qn->callees    {qn [callee-qn ...]}   ; :depends-on
        :qn->callers    {qn [caller-qn ...]}   ; union of reachability-relations
        :qn->implements {qn [protocol-qn ...]}}"))

(defrecord CartoDeadCodeEdgeSource []
  DeadCodeEdgeSource
  (enumerate-forms [_ scope]
    ;; scope-defs, not a raw carto-search: the index also holds the namespaces
    ;; this project depends on, and reachability cannot reason about them —
    ;; nothing in scope can make clojure.core/binding live, so every one of
    ;; them was reported dead.
    (scope-defs/project-defs scope))
  (edge-maps [_ qns scope]
    (let [batched (cq/batch-call-edges-by-qn
                   {:qns              qns
                    :scope            scope
                    :caller-relations reachability-relations
                    :with-implements? true})]
      {:qn->callees    (:qn->callees batched)
       :qn->callers    (:qn->callers batched)
       :qn->implements (:qn->implements batched)})))

(def default-edge-source
  "Production edge source: carto-search enumeration + one batched edge fetch."
  (->CartoDeadCodeEdgeSource))

;; =============================================================================
;; Entry-point classification (pure over the batched edge maps)
;; =============================================================================

(defn- mcp-tool-registrant?
  "True when any callee qn matches a known MCP tool-registration helper."
  [callee-qns]
  (boolean
   (some (fn [c]
           (and (string? c)
                (some #(str/includes? c %) register-tool-fragments)))
         callee-qns)))

(defn- addon-implementer?
  "True when `implements-qns` contains the IAddon protocol qn."
  [implements-qns]
  (contains? (set implements-qns) addon-protocol-qn))

(defn- entry-point?
  "Return truthy when carto-search hit `row` anchors the live graph.
   `qn->callees`/`qn->implements` are the batched edge maps.

   `defmethod` anchors like `deftest`: it is reached through dispatch, so no
   call edge ever points at it."
  [row qn->callees qn->implements]
  (let [qn  (:qn row)
        typ (some-> (:type row) str)]
    (or (= typ "deftest")
        (= typ "gen-class")
        (= typ "defmethod")
        (main-name? qn)
        (test-name? qn)
        (addon-implementer? (get qn->implements qn))
        (mcp-tool-registrant? (get qn->callees qn [])))))

(defn- application-entry?
  "True when `row` is an entry point an APPLICATION has and a library does
   not: -main, gen-class, an MCP tool registration, an IAddon implementer."
  [row qn->callees qn->implements]
  (let [qn (:qn row)]
    (or (= "gen-class" (some-> (:type row) str))
        (main-name? qn)
        (addon-implementer? (get qn->implements qn))
        (mcp-tool-registrant? (get qn->callees qn [])))))

(defn- compute-entry-set
  "Collect the set of entry-point qns from enumerated `rows`.

   A LIBRARY scope (no application entry point) is consumed from outside the
   scope through its public vars, so every public var is an entry as well."
  [rows qn->callees qn->implements]
  (let [entries  (into #{}
                       (comp (filter (fn [r] (entry-point? r qn->callees qn->implements)))
                             (map :qn))
                       rows)
        library? (not-any? #(application-entry? % qn->callees qn->implements) rows)]
    (cond-> entries
      library? (into (comp (filter #(= "public" (some-> (:visibility %) str)))
                           (map :qn))
                     rows))))

;; =============================================================================
;; Reverse-BFS reachability (pure over the batched caller adjacency)
;; =============================================================================

(defn- reachable-from-entries?
  "Walk incoming caller edges from `qn` via the `qn->callers` adjacency map
   until touching an entry-point qn (in `entry-set`) or exhausting the budget.
   Cycles terminate via `visited`. Pure — `qn->callers` is fetched up-front."
  [qn entry-set qn->callers]
  (loop [frontier #{qn}
         visited  #{}
         budget   bfs-budget]
    (cond
      (or (zero? budget) (empty? frontier)) false

      :else
      (let [next-callers (->> frontier
                              (mapcat (fn [n] (get qn->callers n [])))
                              (remove visited)
                              (into #{}))
            hit?         (some entry-set next-callers)]
        (cond
          hit?                  true
          (empty? next-callers) false
          :else
          (recur next-callers
                 (into visited frontier)
                 (max 0 (- budget (count next-callers)))))))))

;; =============================================================================
;; Confidence scoring
;; =============================================================================

(defn- multimethod-upstream?
  "True when any caller qn resolves to a defmulti/defmethod form-type in
   `qn->type` (dynamic dispatch hides edges, so the candidate may be live)."
  [callers qn->type]
  (boolean
   (some (fn [c] (#{"defmulti" "defmethod"} (get qn->type c)))
         callers)))

(defn- score-row
  "Pick a confidence + reason for a candidate dead-code row.

   `caller-count` is the number of incoming callers found in `scope`."
  [{:keys [visibility]} caller-count multimethod-upstream?]
  (let [public?   (= visibility "public")
        zero?     (zero? caller-count)
        base-conf (cond
                    (and zero? (not public?)) 0.7
                    zero?                     0.9
                    public?                   0.5
                    :else                     0.5)
        conf      (if multimethod-upstream?
                    (min base-conf 0.3)
                    base-conf)
        reason    (cond
                    (and zero? (not public?))   "private with zero callers"
                    zero?                       "no callers and not an entry-point"
                    public?                     "public surface unreached from entries"
                    :else                       "unreachable from entry-points")
        reason'   (if multimethod-upstream?
                    (str reason " (degraded: multimethod upstream)")
                    reason)]
    {:confidence conf :reason reason'}))

;; =============================================================================
;; Candidate kernel (pure over the batched maps)
;; =============================================================================

(defn- candidates-of
  "Given enumerated rows + entry-set + batched edge maps, yield candidate
   dead-code rows. Pure — all KG access is pre-batched into the maps.

   Beyond the canonical five, a row carries the facts the scoring decision
   consumed: `:visibility`, `:form-type`, `:caller-count`, `:callers` and
   `:multimethod-upstream?`."
  [rows entry-set qn->callers qn->type]
  (let [non-entries (remove (fn [r] (contains? entry-set (:qn r))) rows)]
    (->> non-entries
         (keep
          (fn [{:keys [qn visibility] :as row}]
            (when-not (reachable-from-entries? qn entry-set qn->callers)
              (let [callers (vec (get qn->callers qn []))
                    n       (count callers)
                    mm?     (and (pos? n) (multimethod-upstream? callers qn->type))
                    {:keys [confidence reason]} (score-row row n mm?)]
                (cond-> {:qn                    qn
                         :file                  (:file row)
                         :line                  (:line row)
                         :reason                reason
                         :confidence            confidence
                         :caller-count          n
                         :callers               callers
                         :multimethod-upstream? (boolean mm?)}
                  visibility  (assoc :visibility (str visibility))
                  (:type row) (assoc :form-type (str (:type row))))))))
         vec)))

;; =============================================================================
;; run-fn
;; =============================================================================

(defn row->smell
  "Project a detector row to the `:dead-code` :hive.formula/smell the
   rule-chain consumes. nil when the row lacks the facts the deletion gate
   reads — visibility, caller count and the dynamic-dispatch flag are what
   decide whether a deletion may even be PROPOSED, so a row missing any of
   them is a report for a human, not a candidate.

   The row is coordinate-only: `:source` is acquired later by
   `formulas.hydrate` and re-checked before any delete is emitted."
  [{:keys [qn file line form-type visibility caller-count
           multimethod-upstream?]}]
  (when (and (string? qn) (string? file)
             (string? form-type) (not (str/blank? form-type))
             (contains? #{"public" "private"} (str visibility))
             (integer? caller-count)
             (some? multimethod-upstream?))
    (cond-> {:kind                  :dead-code
             :qn                    qn
             :file                  file
             :form-type             form-type
             :visibility            (str visibility)
             :caller-count          caller-count
             :multimethod-upstream? (boolean multimethod-upstream?)}
      line (assoc :line line))))

(defn- strip-comment
  "`line` without a trailing `;` comment (only when the `;` is outside a string)."
  [line]
  (let [i (str/index-of line ";")]
    (if (and i (even? (count (filter #{\"} (subs line 0 i)))))
      (subs line 0 i)
      line)))

(defn- name-pattern
  "Regex matching `name` as a whole symbol: not preceded by a symbol character
   (so `other/foo`, `:foo`, `some-foo` miss; `(foo`, `#'foo`, `@foo` hit) and
   not followed by one."
  [name]
  (java.util.regex.Pattern/compile
   (str "(?<![^\\s()\\[\\]{}\",'`~@^#])"
        (java.util.regex.Pattern/quote name)
        "(?![^\\s()\\[\\]{}\",;])")))

(defn referenced-in-own-file?
  "True when `source` (the text of the file defining a def called `name`)
   mentions `name` as a whole symbol on any line but the definition line
   `def-line` (1-based). Covers a call, `#'name` and a bare reference; skips
   keywords, qualified symbols of other namespaces, longer symbols and
   comments. Conservative on purpose: a wrong delete costs more than a missed
   candidate.

   The KG can lack the edge for an in-file call (hive-schemas report F1), so
   the source is the second witness for a def the graph calls unreachable."
  [source name def-line]
  (let [re (name-pattern name)]
    (boolean
     (some (fn [[n line]]
             (and (not= n def-line)
                  (re-find re (strip-comment line))))
           (map-indexed (fn [i l] [(inc i) l]) (str/split-lines (str source)))))))

(m/=> referenced-in-own-file? [:=> [:cat [:maybe :string] :string pos-int?] :boolean])

(defn- slurp-source
  "File text, or nil when it cannot be read."
  [file]
  (when (string? file)
    (rescue nil (slurp file))))

(defn- drop-referenced-in-file
  "Remove candidates whose own file still references them. `read-source` is
   (fn [file] -> text|nil); a file it cannot read keeps the KG verdict. Each
   file is read once."
  [candidates read-source]
  (let [text (memoize read-source)]
    (filterv (fn [{:keys [qn file line]}]
               (let [src (text file)]
                 (not (and src (integer? line)
                           (referenced-in-own-file? src (short-name qn) line)))))
             candidates)))

(defn run-fn
  "Detector entry-point. See ns docstring for algorithm + scoring.

   `params` keys honored: :scope (str, required), :limit, :min-confidence.
   The dispatcher applies :limit / :min-confidence post-hoc, so this
   run-fn only uses :scope to enumerate.

   The 2-arity injects a `DeadCodeEdgeSource` (the KG seam); the 1-arity
   uses `default-edge-source`. The 3-arity also injects the source reader
   used to confirm a candidate is not referenced from its own file."
  ([params] (run-fn params default-edge-source))
  ([params edge-source] (run-fn params edge-source slurp-source))
  ([{:keys [scope]} edge-source read-source]
   (let [scope' (when (string? scope) (not-empty (str/trim scope)))]
     (if-not scope'
       []
       (let [rows      (enumerate-forms edge-source scope')
             qns       (mapv :qn rows)
             {:keys [qn->callees qn->callers qn->implements]}
             (edge-maps edge-source qns scope')
             qn->type  (into {} (map (fn [r] [(:qn r) (some-> (:type r) str)])) rows)
             entry-set (compute-entry-set rows qn->callees qn->implements)]
         (-> (candidates-of rows entry-set qn->callers qn->type)
             (drop-referenced-in-file read-source)))))))

;; =============================================================================
;; Registration (top-level side effect, per detector contract)
;; =============================================================================

(core/register!
 :dead-code
 {:name        "dead-code"
  :description (str "Reachability BFS from entry-points (-main, deftest, "
                    "gen-class, MCP tool registrations, IAddon impls). "
                    "Defs unreachable from any entry are flagged.")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          #{"defn" "def" "defmulti" "defprotocol"
                                       "deftype" "defrecord"}
                :relations           #{:depends-on :def-alias :implements}
                :params-keys         #{:scope}}})
