;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.move-cand
  "Move-candidate detector — flag defs whose only non-test callers live
   in a single external ns, suggesting the def belongs there instead.

   Algorithm
   ---------
   1. Enumerate every def in `:scope` via `cq/carto-search`.
   2. Skip rows that are themselves test code (form-type \"deftest\",
      name like `test-*`/`*-test`, ns ending in `-test`).
   3. For each def `qn` defined in ns `A`:
        - Fetch callers via `cq/carto-callers`.
        - Drop test callers (caller ns ends `-test`, caller file under
          `/test/`, or caller name matches a test pattern).
        - Group surviving callers by ns.
        - Let `a-count`  = non-test callers in `A`.
        - Let `ext`      = non-test callers grouped by ns ≠ A.
        - Let `B` (and `b-count`) be the ns with the most callers in `ext`.
        - Keep iff `b-count ≥ 1` (i.e. there is at least one external
          non-test caller — `B` is the relocation target).

   Confidence
   ----------
   * 0.85 — `a-count = 0`, every non-test caller in a single ns `B`,
            `b-count ≥ 3`.
   * 0.70 — `a-count = 0`, every non-test caller in a single ns `B`,
            `b-count ≥ 1`.
   * 0.50 — mixed: at least one caller in own ns OR callers scatter
            across multiple external namespaces (a dominant `B` still
            exists but the case is weaker).

   Output shape (per `core/register!` contract — extra `:suggested-target-ns`)
     {:qn :file :line :reason :confidence :suggested-target-ns}

   The detector tolerates missing carto-store data: empty/blank scope
   yields `[]` rather than throwing. Per-qn carto failures are swallowed
   so one bad row cannot abort the pass."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as core]
            [hive-dsl.result :refer [rescue]]))

;; =============================================================================
;; Helpers — qn manipulation + test-shape predicates
;; =============================================================================

(defn- ns-of
  "Return the namespace portion of a qualified name, or nil when `qn`
   carries no `/` separator."
  [qn]
  (when (and qn (string? qn))
    (when-let [i (str/last-index-of qn "/")]
      (subs qn 0 i))))

(defn- short-name
  "Return the fn-name portion of `ns/name` or the input when no `/`."
  [qn]
  (if-let [i (and (string? qn) (str/last-index-of qn "/"))]
    (subs qn (inc i) (count qn))
    qn))

(defn- test-ns?
  [ns-str]
  (boolean (and (string? ns-str) (str/ends-with? ns-str "-test"))))

(defn- test-file?
  "True when `file` is a test source file (under any `/test/` directory
   or anchored at `test/`)."
  [file]
  (boolean
   (and (string? file)
        (or (str/includes? file "/test/")
            (str/starts-with? file "test/")))))

(defn- test-name?
  [qn]
  (let [n (short-name qn)]
    (and (string? n)
         (or (str/starts-with? n "test-")
             (str/ends-with? n "-test")))))

(defn- self-test?
  "Skip carto-search rows that are themselves test code — we never
   propose relocating a test."
  [row]
  (let [typ (some-> (:type row) str)
        qn  (:qn row)]
    (or (= typ "deftest")
        (test-ns? (ns-of qn))
        (test-name? qn)
        (test-file? (:file row)))))

(defn- non-test-caller?
  "True when caller row is not a test caller."
  [row]
  (let [c-qn (:qn row)
        c-ns (ns-of c-qn)]
    (not (or (test-ns? c-ns)
             (test-file? (:file row))
             (test-name? c-qn)))))

(defn- caller-rows
  "Best-effort fetch of carto-callers; empty vec on any failure."
  [qn scope]
  (rescue []
    (or (cq/carto-callers {:qn qn :scope scope}) [])))

;; =============================================================================
;; Scoring
;; =============================================================================

(defn- score
  "Pick :confidence + :reason for a candidate.

   `own-ns`    own namespace `A`.
   `b`         dominant external ns `B`.
   `a-count`   non-test callers in `A`.
   `b-count`   non-test callers in `B`.
   `other-ext` non-test callers in non-A ns ≠ B.
   `single-b?` true when every external caller lives in `B`."
  [own-ns b a-count b-count other-ext single-b?]
  (cond
    (and (zero? a-count) single-b? (>= b-count 3))
    {:confidence 0.85
     :reason     (str b-count " external callers, all in " b
                      "; zero usage in own ns " own-ns)}

    (and (zero? a-count) single-b? (>= b-count 1))
    {:confidence 0.7
     :reason     (str b-count " external caller(s), all in " b
                      "; zero usage in own ns " own-ns)}

    :else
    {:confidence 0.5
     :reason     (str "mixed callers: " a-count " in own ns " own-ns
                      ", " b-count " in dominant " b
                      ", " other-ext " in other namespaces")}))

;; =============================================================================
;; Per-row evaluation
;; =============================================================================

(defn- evaluate-row
  "Return a candidate map for `row` or nil if it doesn't qualify.

   A row qualifies when at least one non-test external caller exists —
   that caller's ns becomes the suggested target. Confidence reflects
   how clean the relocation evidence is.

   Beyond the canonical five and `:suggested-target-ns`, the row carries the
   caller census the score was picked from: `:own-ns`, `:own-ns-caller-count`,
   `:target-caller-count`, `:other-external-count`, `:single-target?` and the
   external caller qns a move would have to re-require."
  [row scope]
  (let [qn     (:qn row)
        own-ns (ns-of qn)]
    (when (and own-ns (not (self-test? row)))
      (let [callers     (caller-rows qn scope)
            non-test    (filterv non-test-caller? callers)
            by-ns       (group-by (comp ns-of :qn) non-test)
            a-count     (count (get by-ns own-ns))
            ext-groups  (-> by-ns
                            (dissoc own-ns)
                            (dissoc nil))
            ext-counts  (->> ext-groups
                             (map (fn [[k vs]] [k (count vs)]))
                             (sort-by (fn [[_ v]] (- v))))
            [b b-count] (first ext-counts)
            other-ext   (max 0 (- (reduce + 0 (map second ext-counts))
                                  (or b-count 0)))
            single-b?   (= 1 (count ext-counts))]
        (when (and b (pos? (or b-count 0)) (not= b own-ns))
          (let [{:keys [confidence reason]}
                (score own-ns b a-count b-count other-ext single-b?)]
            {:qn                   qn
             :file                 (:file row)
             :line                 (:line row)
             :reason               reason
             :confidence           confidence
             :suggested-target-ns  b
             :own-ns               own-ns
             :own-ns-caller-count  a-count
             :target-caller-count  b-count
             :other-external-count other-ext
             :single-target?       single-b?
             :target-caller-qns    (mapv :qn (get by-ns b))}))))))

;; =============================================================================
;; run-fn
;; =============================================================================

(defn row->smell
  "Project a detector row to the `:move-cand` :hive.formula/smell the
   rule-chain consumes. nil when the row names no target namespace or no
   callers — a relocation edits the CALL SITES, so a candidate without them is
   not actionable.

   `:related-qns` carries every caller AND the qn the form would take in the
   target namespace: hydration fetches the callers' sources, and its ANSWER for
   the target qn is the name-collision check."
  [{:keys [qn file line suggested-target-ns target-caller-qns
           own-ns-caller-count other-external-count single-target?]}]
  (when (and (string? qn) (str/includes? qn "/") (string? file)
             (string? suggested-target-ns)
             (seq target-caller-qns)
             (integer? own-ns-caller-count)
             (integer? other-external-count)
             (some? single-target?))
    (let [fname     (subs qn (inc (str/last-index-of qn "/")))
          target-qn (str suggested-target-ns "/" fname)]
      (cond-> {:kind                 :move-cand
               :qn                   qn
               :file                 file
               :target-ns            suggested-target-ns
               :target-qn            target-qn
               :caller-qns           (vec target-caller-qns)
               :own-ns-caller-count  own-ns-caller-count
               :other-external-count other-external-count
               :single-target?       (boolean single-target?)
               :related-qns          (vec (distinct
                                           (conj (vec target-caller-qns) target-qn)))}
        line (assoc :line line)))))

(defn run-fn
  "Detector entry-point. See ns docstring for algorithm + scoring.

   `params` keys honored: :scope (str, required). The dispatcher applies
   :limit / :min-confidence post-hoc, so this run-fn only uses :scope to
   enumerate."
  [{:keys [scope]}]
  (let [scope' (when (string? scope) (not-empty (str/trim scope)))]
    (if-not scope'
      []
      (let [rows (rescue []
                   (cq/carto-search {:ns-pattern "" :code-only? true
                                                        :scope      scope'
                                                        :limit      5000}))]
        (->> rows
             (keep #(evaluate-row % scope'))
             vec)))))

;; =============================================================================
;; Registration (top-level side effect, per detector contract)
;; =============================================================================

(core/register!
 :move-cand
 {:name        "move-cand"
  :description (str "Defs whose only non-test callers live in a single "
                    "external ns — flagged for relocation, with the "
                    "dominant caller ns surfaced as :suggested-target-ns.")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          #{"defn" "def"}
                :relations           #{:depends-on}
                :params-keys         #{:scope}}})
