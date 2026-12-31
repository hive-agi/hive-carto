(ns hive-carto.cartography.detectors.portability-frontier
  "Portability-frontier detector — which forms belong to a closed kernel.

   A KERNEL is a maximal subgraph of the call graph that is
   1. effect-free    — purity-taint yields an empty effect-set,
   2. host-free      — no Java interop in the form's source,
   3. closed         — every transitively reachable callee is itself in the
                       kernel, or is portable clojure.*,
   4. and therefore runnable unchanged on a non-JVM Clojure runtime.

   Those are also exactly the conditions under which a subgraph's interior
   names may be mangled: the closure is known, so a rename inside it cannot
   be observed from outside.

   Output shape (per `core/register!` contract)
     {:qn :file :line :reason :confidence :portable? :blockers :closure-size}

   The host-interop scan is a REGEX over each form's source span, so it is
   conservative by construction: a macro that expands to interop can be
   missed. Treat :portable? true as a candidate for admission, never as a
   proof — the differential oracle (running the form's generative suite on
   each target runtime) is what admits a kernel."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as core]
            [hive-carto.cartography.detectors.purity-taint :as taint]
            [hive-dsl.result :refer [rescue]]
            [hive-shape.rewrite.effect-vocab :as vocab]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def portable-namespaces
  "Namespace prefixes that exist on every Clojure runtime, so a callee in one
   does not break closure."
  #{"clojure.core" "clojure.string" "clojure.set" "clojure.walk"
    "clojure.edn" "clojure.data" "clojure.zip"})

(def kernel-form-types
  "Form types admitted as kernel candidates.

   The footprint DECLARES this set and `enumerate-rows` ENFORCES it — one
   definition, so the declaration cannot drift from what the detector
   enumerates."
  #{"defn" "defn-"})

(defn test-source?
  "Does `file` live under a test source root?

   Nil-safe, and a row with NO file is not a test: absence of a path is not
   evidence of one, and treating it as a test would silently drop the
   non-canonical rows that carry no :file."
  [file]
  (boolean (and file (re-find #"(?:^|/)tests?/" file))))

(defn kernel-candidate?
  "Is `row` admissible as a kernel candidate? Pure — the admission RULE, held
   apart from the store read that supplies the rows.

   Two admissions, and `:code-only?` performs neither: it drops data entries
   while keeping every code form — ns, def, defrecord and deftest included.

   1. The row's form-type is in `kernel-form-types`, the set the footprint
      declares.
   2. Unless `include-tests?`, the row is not under a test source root. A
      deftest is trivially portable — it closes over pure helpers and calls no
      host — so it outranks real kernels on any closure-size ordering, and a
      helper defn beside it does the same one level down."
  [include-tests? {:keys [type file]}]
  (boolean (and (contains? kernel-form-types type)
                (or include-tests? (not (test-source? file))))))

(def interop-patterns
  "Source patterns that make a form host-specific, as blocker -> regex.

   A class may be written fully qualified, so the package segments that
   precede it are lowercase; what marks a host class is an uppercase segment
   before the `/` or `.`. Requiring an uppercase FIRST character would miss
   `java.time.Instant/parse` while still matching `Integer/parseInt`, and a
   miss here is the dangerous direction."
  {:method-call #"\(\.[a-zA-Z-]"
   :method-chain #"\(\.\.[\s(]"
   :static-call #"\((?:[a-zA-Z0-9_$]+\.)*[A-Z][a-zA-Z0-9_$]*/"
   :constructor #"\([a-zA-Z][a-zA-Z0-9_$]*(?:\.[a-zA-Z0-9_$]+)*\.[\s)]"
   :new #"\(new\s"
   :proxy #"\(proxy\s"
   :type-hint #"\^(?:(?:[a-zA-Z0-9_$]+\.)*[A-Z][a-zA-Z0-9_$]*|bytes|longs|ints|doubles|floats|shorts|chars|booleans|objects)[\s\[\]]"
   :set-field #"\(set!\s+\(\."})

(defn interop-blockers
  "Host-interop blockers found in `source`. Pure."
  [source]
  (if (str/blank? source)
    #{}
    (into (sorted-set)
          (keep (fn [[blocker pattern]]
                  (when (re-find pattern source) blocker)))
          interop-patterns)))

(def effect-root-names
  "Bare symbol -> effect, derived from the shared impure-root vocabulary.

   Carto's call graph records intra-project edges ONLY — it carries no
   clojure.core callees — so an effect reached through `swap!` or `slurp` is
   invisible to a graph walk. Effect freedom is therefore established from
   source here, on the same spans as the interop scan, rather than delegated
   to a graph that cannot see it."
  (into {}
        (keep (fn [[qn effect]]
                (let [nm (str qn)
                      bare (if-let [i (str/last-index-of nm "/")]
                             (subs nm (inc i))
                             nm)]
                  (when (and (seq bare) (not= "." bare))
                    [bare effect]))))
        vocab/impure-roots))

(def ^:private token-pattern
  "Clojure symbol characters, for word-boundary matching of a bare root."
  #"[^a-zA-Z0-9!?*<>=+_.'-]")

(defn effect-blockers
  "Effect tags evidenced in `source` by a bare impure-root symbol. Pure.

   Matching is textual and conservative: a local shadowing a root name reads
   as an effect, which refuses a kernel that might have qualified — the safe
   direction for an admission test."
  [source]
  (if (str/blank? source)
    #{}
    (let [tokens (into #{} (remove str/blank?) (str/split source token-pattern))]
      (into (sorted-set)
            (keep (fn [[bare effect]] (when (contains? tokens bare) effect)))
            effect-root-names))))

(defn portable-callee?
  "True when `callee-qn` may appear in a kernel: it is either inside the
   scanned universe or lives in a namespace every runtime provides."
  [in-scope callee-qn]
  (boolean
   (or (contains? in-scope callee-qn)
       (some (fn [prefix] (str/starts-with? (str callee-qn) (str prefix "/")))
             portable-namespaces))))

(def ^:private closure-budget
  "Hard cap on nodes visited per closure walk, mirroring purity-taint's."
  2000)

(defn closure
  "Transitive callee closure of `qn` through `callee-idx`, excluding `qn`.
   Bounded by `closure-budget`."
  [callee-idx qn]
  (loop [frontier (get callee-idx qn #{})
         seen #{}
         budget closure-budget]
    (if (or (empty? frontier) (zero? budget))
      seen
      (let [seen' (into seen frontier)
            next-front (into #{}
                             (comp (mapcat #(get callee-idx % #{}))
                                   (remove seen'))
                             frontier)]
        (recur next-front seen' (max 0 (- budget (count next-front))))))))

(defn classify
  "Portability verdict for `qn`. Pure.

   `effect-map`  — purity-taint output; presence means effect-tainted through
                   the call graph.
   `interop-map` — {qn -> {:interop #{blocker} :effects #{effect}}} from the
                   source scan, which is what catches clojure.core effects the
                   graph cannot see.
   `in-scope`    — set of qns in the scanned universe.

   A form is portable when it is effect-free, host-free, and every form in
   its closure is too."
  [{:keys [qn callee-idx effect-map interop-map in-scope]}]
  (let [cl (closure callee-idx qn)
        scanned (fn [x] (get interop-map x {}))
        blocked? (fn [x]
                   (or (contains? effect-map x)
                       (seq (:interop (scanned x)))
                       (seq (:effects (scanned x)))))
        own (cond-> (into (sorted-set) (:interop (scanned qn)))
              (or (contains? effect-map qn) (seq (:effects (scanned qn))))
              (conj :effectful))
        foreign (into (sorted-set) (remove #(portable-callee? in-scope %)) cl)
        tainted-deps (into (sorted-set) (filter blocked?) cl)
        blockers (cond-> own
                   (seq foreign) (conj :foreign-callee)
                   (seq tainted-deps) (conj :impure-closure))]
    {:qn qn
     :portable? (empty? blockers)
     :blockers (into (sorted-set) blockers)
     :closure-size (count cl)}))

(defn format-reason
  "Render :reason text for a verdict. Blockers are alphabetical for stable
   diffing across runs."
  [{:keys [portable? blockers closure-size]}]
  (if portable?
    (str "Portable kernel: closed over " closure-size " callee(s)")
    (str "Not portable: " (->> blockers (map name) sort (str/join ","))
         " (closure " closure-size ")")))

(defn rows->candidates
  "Pure scoring kernel. Canonical detector rows sorted by :closure-size DESC —
   the widest closed interior is the biggest opacity win — then :qn.

   Only PORTABLE forms are emitted, mirroring purity-taint surfacing taint
   rather than cleanliness: this detector surfaces kernels. Pass
   `include-blocked?` to keep the refused forms and their blockers, which is
   the diagnostic view for \"why is this not a kernel yet\".

   `verdicts` is {qn -> classify output}."
  ([rows verdicts] (rows->candidates rows verdicts false))
  ([rows verdicts include-blocked?]
   (->> rows
        (keep (fn [{:keys [qn file line]}]
                (when-let [v (get verdicts qn)]
                  (when (or include-blocked? (:portable? v))
                    (merge {:file file
                            :line line
                            :reason (format-reason v)
                            :confidence (if (:portable? v) 0.9 1.0)}
                           v)))))
        (sort-by (juxt (comp not :portable?) (comp - :closure-size) :qn))
        vec)))

(defn form-spans
  "Line span per qn for one file's `rows`, as {qn [start end]}.

   A form runs from its own line to the line before the next form, which is
   an approximation of the form's extent — carto stores the start line, not
   the end. It over-reads trailing blank lines and comments, never under-reads
   the body, so the interop scan stays conservative."
  [rows last-line]
  (let [sorted (sort-by :line rows)]
    (into {}
          (map (fn [[{:keys [qn line]} next-row]]
                 [qn [line (if next-row (dec (:line next-row)) last-line)]]))
          (partition-all 2 1 sorted))))

(defn scan-source
  "Blockers per qn for one file, given its `lines` and `rows`. Pure.

   Returns {qn {:interop #{blocker} :effects #{effect}}}.

   Spans are clamped to the file: a stored line beyond the current file (a
   stale index, or a file edited since the last scan) yields an empty span
   rather than an error, so one drifted row cannot fail a whole scope."
  [lines rows]
  (let [n (count lines)]
    (into {}
          (map (fn [[qn [start end]]]
                 (let [from (min (max 0 (dec start)) n)
                       to (min (max from end) n)
                       source (str/join "\n" (subvec lines from to))]
                   [qn {:interop (interop-blockers source)
                        :effects (effect-blockers source)}])))
          (form-spans rows n))))

(defn- read-lines
  "File as a line vector. Empty vec when unreadable."
  [file]
  (rescue [] (vec (str/split-lines (slurp (io/file file))))))

(defn- scan-files
  "Interop map for every row, one file read per file."
  [rows]
  (reduce-kv (fn [acc file file-rows]
               (merge acc (scan-source (read-lines file) file-rows)))
             {}
             (group-by :file (filter :file rows))))

(defn- indexed-rows
  "Every code entry carto has indexed for `scope`. The Boundary read — the only
   effect on this path."
  [scope]
  (cq/carto-search {:ns-pattern "" :code-only? true :scope scope :limit 5000}))

(defn- enumerate-rows
  "Kernel-candidate rows in `scope`. Empty vec when the read fails.

   Boundary read, then the pure `kernel-candidate?` rule — separated so the
   rule is testable without stubbing a namespace. `rows-fn` is the injection
   seam: a caller supplies rows directly instead of monkeypatching the query."
  ([scope include-tests?] (enumerate-rows scope include-tests? indexed-rows))
  ([scope include-tests? rows-fn]
   (filterv (partial kernel-candidate? include-tests?)
            (rescue [] (rows-fn scope)))))

(defn run-fn
  "Detector entry-point. See ns docstring for the admission criteria.

   `params` keys honored:
     :scope           (str, required) — project-id or absolute path
     :include-blocked (bool)          — also emit refused forms + blockers
     :include-tests   (bool)          — also rank forms under a test source
                                        root; off by default, see enumerate-rows

   :limit / :min-confidence are applied post-hoc by the dispatcher."
  [{:keys [scope include-blocked include-tests]}]
  (let [scope' (when (string? scope) (not-empty (str/trim scope)))]
    (if-not scope'
      []
      (let [rows (enumerate-rows scope' (boolean include-tests))
            qns (mapv :qn rows)
            in-scope (set qns)
            callee-idx (taint/build-callee-index (taint/build-call-edges rows scope'))
            effect-map (taint/compute-effect-sets qns callee-idx)
            interop-map (scan-files rows)
            verdicts (into {}
                           (map (fn [qn]
                                  [qn (classify {:qn qn
                                                 :callee-idx callee-idx
                                                 :effect-map effect-map
                                                 :interop-map interop-map
                                                 :in-scope in-scope})]))
                           qns)]
        (rows->candidates rows verdicts (boolean include-blocked))))))

(core/register!
 :portability-frontier
 {:name        "portability-frontier"
  :description (str "Which forms belong to a closed kernel: effect-free, "
                    "host-free, and closed under callees. Admission test for "
                    "compiling a kernel to a non-JVM runtime, and for mangling "
                    "its interior names — a closed closure is one a rename "
                    "cannot escape. Test sources are excluded unless "
                    ":include-tests.")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          kernel-form-types
                :relations           #{:depends-on}
                :params-keys         #{:scope :include-blocked :include-tests}}})
