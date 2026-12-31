;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.mallify.static.provider
  "The static schema PORT, sibling to the workload-driven one.

   `IWorkload` returns observed CALLS; a static source has none, so it cannot be
   forced through that port and gets its own. `ISchemaSource` answers with
   schemas directly, each carrying `contract/inferred-static` provenance, which
   caps what it may discharge at `:none` — this raises contract DENSITY and
   gives `m/=>` instrumentation something real to check, it does not prove
   anything.

   An unreadable file is a skipped file carrying its reason, never a thrown
   scan: one malformed source must not abort a scope."
  (:require [hive-carto.artisan.action-algebra.contract :as contract]
            [hive-carto.candidate.mallify.static.facts :as facts]
            [hive-carto.cartography.source-forms :as source-forms]
            [hive-shape.fs.source-exts :as exts]
            [hive-carto.candidate.mallify.static.rules :as rules]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-carto.candidate.mallify.static.resolve :as resolve]
            [hive-carto.candidate.source-tree :as source-tree]))

(def source-id
  "Recorded as `:provenance/source` on every contract this namespace provides."
  "hive-carto.candidate.mallify.static")

(defprotocol ISchemaSource
  (-schemas [this targets]
    "Result<{qn schema}> for `targets` (nil = every qn the source can reach).
     A source that observes nothing returns ok with an empty map, never err."))

(defn- ns-of
  [forms]
  (when-let [f (first (filter #(and (seq? %) (= 'ns (first %))) forms))]
    (second f)))

(defn- source-files
  "Clojure-syntax source files under `root`.

   The extension vocabulary is `hive-shape.fs.source-exts`', not a local
   `.clj` test — which also means .cljc files stop being silently skipped.
   The walk is `source-tree/files`, pruned at clj-kondo configuration dirs:
   a hook file is Clojure syntax that SCI loads, and an installed `m/=>` there
   breaks the hook."
  [root]
  (->> (source-tree/files root)
       (filter #(exts/clojure-syntax-ext? (.getName ^java.io.File %)))))

(defn file-entry
  "`{:file :source :ns :forms}` for one source file, or nil when it cannot be
   read or names no ns."
  [file]
  (try
    (let [source (slurp file)
          forms  (source-forms/read-forms source (exts/features-for-path (str file)))]
      (when-let [nsym (ns-of forms)]
        {:file file :source source :ns nsym :forms forms}))
    (catch Throwable _ nil)))

(def default-max-rounds
  "Outer rounds before the scope-wide contract environment is declared settled.

   Measured on hive-logic and hive-shape: both settle in 2. Rounds track the
   depth of the call graph BETWEEN namespaces rather than the size of the
   scope, so this is slack. hive-carto's own 399-file tree has not been run to
   convergence — see the scaling note on that scope."
  8)

(defn- callee-qns
  "Qns this file's facts name as a callee.

   The only contract facts that can unify in a rule about this file are those
   for functions it actually calls, so this is what the shared environment is
   narrowed to before inference."
  [fs]
  (into #{}
        (keep (fn [f]
                (case (first f)
                  :code/call       (nth f 2)
                  :fn/returns-call (nth f 3)
                  nil)))
        fs))

(defn scope-projection
  "Per-file code facts under `root`, each file's call heads resolved against the
   qns defined across the WHOLE scope.

   Scope-wide RESOLUTION is what lets a call crossing a namespace boundary
   become a premise; the facts stay partitioned by file so inference runs per
   file rather than over one union, which is what keeps it tractable.

   Returns `{:per-file [#{fact}] :declared #{[:fn/contract qn schema]}}`."
  [root]
  (let [entries  (into [] (keep file-entry) (source-files root))
        defined  (into #{}
                       (mapcat (fn [{:keys [ns forms]}] (facts/defined-qns ns forms)))
                       entries)
        per-file (mapv (fn [{:keys [source ns forms]}]
                         (facts/facts ns forms (resolve/source-resolver source defined)))
                       entries)]
    {:per-file per-file
     :declared (into #{} (comp cat (filter #(= :fn/contract (first %)))) per-file)}))

(defn scope-file-index
  "`{qn-string -> file}` for every `defn` under `root`.

   The sweep already reads every file to derive contracts, so it knows where
   each subject lives without consulting the carto index. That is what lets
   the static path install into a tree nothing has scanned."
  [root]
  (into {}
        (mapcat (fn [{:keys [file ns forms]}]
                  (map (fn [qn] [qn (str file)]) (facts/defined-qns ns forms))))
        (keep file-entry (source-files root))))

(defn scope-contracts
  "Contracts inferable under `root`, propagated across namespace boundaries.

   Each file is inferred against a shared ENVIRONMENT of contract facts, and
   whatever a round assembles is fed back as premises for the next, until no
   new contract appears. Only `:fn/contract` facts cross a file boundary, so
   the environment carries those alone — inferring over one union of every
   scope fact instead is two orders of magnitude slower for the same answer.

   The environment handed to a file is narrowed to the callees that file names:
   a contract for a function it never calls cannot unify, and carrying it only
   widens that file's search.

   `rules` defaults to the SOUND set: a scope sweep is where an
   over-approximation matters most, so narrowing evidence is opt-in.

   A qn that already declares a contract is never re-emitted."
  ([root] (scope-contracts root rules/sound-rules))
  ([root rule-set]
   (let [rule-set (or rule-set rules/sound-rules)
         {:keys [per-file declared]} (scope-projection root)
         units        (mapv (fn [fs] [fs (callee-qns fs)]) per-file)
         declared-qns (into #{} (map second) declared)]
     (loop [env declared round 1]
       (let [env' (into env
                        (comp (mapcat (fn [[fs cs]]
                                        (let [e (into #{} (filter #(contains? cs (second %))) env)]
                                          (:contracts (rules/infer rule-set (into fs e))))))
                              (map (fn [[qn schema]] [:fn/contract qn schema])))
                        units)]
         (if (or (= (count env') (count env)) (>= round default-max-rounds))
           (into {}
                 (comp (remove (fn [[_ qn _]] (contains? declared-qns qn)))
                       (map (fn [[_ qn schema]] [qn schema])))
                 env')
           (recur env' (inc round))))))))

(defn inferable-fn
  "An `inferable-fn` for `contract-density/abstention-map`, answering from the
   static inference over `roots`.

   The roots are inferred ONCE and each answer is a set-membership test, so a
   density scan pays one sweep rather than a dry-run per row. A qn is inferable
   when `rule-set` assembles a contract for it.

   A sweep that throws yields a function answering nil, so the caller records an
   UNOBSERVED inferability layer — never a false, which would read as 'proven
   un-inferable'."
  ([roots] (inferable-fn roots rules/sound-rules))
  ([roots rule-set]
   (try
     (let [inferred (reduce (fn [acc root]
                              (into acc (map (comp str key)) (scope-contracts root rule-set)))
                            #{}
                            roots)]
       (fn [qn] (contains? inferred (str qn))))
     (catch Throwable _ (constantly nil)))))

(defrecord StaticSchemaSource [root rule-set]
  ISchemaSource
  (-schemas [_ targets]
    (r/rescue (r/err :mallify.static/scan-failed {:root root})
      (let [all (scope-contracts root (or rule-set rules/sound-rules))]
        (r/ok (if (seq targets)
                (select-keys all (vec targets))
                all))))))

(defn static-source
  "Schema source reading the sources under `root`.

   `rule-set` defaults to `rules/sound-rules`; pass `rules/suggestive-rules` to
   include contravariant argument propagation, which narrows."
  ([root] (static-source root nil))
  ([root rule-set] (->StaticSchemaSource root rule-set)))

(defn schemas
  "Ask `source` for `targets` through the port. A non-source is a typed
   refusal, never a reflection error."
  ([source] (schemas source nil))
  ([source targets]
   (if (satisfies? ISchemaSource source)
     (-schemas source targets)
     (r/err :mallify.static/not-a-schema-source
            {:got (some-> source class .getName)}))))

(defn provenance
  "Provenance every contract from this source carries."
  []
  (contract/inferred-static source-id))

(defn emit
  "The installable `(malli.core/=> <subject> <schema>)` form for `qn`, carrying
   this source's provenance in the function schema's properties.

   Delegates to `contract/contract-form`, which owns the rendering and already
   tolerates a schema that arrives with properties."
  [qn schema]
  (contract/contract-form (name qn) schema (provenance)))

(m/=> emit [:=> [:cat :any [:vector :any]] :any])
