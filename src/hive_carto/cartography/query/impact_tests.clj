;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.query.impact-tests
  "PURE: changed files -> the test namespaces that must run.

   A value-in, value-out selector over a dependency GRAPH, so it can be
   exercised on a fixture graph without a store, a filesystem or a scan. The
   handler (`handlers.impact-tests`) is the boundary that reads the graph out
   of the carto KG and the repo's ns declarations.

   Three rules select a test namespace, each contributing a JUSTIFYING PATH:

     :changed-file a changed file IS a test namespace (new, renamed or
                   edited; a new file with no indexed qn is also listed under
                   :unindexed-files).

     :qn-closure   a qn indexed in a changed file has a run of reverse
                   :depends-on edges reaching a qn whose namespace is a test
                   namespace. The path is the qn chain [changed-qn ... test-qn].
                   This is the transitive closure; a cycle terminates because a
                   qn is visited once.

     :ns-require  a test namespace's ns declaration :requires an AFFECTED
                   namespace: a changed one, the namespace of any closure qn
                   (a defmethod in B of a changed defmulti in A reaches B), or
                   one that itself :requires a changed namespace. This catches
                   the dependencies that have no qn edge into the test - a
                   defmethod, a macro expanded at read time, a :refer of a var
                   the call graph never sees.

   Everything is sorted, so the answer is deterministic, and the closure is
   MONOTONE: adding a changed file, an edge or a require can only add tests.

   `graph` keys (every one optional, absent reads as empty):
     :qns-by-file      {file #{qn}}          qns defined in a file
     :ns-by-qn         {qn ns}               namespace a qn lives in
     :ns-by-file       {file ns}             namespace a file declares
     :dependents       {qn #{qn}}            reverse :depends-on adjacency,
                                             one hop: who depends on this qn
     :ns-requires      {test-ns #{ns}}       what each test ns :requires
     :test-nses        #{ns}                 the test namespaces (default: every
                                             ns ending in -test, see
                                             `test-ns-name?`)
     :test-file-by-ns  {ns file}             the file a test ns lives in

   Answers {:tests [ns ...] :reasons {ns [{:via :path :changed-qn ...}]}
            :unresolved-files [file ...] :changed-qns [qn ...]
            :changed-nses [ns ...] :closure-size n}."
  (:require [clojure.string :as str]
            [hive-carto.cartography.query.ns-facts :as nf]))

(defn test-ns-name?
  "True for a namespace named like a test: `foo.bar-test`. Pure."
  [ns-name]
  (let [s (str ns-name)]
    (and (str/ends-with? s "-test") (> (count s) 5))))

(defn test-file?
  "True when `file` sits under a test root or is named `*_test.clj[c|s]`. Pure."
  [file]
  (let [s (str file)]
    (or (boolean (some #{"test" "tests" "test-cljs" "test-recife"}
                       (butlast (str/split s #"/"))))
        (boolean (re-find #"_test\.cljc?$" s)))))

(defn- shorter-path
  "PURE. `acc` with `dep` reached by `p` unless `dep` is seen or already holds
   a path that sorts first (ties break lexicographically)."
  [seen acc dep p]
  (let [cur (get acc dep)]
    (if (or (contains? seen dep)
            (and cur (<= (compare (vec cur) (vec p)) 0)))
      acc
      (assoc acc dep p))))

(defn- next-level
  "PURE. {qn path} of the qns one reverse hop past `level`, not yet `seen`."
  [dependents paths seen level]
  (reduce (fn [acc qn]
            (let [base (get paths qn)]
              (reduce #(shorter-path seen %1 %2 (conj base %2))
                      acc
                      (sort (get dependents qn #{})))))
          {}
          level))

(defn- closure-paths
  "PURE. Breadth-first reverse closure from `seeds` over `dependents`.

   Answers {qn path} with one shortest path per reachable qn, `path` being a
   vector [seed-qn ... qn]. A qn is visited once, so a cycle terminates.
   `max-depth` (nil = unbounded) caps the hop count. Ties inside a level break
   on the lexicographically smallest path, so the answer is deterministic."
  [dependents seeds max-depth]
  (let [seeds (into #{} (remove nil?) seeds)]
    (loop [level (vec (sort seeds))
           seen  (set seeds)
           paths (into {} (map (juxt identity vector)) seeds)
           depth 0]
      (if (or (empty? level) (and (number? max-depth) (>= depth max-depth)))
        paths
        (let [fresh (next-level dependents paths seen level)]
          (recur (vec (sort (keys fresh)))
                 (into seen (keys fresh))
                 (merge paths fresh)
                 (inc depth)))))))

(defn- on-disk-file?
  "True when the graph read `file` from disk: it declares a namespace, is the
   file of a known test namespace, or is an UNDECLARED Clojure file. Pure."
  [graph file]
  (or (some? (get (:ns-by-file graph) file))
      (contains? (:undeclared-files graph {}) file)
      (boolean (some (fn [[_ f]] (= f file)) (:test-file-by-ns graph {})))))

(defn- known-file?
  "True when the graph can place `file`: it holds a qn, is read from disk, or
   its namespace follows from its path under a source root (a deleted or
   renamed-away source). Pure."
  [graph file]
  (or (seq (get (:qns-by-file graph) file))
      (on-disk-file? graph file)
      (some? (get (:path-ns-by-file graph) file))))

(defn- reverse-requires
  "PURE. {ns #{requirer}}: who :requires each namespace, over EVERY namespace
   of `ns-requires` (test or not)."
  [ns-requires]
  (reduce-kv (fn [acc n reqs]
               (reduce #(update %1 (str %2) (fnil conj #{}) (str n)) acc reqs))
             {}
             ns-requires))

(defn- seed-nses
  "PURE. {ns path} the require closure starts from: every changed namespace
   (path [ns]), then the namespace of every closure qn (path = the qn closure
   path). The defmulti/defmethod case is the second row: a changed defmulti in
   A is reached by the closure at a defmethod in B, so B is a seed."
  [changed-nses paths ns-by-qn]
  (reduce-kv (fn [acc qn path]
               (let [n (get ns-by-qn qn)]
                 (if (or (nil? n) (contains? acc n)) acc (assoc acc n (vec path)))))
             (into {} (map (fn [n] [n [n]])) (sort changed-nses))
             (into (sorted-map) paths)))

(defn- requirers-level
  "PURE. {requirer path} of the namespaces one reverse :require hop past
   `level` that are not yet in `acc`. `rev` is `reverse-requires`."
  [rev acc level]
  (reduce (fn [m n]
            (reduce (fn [m r]
                      (if (or (contains? acc r) (contains? m r)) m (assoc m r (into [r] (get acc n)))))
                    m
                    (sort (get rev n))))
          (sorted-map)
          level))

(defn- affected-nses
  "PURE. {ns [path ...]}: every namespace a change reaches, with the path that
   reaches it. The seeds (`seed-nses`) are closed under the reverse :require
   relation to a FIXPOINT, through every namespace, test or not: a namespace
   that :requires an affected namespace is affected, so

     a macro expanded at top level      acme.api -> acme.usem -> acme.m
     a defmethod loaded by a registry   acme.system -> acme.registry -> acme.impl.pdf
     a helper of a helper               acme.core-test -> acme.helpers2 -> acme.helpers -> acme.h2

   all reach the namespace that requires the chain, whatever its length. The
   walk is breadth-first and sorted, so a namespace keeps its SHORTEST path
   (ties lexicographic), `[requirer ... seed-path]`, and a require cycle
   terminates because a namespace is visited once."
  [seeds ns-requires]
  (let [rev (reverse-requires ns-requires)]
    (loop [acc   seeds
           level (vec (sort (keys acc)))]
      (if (empty? level)
        acc
        (let [fresh (requirers-level rev acc level)]
          (recur (merge acc fresh) (vec (keys fresh))))))))

(defn- add-reason
  "PURE. `acc` with reason `r` appended under test ns `tns`."
  [acc tns r]
  (update acc tns (fnil conj []) r))

(defn- by-changed-file
  "PURE. Rule 0: a changed file IS a test namespace (new, renamed or edited);
   a file that declares several namespaces selects each test among them."
  [{:keys [qns-by-file ns-by-qn ns-by-file nses-by-file]} test-set files]
  (reduce (fn [acc file]
            (reduce #(add-reason %1 %2 {:via :changed-file :path [%2] :changed-ns %2 :file file})
                    acc
                    (filter test-set (distinct (concat (get nses-by-file file) [(get ns-by-file file)]
                                                       (keep ns-by-qn (sort (get qns-by-file file))))))))
          {}
          files))

(defn- by-qn-closure
  "PURE. Rule 1: a qn of the closure lives in a test namespace."
  [{:keys [ns-by-qn test-file-by-ns]} test-set paths]
  (reduce-kv (fn [acc qn path]
               (let [tns (get ns-by-qn qn)]
                 (if (contains? test-set tns)
                   (add-reason acc tns {:via :qn-closure :path (vec path)
                                        :changed-qn (first path) :test-qn qn
                                        :file (get test-file-by-ns tns)})
                   acc)))
             {}
             (into (sorted-map) paths)))

(defn- require-reason
  "PURE. The :ns-require reason of test ns `tns` reaching affected ns `hit`.
   :changed-ns is the change the path starts from: the first path element
   that is a changed namespace or a qn of one."
  [{:keys [ns-by-qn test-file-by-ns]} {:keys [changed-nses affected]} tns hit]
  (let [p (get affected hit)]
    {:via         :ns-require
     :path        (vec (distinct (into [(str tns) hit] p)))
     :required-ns hit
     :changed-ns  (or (some (fn [e]
                              (cond (contains? changed-nses e)                   e
                                    (contains? changed-nses (get ns-by-qn e)) (get ns-by-qn e)))
                            p)
                      (last p))
     :file        (get test-file-by-ns tns)}))

(defn- by-ns-require
  "PURE. Rule 2: a test ns :requires a namespace the change reaches."
  [graph test-set changed-nses affected]
  (reduce (fn [acc [tns required]]
            (let [hit (when (contains? test-set tns)
                        (first (sort (filter #(and (contains? affected %) (not= % (str tns)))
                                             (map str required)))))]
              (if hit
                (add-reason acc tns (require-reason graph {:changed-nses changed-nses :affected affected} tns hit))
                acc)))
          {}
          (into (sorted-map) (:ns-requires graph))))

(def ^:private rule-rank {:changed-file 0 :qn-closure 1 :ns-require 2 :dynamic-load 3 :data-read 4})

(defn- test-set-of
  "PURE. The graph's declared test namespaces, else every *-test name it holds."
  [{:keys [test-nses ns-requires ns-by-qn ns-by-file]}]
  (set (or test-nses
           (filter test-ns-name? (concat (keys ns-requires) (vals ns-by-qn) (vals ns-by-file))))))

(defn- changed-nses-of
  "PURE. The namespaces the changed `files` name: EVERY one a file declares on
   disk, the one its path names under a source root (a vanished file), and the
   namespace of every qn indexed in it, each unquoted."
  [{:keys [ns-by-file nses-by-file ns-by-qn path-ns-by-file]} files changed-qns]
  (into #{} (comp (map nf/unquote-ns) (remove str/blank?))
        (concat (keep #(get ns-by-file %) files) (mapcat #(get nses-by-file %) files)
                (keep #(get path-ns-by-file %) files)
                (keep #(get ns-by-qn %) changed-qns))))

(defn global-file?
  "True when changed `file` can change how EVERY namespace loads, so no
   require closure bounds its reach: a data_readers.clj* (tagged literals), a
   user.clj* (auto-loaded at startup from any classpath root), and any Clojure
   source under a resources directory (read as data, a template or a
   clj-kondo hook, by code that never requires it). Pure."
  [file]
  (let [segs (str/split (str file) #"/")
        base (last segs)]
    (boolean
     (and (re-find #"\.(clj[a-z]*|bb)$" (str base))
          (or (re-matches #"(data_readers|user)\.(clj[a-z]*|bb)" base)
              (some #(re-matches #"(.*[-_])?resources" %) (butlast segs)))))))

(defn- dynamic-reach
  "PURE. What the repo's dynamic loaders (namespaces, or undeclared files,
   that load code by a name the reader cannot see) mean for a change.

   When a changed namespace is not a test, any loader may load it, so every
   loader SEEDS the require closure (:seeds {loader [loader changed-ns]}):
   the tests that reach a loader are selected, whether or not the changed
   namespace is also required statically. When such a namespace is required
   by NO namespace at all (:orphan? true) a loader may be the only way in and
   the report cannot bound it: run-all. Nothing to answer otherwise."
  [{:keys [dynamic-nses ns-requires]} test-set changed-nses]
  (let [required (into #{} (comp (mapcat val) (map str)) ns-requires)
        non-test (sort (remove #(contains? test-set %) changed-nses))]
    (if (and (seq dynamic-nses) (seq non-test))
      {:loaders (vec (sort dynamic-nses))
       :orphan? (boolean (some #(not (contains? required %)) non-test))
       :seeds   (into {} (map (fn [l] [(str l) [(str l) (first non-test)]])) dynamic-nses)}
      {:loaders [] :orphan? false :seeds {}})))

(defn- by-dynamic-load
  "PURE. Rule 3: a dynamic loader that is itself a test namespace may load the
   changed namespace, so it runs."
  [{:keys [test-file-by-ns]} test-set seeds]
  (reduce-kv (fn [acc l path]
               (if (contains? test-set l)
                 (add-reason acc l {:via :dynamic-load :path path :changed-ns (last path)
                                    :file (get test-file-by-ns l)})
                 acc))
             {}
             (into (sorted-map) seeds)))

(defn- under?
  "True when repo-relative `file` is `prefix` or lies under it. Pure."
  [prefix file]
  (let [p (str/replace (str prefix) #"/+$" "")]
    (or (= p file) (str/starts-with? (str file) (str p "/")))))

(defn- data-read-hits
  "PURE. {ns [ns read-path changed-file]}: every namespace that names a repo
   path as DATA (a gate that walks `src`, a helper that slurps a fixture)
   under which a changed file lies. Such a namespace depends on the file with
   no require edge to say so. `:data-reads` is {ns #{rel-path}}."
  [{:keys [data-reads]} files]
  (into (sorted-map)
        (keep (fn [[n prefixes]]
                (when-let [[p f] (first (for [p (sort prefixes) f files :when (under? p f)] [p f]))]
                  [(str n) [(str n) p f]])))
        data-reads))

(defn- by-data-read
  "PURE. Rule 4: a test namespace that reads a changed file as data runs (a
   helper that does is a seed of the require closure instead)."
  [{:keys [test-file-by-ns]} test-set hits]
  (reduce-kv (fn [acc n [_ p f :as path]]
               (if (contains? test-set n)
                 (add-reason acc n {:via :data-read :path path :read-path p
                                    :changed-file f :file (get test-file-by-ns n)})
                 acc))
             {}
             hits))

(defn- completeness
  "PURE. {:complete? :run-all? :incomplete} for a report. The selection is
   COMPLETE only when every changed file was placed AND indexed, no changed
   file is global (`global-file?`) or declares no namespace the reader can
   see (:undeclared-file), the repo holds no test the reader cannot place
   (:undeclared-test), and no changed namespace may be reached only by a
   dynamic load; otherwise a change the graph cannot see may reach a test it
   does not select, so the report answers :complete? false and :run-all?
   true, naming why."
  [{:keys [unresolved-files unindexed-files global-files undeclared-files undeclared-tests]} orphan?]
  (let [why (cond-> []
              (seq unresolved-files) (conj :unresolved-files)
              (seq unindexed-files)  (conj :unindexed-files)
              (seq global-files)     (conj :global-file)
              (seq undeclared-files) (conj :undeclared-file)
              (seq undeclared-tests) (conj :undeclared-test)
              orphan?                (conj :dynamic-load))]
    {:complete?  (empty? why)
     :run-all?   (boolean (seq why))
     :incomplete why}))

(defn impact-tests
  "PURE. See the namespace docstring. `changed-files` are paths as the caller
   knows them (absolute or repo-relative) and are matched against the graph's
   own file keys verbatim."
  ([graph changed-files] (impact-tests graph changed-files {}))
  ([{:keys [qns-by-file ns-by-qn dependents ns-requires path-ns-by-file] :as graph}
    changed-files
    {:keys [depth]}]
   (let [files        (->> changed-files (keep #(some-> % str not-empty)) distinct sort vec)
         changed-qns  (into #{} (mapcat #(get qns-by-file % #{})) files)
         changed-nses (changed-nses-of graph files changed-qns)
         test-set     (test-set-of graph)
         paths        (closure-paths dependents changed-qns depth)
         dyn          (dynamic-reach graph test-set changed-nses)
         reads        (data-read-hits graph files)
         affected     (affected-nses (merge reads (:seeds dyn) (seed-nses changed-nses paths ns-by-qn))
                                     ns-requires)
         reasons      (into (sorted-map)
                            (map (fn [[tns rs]]
                                   [tns (vec (sort-by (juxt (comp rule-rank :via) :path) rs))]))
                            (merge-with into
                                        (by-changed-file graph test-set files)
                                        (by-qn-closure graph test-set paths)
                                        (by-ns-require graph test-set changed-nses affected)
                                        (by-dynamic-load graph test-set (:seeds dyn))
                                        (by-data-read graph test-set reads)))
         report       {:tests            (vec (keys reasons))
                       :reasons          reasons
                       :unresolved-files (vec (remove #(known-file? graph %) files))
                       :unindexed-files  (vec (filter #(and (on-disk-file? graph %)
                                                            (empty? (get qns-by-file %)))
                                                      files))
                       :vanished-files   (vec (filter #(and (get path-ns-by-file %)
                                                            (not (on-disk-file? graph %)))
                                                      files))
                       :global-files     (vec (filter global-file? files))
                       :undeclared-files (vec (filter #(contains? (:undeclared-files graph {}) %) files))
                       :undeclared-tests (vec (sort (:undeclared-tests graph [])))
                       :dynamic-loaders  (:loaders dyn)
                       :changed-qns      (vec (sort changed-qns))
                       :changed-nses     (vec (sort changed-nses))
                       :closure-size     (count paths)}]
     (merge report (completeness report (:orphan? dyn))))))

(def TestReport
  "The answer shape `impact-tests` produces: selected tests, the reason for
   each, the changed files the graph could not place, and whether the
   selection is complete (a gate MUST run everything when :run-all? is true)."
  [:map
   [:tests [:vector :string]]
   [:reasons :map]
   [:unresolved-files [:vector :string]]
   [:unindexed-files [:vector :string]]
   [:vanished-files [:vector :string]]
   [:global-files [:vector :string]]
   [:undeclared-files [:vector :string]]
   [:undeclared-tests [:vector :string]]
   [:dynamic-loaders [:vector :string]]
   [:changed-qns [:vector :string]]
   [:changed-nses [:vector :string]]
   [:closure-size [:int {:min 0}]]
   [:complete? :boolean]
   [:run-all? :boolean]
   [:incomplete [:vector :keyword]]])
