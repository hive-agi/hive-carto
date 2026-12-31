;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.search-characterization-test
  "Characterization tests for the QH-2-B refactor of `carto-search`.

   These tests PIN the current behaviour of carto-search's main branches
   prior to decomposition (CPPB / Stratified / SOLID). They are written
   against the OLD monolith and must remain green after the refactor.

   Hermetic: the existing runtime ports supply an in-memory store and
   scope resolver, so no qdrant and no var redefinition. The path-anchor
   and worktree-directory dynamic vars keep all location reads synthetic.

   Branches pinned:
     * multi-scope (`:scopes`) path: canonicalization, project-id set,
       per-row `:scope` key, :scopes echoed in result meta
     * single-scope path: canonicalized pid, scope-rows filter via
       :out-of-scope count, no :scope key on rows
     * cross-project path (no :scope / :scopes): no :scopes key in
       result meta, no :scope key on rows, no scope filter
     * :lang tagging (keyword vs string vs nil vs blank)
     * :form-type + :visibility pushed as tags
     * exact name-pattern pushes `name:` tag and takes the cheap path
       (fetch-limit = max(30*lim, 10000)) - observable via :truncated?
       flag when the scroll saturates at exactly the limit
     * ns-pattern filtering (client-side prefix/glob/exact)
     * :end-line projected from tags; absent rather than nil
     * macro-generated projection: true+defined-by on rows carrying the
       bare tag; absent on others
     * row shape: pinned keys {:qn :file :line :type :visibility}
       plus optional :end-line / :macro-generated? / :defined-by /
       :scope, never widened
     * dedup by (qn, scope): canonical-id member wins; otherwise a
       member with :file wins; otherwise group is dropped (fossil)
     * :truncated? reporting when the in-scope set saturates the
       scroll limit"
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.artisan.carto.read.search :as search]
            [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.cartography.identity :as cid]
            [hive-carto.cartography.path-anchor :as anchor]
            [hive-carto.cartography.read-model :as read-model]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.ports :as memory]))

(use-fixtures :each
  (fn [t]
    (read-model/clear!)
    (t)
    (read-model/clear!)))

;; =============================================================================
;; Stubs
;; =============================================================================

(defn- entry
  "Build an entry whose shape mirrors what the indexer writes: a vector of
   `key:value` tags and an `:id` that may or may not be the canonical id for
   (qn, project-id). When `:canonical?` is true the id IS
   `cid/canonical-id-for qn project-id` - the row that wins the dedup group."
  [{:keys [id qn project-id name file line end-line form vis lang
           defined-by macro-generated? extra-tags canonical?]
    :or    {project-id "s" form "defn" vis "public" lang "clj"
            file "/r/src/demo/core.clj" line 7 canonical? true}}]
  (let [nm   (or name (subs qn (inc (.indexOf ^String qn "/"))))
        pid  project-id
        id   (or id (if canonical? (str (cid/canonical-id-for qn pid)) (str "non-canon-" qn)))]
    {:id         id
     :project-id pid
     :tags       (vec (concat ["carto" (str "ns:" (namespace (symbol qn)))
                               (str "qn:" qn) (str "name:" nm)]
                              (when form [(str "form:" form)])
                              (when vis [(str "vis:" vis)])
                              (when lang [(str "lang:" lang)])
                              (when file [(str "file:" file)])
                              (when line [(str "line:" line)])
                              (when end-line [(str "end-line:" end-line)])
                              (when defined-by [(str "defined-by:" defined-by)])
                              (when macro-generated? ["macro-generated"])
                              extra-tags))}))

(defn- matching-store
  "A store that answers tagged queries by conjunctive tag match over `pool`,
   honouring `:project-ids` (nil = no filter) and `:limit`. Records every
   call's tags into `calls` for assertion."
  [calls pool]
  (fn [tags _pid & {:keys [limit project-ids] :or {limit 200}}]
    (swap! calls conj {:tags (vec tags) :project-ids project-ids :limit limit})
    (let [ts    (set tags)
          pids  (when project-ids (set project-ids))]
      (into []
            (comp (filter (fn [e]
                            (and (every? (set (:tags e)) ts)
                                 (or (nil? pids) (contains? pids (:project-id e))))))
                  (take limit))
            pool))))

(defn- result-payload
  "The `{:ok m}` payload attached by `cerr/store-result` - the result META
   that callers read to see :count, :truncated?, :out-of-scope, :scopes."
  [result]
  (:ok result))

(defn- call-with-search-ports
  "Run `f` through the real store and scope boundaries with synthetic data."
  [store f]
  (ports/with-ports
    {:memory/store (fn [_slot] store)
     :kg/resolve-project-id identity}
    (binding [anchor/*anchor* (reify anchor/IPathAnchor
                                (-root [_ _] "/r")
                                (-exists? [_ _] true))
              search/*worktree-dirs* (constantly [])]
      (f))))

(defn- search-with
  "Run carto-search through the existing ports. -> {:rows :result :calls},
   where :result is the unwrapped meta payload (the `:ok {...}` map)."
  [pool params]
  (let [calls (atom [])
        store (reify memory/IMemoryStore
                (query-entries [_ opts]
                  ((matching-store calls pool) (:tags opts) (:project-id opts)
                   :limit (:limit opts) :project-ids (:project-ids opts))))]
    (call-with-search-ports
     store
     (fn []
       (let [{:keys [value]} (cerr/capture-run-results #(search/carto-search params))]
         {:rows   value
          :result (result-payload (cerr/result-of value))
          :calls  @calls})))))

;; =============================================================================
;; Single-scope path - canonical pid, scope-rows filter, row shape
;; =============================================================================

(deftest single-scope-row-shape-is-pinned
  (let [e    (entry {:qn "demo.core/f" :project-id "s"})
        {:keys [rows result]} (search-with [e] {:scope "s" :limit 10})]
    (is (map? result) "the attached result is a complete :ok payload")
    (is (= 1 (count rows)))
    (let [r (first rows)]
      (is (= "demo.core/f" (:qn r)))
      (is (= "/r/src/demo/core.clj" (:file r)))
      (is (= 7 (:line r)))
      (is (= "defn" (:type r)))
      (is (= "public" (:visibility r)))
      ;; single-scope: no :scope key on the row
      (is (not (contains? r :scope)))
      ;; no end-line tag -> absent, not nil
      (is (not (contains? r :end-line)))
      ;; no macro-generated -> absent
      (is (not (contains? r :macro-generated?)))
      (is (not (contains? r :defined-by)))
      ;; :entry-id is stripped
      (is (not (contains? r :entry-id))))))

(deftest single-scope-end-line-and-macro-generated
  (let [e1 (entry {:qn "demo.core/a" :project-id "s" :end-line 20})
        e2 (entry {:qn "demo.core/b" :project-id "s" :form "def"
                   :defined-by "clojure.core/defrecord" :macro-generated? true})
        {:keys [rows]} (search-with [e1 e2] {:scope "s" :limit 10})
        by-qn (into {} (map (juxt :qn identity)) rows)]
    (is (= 20 (:end-line (get by-qn "demo.core/a"))))
    (is (true? (:macro-generated? (get by-qn "demo.core/b"))))
    (is (= "clojure.core/defrecord" (:defined-by (get by-qn "demo.core/b"))))))

(deftest single-scope-result-meta
  (let [e    (entry {:qn "demo.core/f" :project-id "s"})
        {:keys [result]} (search-with [e] {:scope "s" :ns-pattern "demo" :limit 10})]
    (is (= "demo" (:ns-pattern result)))
    (is (= 1 (:count result)))
    (is (not (contains? result :scopes)) "single scope does NOT echo :scopes")
    (is (not (contains? result :out-of-scope)) "0 dropped -> no key")
    (is (not (contains? result :truncated?)) "not saturated -> no key")))

;; =============================================================================
;; Multi-scope path - canonicalization, per-row :scope, meta echo
;; =============================================================================

(deftest multi-scope-dispatch-uses-project-ids
  (let [e1 (entry {:qn "demo.a/f" :project-id "a"})
        e2 (entry {:qn "demo.b/g" :project-id "b"})
        e3 (entry {:qn "demo.c/h" :project-id "c"})
        {:keys [rows calls]} (search-with [e1 e2 e3] {:scopes ["a" "b"] :limit 10})]
    (is (= ["demo.a/f" "demo.b/g"] (vec (sort (map :qn rows)))))
    ;; the query must have gone out with :project-ids ["a" "b"]
    (let [q (first calls)]
      (is (= ["a" "b"] (vec (:project-ids q)))))))

(deftest multi-scope-rows-carry-scope-key
  (let [e1 (entry {:qn "demo.a/f" :project-id "a"})
        e2 (entry {:qn "demo.b/g" :project-id "b"})
        {:keys [rows]} (search-with [e1 e2] {:scopes ["a" "b"] :limit 10})
        by-qn (into {} (map (juxt :qn identity)) rows)]
    (is (= "a" (:scope (get by-qn "demo.a/f"))))
    (is (= "b" (:scope (get by-qn "demo.b/g"))))))

(deftest multi-scope-result-meta-echoes-scopes
  (let [e1 (entry {:qn "demo.a/f" :project-id "a"})
        {:keys [result]} (search-with [e1] {:scopes ["a" "b"] :limit 10})]
    (is (= ["a" "b"] (vec (:scopes result))))
    (is (= 1 (:count result)))))

(deftest multi-scope-strips-blanks-and-dedupes
  (let [e1 (entry {:qn "demo.a/f" :project-id "a"})
        {:keys [rows calls]} (search-with [e1]
                                          {:scopes ["a" "" "  " "a" "b" nil "a"]
                                           :limit 10})]
    (is (= ["demo.a/f"] (vec (map :qn rows))))
    (is (= ["a" "b"] (vec (:project-ids (first calls)))))))

(deftest empty-scopes-degrades-to-single-scope
  (let [e    (entry {:qn "demo.core/f" :project-id "s"})
        {:keys [rows result]} (search-with [e] {:scope "s" :scopes [] :limit 10})]
    (is (= ["demo.core/f"] (vec (map :qn rows))))
    (is (not (contains? result :scopes)) "empty :scopes degrades to single")))

;; =============================================================================
;; Cross-project path - no scope, no :scopes, no scope filter
;; =============================================================================

(deftest cross-project-query-has-no-project-filter
  (let [e1 (entry {:qn "demo.a/f" :project-id "a"})
        e2 (entry {:qn "demo.b/g" :project-id "b"})
        {:keys [rows calls result]} (search-with [e1 e2] {:limit 10})]
    (is (= 2 (count rows)))
    (is (nil? (:project-ids (first calls))) "no :scope, no :scopes -> no :project-ids filter")
    (is (not (contains? result :scopes)))
    ;; cross-project rows do NOT carry :scope (only multi-scope does)
    (is (every? #(not (contains? % :scope)) rows))))

;; =============================================================================
;; Lang / form-type / visibility push-down
;; =============================================================================

(deftest lang-keyword-becomes-lang-tag
  (let [e    (entry {:qn "demo.core/f" :project-id "s" :lang "cljs"})
        {:keys [rows calls]} (search-with [e] {:scope "s" :lang :cljs :limit 10})]
    (is (= ["demo.core/f"] (vec (map :qn rows))))
    (is (some #(= "lang:cljs" %) (:tags (first calls))))))

(deftest lang-string-becomes-lang-tag-trimmed
  (let [e    (entry {:qn "demo.core/f" :project-id "s" :lang "clj"})
        {:keys [calls]} (search-with [e] {:scope "s" :lang "  clj  " :limit 10})]
    (is (some #(= "lang:clj" %) (:tags (first calls))))))

(deftest lang-blank-string-pushes-no-tag
  (let [e    (entry {:qn "demo.core/f" :project-id "s"})
        {:keys [calls]} (search-with [e] {:scope "s" :lang "   " :limit 10})]
    (is (not-any? #(.startsWith ^String % "lang:") (:tags (first calls))))))

(deftest form-type-and-visibility-pushed-as-tags
  (let [e    (entry {:qn "demo.core/f" :project-id "s" :form "defn" :vis "private"})
        {:keys [calls]} (search-with [e] {:scope "s" :form-type "defn"
                                          :visibility "private" :limit 10})]
    (let [tags (set (:tags (first calls)))]
      (is (contains? tags "form:defn"))
      (is (contains? tags "vis:private")))))

;; =============================================================================
;; Exact-name pattern: `name:` tag pushed, cheap path, no full scroll
;; =============================================================================

(deftest exact-name-pushes-name-tag-and-stays-cheap
  (let [e    (entry {:qn "demo.core/f7" :project-id "s"})
        {:keys [rows calls]} (search-with [e] {:scope "s" :name-pattern "f7" :limit 10})]
    (is (= ["demo.core/f7"] (vec (map :qn rows))))
    (let [tags (set (:tags (first calls)))]
      (is (contains? tags "name:f7")))
    ;; the cheap path's fetch limit is max(30*10, 10000) = 10000, NOT 200000
    (is (= 10000 (:limit (first calls))))))

(deftest glob-name-does-not-push-name-tag-and-takes-scan-ceiling
  (let [e    (entry {:qn "demo.core/foo" :project-id "s"})
        {:keys [calls]} (search-with [e] {:scope "s" :name-pattern "f*" :limit 10})]
    (let [tags (set (:tags (first calls)))]
      (is (not-any? #(.startsWith ^String % "name:") tags)))
    ;; the scan-limit for a client-side filtered query is 200000
    (is (= 200000 (:limit (first calls))))))

(deftest regex-name-does-not-push-name-tag
  (let [e    (entry {:qn "demo.core/foo" :project-id "s"})
        {:keys [calls]} (search-with [e] {:scope "s" :name-pattern "/^foo$/" :limit 10})]
    (let [tags (set (:tags (first calls)))]
      (is (not-any? #(.startsWith ^String % "name:") tags)))))

;; =============================================================================
;; ns-pattern filtering: prefix / glob / exact
;; =============================================================================

(deftest ns-prefix-matches-strict-descendants
  (let [e1 (entry {:qn "demo.core/f" :project-id "s"})
        e2 (entry {:qn "demo.core.sub/g" :project-id "s"})
        e3 (entry {:qn "other.core/h" :project-id "s"})
        {:keys [rows]} (search-with [e1 e2 e3] {:scope "s" :ns-pattern "demo.core" :limit 10})]
    (is (= ["demo.core.sub/g" "demo.core/f"] (vec (sort (map :qn rows)))))))

(deftest ns-exact-equals-pattern
  (let [e1 (entry {:qn "demo.core/f" :project-id "s"})
        e2 (entry {:qn "demo.core.sub/g" :project-id "s"})
        {:keys [rows]} (search-with [e1 e2] {:scope "s" :ns-pattern "=demo.core" :limit 10})]
    (is (= ["demo.core/f"] (vec (map :qn rows))))))

(deftest ns-glob-matches-wildcards
  (let [e1 (entry {:qn "demo.core/f" :project-id "s"})
        e2 (entry {:qn "demo.sub/g" :project-id "s"})
        e3 (entry {:qn "other.core/h" :project-id "s"})
        {:keys [rows]} (search-with [e1 e2 e3] {:scope "s" :ns-pattern "demo.*" :limit 10})]
    (is (= ["demo.core/f" "demo.sub/g"] (vec (sort (map :qn rows)))))))

;; =============================================================================
;; Dedup by (qn, scope): canonical-id wins, then prefer-file, then drop
;; =============================================================================

(deftest dedup-prefers-canonical-id
  (let [qn   "demo.core/f"
        canon (entry {:qn qn :project-id "s" :line 7 :canonical? true})
        older (entry {:qn qn :project-id "s" :line 99 :canonical? false
                      :file "/r/other/path.clj"})
        {:keys [rows]} (search-with [older canon] {:scope "s" :limit 10})]
    (is (= 1 (count rows)))
    (is (= 7 (:line (first rows))) "canonical wins, even when listed second")))

(deftest dedup-prefers-file-when-no-canonical
  (let [qn    "demo.core/f"
        nofile (entry {:qn qn :project-id "s" :file nil :line nil :canonical? false})
        hasfile (entry {:qn qn :project-id "s" :canonical? false})
        {:keys [rows]} (search-with [nofile hasfile] {:scope "s" :limit 10})]
    (is (= 1 (count rows)))
    (is (= "/r/src/demo/core.clj" (:file (first rows))))))

(deftest dedup-drops-fossils
  (let [qn   "demo.core/f"
        ;; two rows, neither canonical, neither with :file - a fossil
        f1 (entry {:qn qn :project-id "s" :file nil :line nil :canonical? false})
        f2 (entry {:qn qn :project-id "s" :file nil :line nil :canonical? false})
        {:keys [rows]} (search-with [f1 f2] {:scope "s" :limit 10})]
    (is (= [] rows) "a group with no canonical member and no :file is dropped")))

;; =============================================================================
;; Limit and truncation
;; =============================================================================

(deftest limit-caps-the-returned-rows
  (let [pool (map #(entry {:qn (str "demo.core/f" %) :project-id "s"}) (range 20))
        {:keys [rows]} (search-with pool {:scope "s" :limit 5})]
    (is (= 5 (count rows)))))

(deftest saturation-is-reported-as-truncated
  (let [;; the exact-name path has fetch-limit 10000; simulate saturation by
        ;; answering exactly that many rows (the test store honours :limit)
        e    (entry {:qn "demo.core/f" :project-id "s"})
        ;; override: store answers a synthetic count matching the limit
        calls (atom [])
        store (reify memory/IMemoryStore
                (query-entries [_ {:keys [limit]}]
                  (swap! calls conj limit)
                  (vec (repeat limit e))))
        {:keys [result]}
        (call-with-search-ports
         store
         #(let [{:keys [value]} (cerr/capture-run-results
                                 (fn [] (search/carto-search
                                         {:scope "s" :name-pattern "f" :limit 10})))]
            {:rows value :result (result-payload (cerr/result-of value))}))]
    (is (= 10000 (first @calls)) "cheap path's fetch limit")
    (is (true? (:truncated? result)) "scroll saturated -> :truncated? true")))

(deftest non-saturation-leaves-truncated-absent
  (let [e    (entry {:qn "demo.core/f" :project-id "s"})
        {:keys [result]} (search-with [e] {:scope "s" :limit 10})]
    (is (not (contains? result :truncated?)))))

;; =============================================================================
;; code-only? filter (already covered by trifecta - pin the seam)
;; =============================================================================

(deftest code-only-drops-edn-by-lang-tag
  (let [e1 (entry {:qn "demo.core/f" :project-id "s" :lang "clj"})
        e2 (entry {:qn "demo.deps.edn/k" :project-id "s" :lang "edn" :form "edn-entry"})
        {:keys [rows]} (search-with [e1 e2] {:scope "s" :code-only? true :limit 10})]
    (is (= ["demo.core/f"] (vec (map :qn rows))))))

;; =============================================================================
;; Blank name/ns filters treated as absent
;; =============================================================================

(deftest blank-filters-are-noops
  (let [e1 (entry {:qn "demo.core/f" :project-id "s"})
        e2 (entry {:qn "other.core/g" :project-id "s"})
        {:keys [rows calls]} (search-with [e1 e2] {:scope "s" :name-pattern "" :ns-pattern "" :limit 10})]
    (is (= 2 (count rows)))
    (let [tags (set (:tags (first calls)))]
      (is (not-any? #(.startsWith ^String % "name:") tags)))))

(deftest invalid-name-patterns-throw-before-the-query-budget
  (testing "name-pattern->pred compiles regexes on the caller thread, outside run-budgeted"
    (doseq [pattern ["/[/" "f(*"]]
      (is (thrown? java.util.regex.PatternSyntaxException
                   (search/carto-search {:scope "qh2b-no-such-scope"
                                         :name-pattern pattern :limit 1}))))))

(deftest scope-port-exceptions-throw-before-the-query-budget
  (testing "the installed :kg/resolve-project-id port is an existing boundary seam"
    (let [install! (requiring-resolve 'hive-carto.runtime.ports/install!)
          snapshot (requiring-resolve 'hive-carto.runtime.ports/snapshot)
          previous (snapshot)
          marker (ex-info "scope-resolution-sentinel" {:phase :collect})]
      (try
        (install! (assoc previous :kg/resolve-project-id (fn [_] (throw marker))))
        (is (thrown-with-msg? clojure.lang.ExceptionInfo
                              #"scope-resolution-sentinel"
                              (search/carto-search {:scope "s" :limit 1})))
        (finally (install! previous))))))

(deftest multi-scope-resolution-precedes-name-pattern-compilation
  (testing "the old let binding resolved every scope before compiling the name regex"
    (let [previous (ports/snapshot)
          marker (ex-info "multi-scope-resolution-sentinel" {:phase :collect})]
      (try
        (ports/install!
         (assoc previous
                :kg/resolve-project-id
                (fn [scope] (if (= "throwing-scope" scope) (throw marker) scope))))
        (let [thrown (try
                       (search/carto-search {:scopes ["a" "throwing-scope"]
                                             :name-pattern "/[/" :limit 1})
                       nil
                       (catch Throwable t t))]
          (is (identical? marker thrown)
              "scope ExceptionInfo wins over the later PatternSyntaxException"))
        (finally (ports/install! previous))))))
