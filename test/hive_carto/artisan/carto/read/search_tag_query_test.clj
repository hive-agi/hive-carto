;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.carto.read.search-tag-query-test
  "Regression lock for carto-search's tag-query path (kanban 20260712134452).

   Three defects locked here:
     1. silent fetch truncation — the client-side-filtered ns query scrolled a
        hardcoded 10000-row window, so scopes larger than that (hive-mcp holds
        18.6k carto points) dropped most matches arbitrarily.
     2. name-pattern was an exact-string matcher unless slash-delimited, so a
        match-everything `.*` zeroed the predicate AND pushed a bogus
        `name:.*` tag into the store filter.
     3. the multi-scope (`:scopes`) branch pushed raw scope strings as
        :project-ids without alias canonicalization.

   Hermetic: `resolve/query-memory` (and `resolve/resolve-scope`) are stubbed;
   no qdrant, no file IO (entries carry file:/line: tags)."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.artisan.carto.read.search :as search]
            [hive-carto.artisan.carto.read.search-locations :as locations]))

;; Roots are data, not the checkout's location (see search-locations).
(use-fixtures :each locations/hermetic-locations)

;; -----------------------------------------------------------------------------
;; Fixtures — tag shape mirrors the live store exactly
;; -----------------------------------------------------------------------------

(def ^:private grounding-ns "hive-mcp.knowledge-graph.grounding")

(defn- entry [nm vis]
  {:id         (str "id-" nm)
   :project-id "hive-mcp"
   :tags       ["carto"
                (str "ns:" grounding-ns)
                "form:defn"
                (str "vis:" vis)
                (str "qn:" grounding-ns "/" nm)
                (str "name:" nm)
                "lang:clj"
                "file:/home/charlie/PP/hive/hive-mcp/src/hive_mcp/knowledge_graph/grounding.clj"
                "line:131"]})

(def ^:private grounding-entries
  [(entry "reground-entry!"      "public")
   (entry "reground-batch!"      "public")
   (entry "backfill-grounding!"  "public")
   (entry "needs-regrounding?"   "public")
   (entry "reground-entry-impl"  "private")
   (entry "read-source-hash"     "private")])

(defn- filler [i]
  {:id         (str "filler-" i)
   :project-id "hive-mcp"
   :tags       ["carto"
                (str "ns:filler.pkg" (mod i 97))
                "form:defn"
                "vis:public"
                (str "qn:filler.pkg" (mod i 97) "/f" i)
                (str "name:f" i)
                "lang:clj"
                (str "file:/tmp/filler" i ".clj")
                "line:1"]})

(defn- tags-match? [entry tags]
  (let [ts (set (:tags entry))]
    (every? ts tags)))

(defn- stub-store
  "Returns [query-fn calls-atom]. `query-fn` mimics resolve/query-memory:
   filters `pool` by exact-tag conjunction, honors :limit exactly (like the
   qdrant scroll does), and records every call."
  [pool]
  (let [calls (atom [])]
    [(fn [tags _project-id & {:keys [limit project-ids] :or {limit 200}}]
       (swap! calls conj {:tags (vec tags) :limit limit :project-ids project-ids})
       (into [] (comp (filter #(tags-match? % tags)) (take limit)) pool))
     calls]))

(defn- qns [rows]
  (set (map :qn rows)))

;; -----------------------------------------------------------------------------
;; Bug 2 — name-pattern must not be exact-only
;; -----------------------------------------------------------------------------

(deftest name-pattern-match-all-does-not-zero-the-query
  (testing "a match-everything name-pattern must not zero a working ns query"
    (let [[q _] (stub-store grounding-entries)]
      (with-redefs [resolve/query-memory q
                    resolve/resolve-scope (constantly {:pid "hive-mcp" :scopes ["hive-mcp"]})]
        (let [rows (search/carto-search {:ns-pattern ".*grounding.*"
                                         :name-pattern ".*"
                                         :scope "hive-mcp"})]
          (is (= 6 (count rows)))
          (is (contains? (qns rows) (str grounding-ns "/reground-batch!"))))))))

(deftest bare-name-pattern-is-a-wildcard-glob
  (testing "`.*` and `reground.*` behave as wildcards, matching ns-pattern semantics"
    (let [[q _] (stub-store grounding-entries)]
      (with-redefs [resolve/query-memory q
                    resolve/resolve-scope (constantly {:pid "hive-mcp" :scopes ["hive-mcp"]})]
        (is (= 6 (count (search/carto-search {:name-pattern ".*" :scope "hive-mcp"}))))
        (is (= #{(str grounding-ns "/reground-entry!")
                 (str grounding-ns "/reground-batch!")
                 (str grounding-ns "/reground-entry-impl")}
               (qns (search/carto-search {:name-pattern "reground.*" :scope "hive-mcp"}))))))))

(deftest no-bogus-name-tag-pushed
  (testing "a wildcard name-pattern is never pushed to the store as a `name:` tag"
    (let [[q calls] (stub-store grounding-entries)]
      (with-redefs [resolve/query-memory q
                    resolve/resolve-scope (constantly {:pid "hive-mcp" :scopes ["hive-mcp"]})]
        (search/carto-search {:ns-pattern ".*grounding.*" :name-pattern ".*" :scope "hive-mcp"})
        (let [pushed (mapcat :tags @calls)]
          (is (seq @calls) "the store must actually have been queried")
          (is (not-any? #(= % "name:.*") pushed))
          (is (not-any? #(re-find #"^name:.*\*" %) pushed)))))))

(deftest literal-and-slash-regex-name-semantics-preserved
  (testing "a literal name stays exact AND keeps its server-side `name:` tag push"
    (let [[q calls] (stub-store grounding-entries)]
      (with-redefs [resolve/query-memory q
                    resolve/resolve-scope (constantly {:pid "hive-mcp" :scopes ["hive-mcp"]})]
        (let [rows (search/carto-search {:name-pattern "reground-batch!" :scope "hive-mcp"})]
          (is (= 1 (count rows)))
          (is (= #{(str grounding-ns "/reground-batch!")} (qns rows)))
          (is (some #(= % "name:reground-batch!") (mapcat :tags @calls))
              "exact names must still push the selective name: tag")))))
  (testing "slash-delimited regex still uses re-find"
    (let [[q _] (stub-store grounding-entries)]
      (with-redefs [resolve/query-memory q
                    resolve/resolve-scope (constantly {:pid "hive-mcp" :scopes ["hive-mcp"]})]
        (is (= 3 (count (search/carto-search {:name-pattern "/^reground/" :scope "hive-mcp"})))))))
  (testing "a metachar-bearing literal (no wildcard) stays exact"
    (let [[q _] (stub-store grounding-entries)]
      (with-redefs [resolve/query-memory q
                    resolve/resolve-scope (constantly {:pid "hive-mcp" :scopes ["hive-mcp"]})]
        (is (= 1 (count (search/carto-search {:name-pattern "needs-regrounding?" :scope "hive-mcp"}))))))))

;; -----------------------------------------------------------------------------
;; Bug 1 — the P0 lock: no silent truncation on a scope bigger than the old cap
;; -----------------------------------------------------------------------------

(deftest ns-pattern-survives-a-scope-larger-than-the-old-cap
  (testing "an 12k-point scope whose matches sit past row 10000 must still be found"
    (let [pool      (into (mapv filler (range 12000)) grounding-entries) ;; targets LAST
          calls     (atom [])
          saturating (fn [tags _pid & {:keys [limit] :or {limit 200}}]
                       (swap! calls conj {:tags (vec tags) :limit limit})
                       ;; honors :limit exactly, like a qdrant scroll window
                       (into [] (comp (filter #(tags-match? % tags)) (take limit)) pool))]
      (with-redefs [resolve/query-memory saturating
                    resolve/resolve-scope (constantly {:pid "hive-mcp" :scopes ["hive-mcp"]})]
        (let [rows (search/carto-search {:ns-pattern ".*grounding.*" :scope "hive-mcp"})]
          (is (= 6 (count rows)) "all 6 grounding forms must survive the scroll window")
          (is (every? #(>= (:limit %) 12006) @calls)
              "the client-side-filtered fetch must not use the old 10000 magic number"))))))

(deftest truncation-is-surfaced
  (testing "when the fetch saturates its ceiling, the result meta says so"
    ;; Shrink the scan ceiling to 20 so saturation is cheap to provoke.
    (let [pool (into (mapv filler (range 30)) grounding-entries)
          q    (fn [tags _pid & {:keys [limit] :or {limit 200}}]
                 (into [] (comp (filter #(tags-match? % tags)) (take limit)) pool))]
      (with-redefs-fn {#'resolve/query-memory q
                       #'resolve/resolve-scope (constantly {:pid "hive-mcp" :scopes ["hive-mcp"]})
                       #'search/client-filter-scan-max 20}
        (fn []
          (let [rows (search/carto-search {:ns-pattern ".*grounding.*" :scope "hive-mcp"})]
            (is (true? (:truncated? (:ok (cerr/result-of rows)))))))))))

(deftest non-saturating-fetch-is-not-flagged-truncated
  (let [[q _] (stub-store grounding-entries)]
    (with-redefs [resolve/query-memory q
                  resolve/resolve-scope (constantly {:pid "hive-mcp" :scopes ["hive-mcp"]})]
      (let [rows (search/carto-search {:ns-pattern ".*grounding.*" :scope "hive-mcp"})]
        (is (= 6 (count rows)))
        (is (nil? (:truncated? (:ok (cerr/result-of rows)))))))))

;; -----------------------------------------------------------------------------
;; Bug 3 — multi-scope must canonicalize before pushing :project-ids
;; -----------------------------------------------------------------------------

(deftest multi-scope-canonicalizes-path-scopes
  (testing ":scopes path form must resolve to the canonical project-id, like :scope does"
    (let [[q calls] (stub-store grounding-entries)]
      (with-redefs [resolve/query-memory q
                    resolve/resolve-scope (constantly {:pid "hive-mcp" :scopes ["hive-mcp"]})]
        (let [rows (search/carto-search {:scopes ["/home/charlie/PP/hive/hive-mcp"]
                                         :ns-pattern ".*grounding.*"})]
          (is (= ["hive-mcp"] (:project-ids (first @calls))))
          (is (= 6 (count rows)))
          (is (every? #(= "hive-mcp" (:scope %)) rows)))))))
