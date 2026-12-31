;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.carto.read.search-exact-name-fallback-test
  "CARTO-FINDNAME-SCOPE-COST.

   Measured 2026-10-23 on the live store, scope hive-carto (31741 rows):
   an exact find-name HIT answered in 2 ms, a MISS in 2458-3029 ms. The
   tagged `name:` query is selective either way; a miss then ran the
   untagged fallback, a fresh scroll of the WHOLE scope, on every call.

   The fallback on one scope bucket now reads the read model's catalog
   through a by-name index: one scroll per scope write, then a map get.

   Hermetic: `resolve/query-memory` and `resolve/resolve-scope` are stubbed."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.artisan.carto.read.search :as search]
            [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.cartography.read-model :as read-model]))

(use-fixtures :each (fn [t]
                      (read-model/clear!)
                      (binding [read-model/*stale-wait-ms* 60000] (t))
                      (read-model/clear!)))

(defn- entry
  ([nm] (entry nm true))
  ([nm name-tag?]
   {:id         (str "id-" nm)
    :project-id "s"
    :tags       (cond-> ["carto" "ns:demo.core" "form:defn" "vis:public"
                         (str "qn:demo.core/" nm) "lang:clj"
                         "file:/scope/s/src/demo/core.clj" "line:3"]
                  name-tag? (conj (str "name:" nm)))}))

(def ^:private corpus
  (into [(entry "untagged" false)] (map #(entry (str "f" %))) (range 200)))

(defn- recording-store
  "A store answering tagged queries by conjunctive tag match over `rows`,
   recording every call's tags."
  [calls rows]
  (fn [tags _ & {:as _opts}]
    (swap! calls conj (vec tags))
    (read-model/matching rows tags)))

(def ^:private stores
  "One store fn per `calls` atom: the read model keys its catalog by the
   store fn's identity, so a test reusing `calls` must reuse the fn."
  (memoize (fn [calls] (recording-store calls corpus))))

(defn- run [calls params]
  (with-redefs [resolve/query-memory  (stores calls)
                resolve/resolve-scope (fn [s] {:pid s :scopes [s]})]
    (let [{:keys [value]} (cerr/capture-run-results #(search/carto-search params))]
      {:rows value :result (cerr/result-of value)})))

(defn- whole-scope-scrolls [calls]
  (count (filter #(= ["carto"] %) @calls)))

(deftest a-repeated-miss-scrolls-the-scope-once
  (let [calls (atom [])]
    (dotimes [_ 5]
      (let [{:keys [rows result]} (run calls {:scope "s" :name-pattern "nope" :limit 10})]
        (is (= [] rows))
        (is (cerr/ok? result) "a miss on an answered scope is a complete answer")))
    (is (= 1 (whole-scope-scrolls calls))
        "five misses, one catalog scroll: the fallback is served from the index")))

(deftest an-untagged-entry-is-still-found-by-the-fallback
  (let [calls (atom [])
        {:keys [rows result]} (run calls {:scope "s" :name-pattern "untagged" :limit 10})]
    (is (= ["demo.core/untagged"] (mapv :qn rows)))
    (is (cerr/ok? result))))

(deftest the-fallback-keeps-the-other-tag-filters
  (let [calls (atom [])]
    (is (= ["demo.core/untagged"]
           (mapv :qn (:rows (run calls {:scope "s" :name-pattern "untagged"
                                        :form-type "defn" :limit 10})))))
    (is (= []
           (:rows (run calls {:scope "s" :name-pattern "untagged"
                              :form-type "defmacro" :limit 10}))))))

(deftest a-hit-never-touches-the-catalog
  (let [calls (atom [])
        {:keys [rows]} (run calls {:scope "s" :name-pattern "f7" :limit 10})]
    (is (= ["demo.core/f7"] (mapv :qn rows)))
    (is (zero? (whole-scope-scrolls calls)))))

(deftest a-write-to-the-scope-rebuilds-the-index
  (let [calls (atom [])]
    (run calls {:scope "s" :name-pattern "nope" :limit 10})
    (read-model/note-write! "s")
    (run calls {:scope "s" :name-pattern "nope" :limit 10})
    (is (= 2 (whole-scope-scrolls calls)))))

(deftest indexed-is-memoized-per-entries-vector
  (let [built (atom 0)
        key-fn (fn [e] (swap! built inc) (:k e))
        es     [{:k :a} {:k :b} {:k :a} {:k nil}]]
    (is (= {:a [{:k :a} {:k :a}] :b [{:k :b}]}
           (read-model/indexed ["p"] es ::t key-fn)))
    (read-model/indexed ["p"] es ::t key-fn)
    (is (= 4 @built) "the second read of the same vector is the memo")
    (testing "a different entries vector (a rebuilt catalog) rebuilds"
      (is (= {:c [{:k :c}]} (read-model/indexed ["p"] [{:k :c}] ::t key-fn))))))
