;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.resolve-cache-test
  "Card [CARTO-SCALE-T3b]: a qn resolution is reused only while it is provably
   current, and never after a store write or a file change it depends on."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.cartography.read-model :as rm]
            [hive-carto.cartography.worktree.file-mask :as file-mask]))

(use-fixtures :each (fn [t] (resolve/clear-qn-cache!) (try (t) (finally (resolve/clear-qn-cache!)))))

(defn- source-file
  "A source file whose mtime is well in the past (outside the racy window)."
  []
  (let [f (java.io.File/createTempFile "resolve-cache" ".clj")]
    (.deleteOnExit f)
    (spit f "(ns demo.core)\n(defn f [x] x)\n")
    (.setLastModified f (- (System/currentTimeMillis) 60000))
    (.getAbsolutePath f)))

(defn- stubs
  "Redefs for the store seams, counting queries. The entry lives in `entry-pid`."
  [calls file entry-pid]
  (let [entry {:id "e1" :project-id entry-pid
               :tags ["carto" "ns:demo.core" "qn:demo.core/f" (str "file:" file) "line:2"]}]
    {#'resolve/query-memory (fn [& _] (swap! calls inc) [entry])
     #'resolve/get-entry    (fn [_] entry)
     #'resolve/snippet->location (fn [_ _] {:file file :line 2 :col 1})
     #'resolve/canonical-pid (fn [p] p)}))

(defmacro ^:private with-stubs [bindings & body]
  `(with-redefs-fn ~bindings (fn [] ~@body)))

(deftest a-repeated-resolution-is-answered-from-the-cache
  (let [calls (atom 0) file (source-file)]
    (with-stubs (stubs calls file "demo")
      (is (= "e1" (:entry-id (resolve/resolve-qn-raw "demo.core/f" "demo"))))
      (is (= "e1" (:entry-id (resolve/resolve-qn-raw "demo.core/f" "demo"))))
      (is (= 1 @calls)))))

(deftest a-store-write-for-the-scope-invalidates
  (let [calls (atom 0) file (source-file)]
    (with-stubs (stubs calls file "demo")
      (resolve/resolve-qn-raw "demo.core/f" "demo")
      (rm/note-write! "demo")
      (resolve/resolve-qn-raw "demo.core/f" "demo")
      (is (= 2 @calls)))))

(deftest a-store-write-for-the-entrys-own-project-invalidates
  (testing "the qn resolved from a canonical alias; the entry's project is re-indexed"
    (let [calls (atom 0) file (source-file)]
      (with-stubs (merge (stubs calls file "demo")
                         {#'resolve/resolve-scope (fn [_] {:pid "demo" :scopes ["demo" "alias"]})})
        (resolve/resolve-qn-raw "demo.core/f" "demo")
        (rm/note-write! "demo")
        (resolve/resolve-qn-raw "demo.core/f" "demo")
        (is (= 2 @calls) "each read is ONE query over both spellings of the same scope")))))

(deftest a-write-to-an-unrelated-scope-does-not
  (let [calls (atom 0) file (source-file)]
    (with-stubs (stubs calls file "demo")
      (resolve/resolve-qn-raw "demo.core/f" "demo")
      (rm/note-write! "unrelated")
      (resolve/resolve-qn-raw "demo.core/f" "demo")
      (is (= 1 @calls)))))

(deftest a-changed-file-invalidates
  (let [calls (atom 0) file (source-file)]
    (with-stubs (stubs calls file "demo")
      (resolve/resolve-qn-raw "demo.core/f" "demo")
      (spit file "(ns demo.core)\n\n\n(defn f [x] x)\n")
      (.setLastModified (java.io.File. ^String file) (- (System/currentTimeMillis) 30000))
      (resolve/resolve-qn-raw "demo.core/f" "demo")
      (is (= 2 @calls) "line numbers from the old file must not be served"))))

(deftest a-file-inside-the-racy-window-is-not-cached
  (let [calls (atom 0) file (source-file)]
    (.setLastModified (java.io.File. ^String file) (System/currentTimeMillis))
    (with-stubs (stubs calls file "demo")
      (resolve/resolve-qn-raw "demo.core/f" "demo")
      (resolve/resolve-qn-raw "demo.core/f" "demo")
      (is (= 2 @calls)))))

(deftest a-miss-is-never-cached
  (let [calls (atom 0)]
    (with-stubs {#'resolve/query-memory (fn [& _] (swap! calls inc) [])
                 #'resolve/resolve-scope (fn [p] {:pid p :scopes [p]})
                 #'resolve/canonical-pid (fn [p] p)}
      (is (nil? (resolve/resolve-qn-raw "demo.core/none" "demo")))
      (resolve/resolve-qn-raw "demo.core/none" "demo")
      (is (= 4 @calls) "exact and namespace lookups on each miss, never a global fallback"))))

(deftest a-different-store-function-never-reads-another-answer
  (let [calls-a (atom 0) calls-b (atom 0) file (source-file)]
    (with-stubs (stubs calls-a file "demo")
      (resolve/resolve-qn-raw "demo.core/f" "demo"))
    (with-stubs (stubs calls-b file "demo")
      (resolve/resolve-qn-raw "demo.core/f" "demo"))
    (is (= 1 @calls-a))
    (is (= 1 @calls-b))))

(deftest one-name-queries-one-row-in-a-large-namespace
  (let [queried (atom [])
        fetched (atom [])
        rows (mapv (fn [i]
                     {:id (str i) :project-id "demo"
                      :tags ["carto" "ns:demo.core" (str "qn:demo.core/f" i)]
                      :content (str "(defn f" i " [] " i ")")})
                   (range 100))
        store (fn [{:keys [tags output-fields limit]}]
                (let [hits (into [] (comp (filter #(every? (set (:tags %)) tags))
                                          (take limit))
                                 rows)]
                  (swap! queried conj [tags (count hits) output-fields])
                  (if (seq output-fields)
                    (mapv #(select-keys % output-fields) hits)
                    (mapv #(dissoc % :content) hits))))]
    (with-redefs [resolve/try-resolve (constantly store)
                  resolve/get-entry (fn [id] (swap! fetched conj id) (get rows (parse-long id)))
                  resolve/resolve-scope (constantly {})
                  resolve/snippet->location (constantly nil)]
      (is (= (nth rows 73) (:snippet (resolve/resolve-qn-uncached "demo.core/f73" nil))))
      (is (= [["carto" "ns:demo.core" "qn:demo.core/f73"]]
             (mapv first @queried)))
      (is (= [1] (mapv second @queried)) "one name must not return 100 namespace rows")
      (is (= ["73"] @fetched)))))

(deftest legacy-namespace-lookup-on-an-exact-miss
  (let [queried (atom [])
        tagged {:id "f" :project-id "demo" :content "(defn f [] 1)"
                :tags ["carto" "ns:demo.core" "qn:demo.core/f"]}
        untagged (assoc tagged :id "legacy" :tags ["carto" "ns:demo.core"])
        store (fn [{:keys [tags output-fields] :as opts}]
                (swap! queried conj opts)
                (when (= ["carto" "ns:demo.core"] tags)
                  (mapv #(select-keys % output-fields) [untagged tagged])))]
    (with-redefs [resolve/try-resolve (constantly store)
                  resolve/resolve-scope (constantly {:pid "demo" :scopes ["demo"]})
                  resolve/canonical-pid identity
                  resolve/get-entry (fn [_] tagged)
                  resolve/snippet->location (constantly nil)]
      (is (= tagged (:snippet (resolve/resolve-qn-uncached "demo.core/f" "demo")))
          "The namespace scan still finds rows when the store cannot match the qn tag")
      (is (nil? (resolve/resolve-qn-uncached "demo.core/legacy" "demo"))
          "Rows actually missing a qn tag were never a match")
      (is (= [[:id :tags :project-id] [:id :tags :project-id]]
             (mapv :output-fields (take-nth 2 (rest @queried)))))
      (is (every? #(= "demo" (:project-id %)) @queried)))))

(deftest exact-query-preserves-worktree-and-duplicate-order
  (let [qn "demo.core/private->value!?"
        parent "demo"
        worktree "demo@feat/x"
        mk (fn [id pid file]
             {:id id :project-id pid
              :tags ["carto" "ns:demo.core" (str "qn:" qn) (str "file:" file) "vis:private"]})
        rows [(mk "shadowed" parent "/main/src/changed.clj")
              (mk "inherited" parent "/main/src/kept.clj")
              (mk "inherited-duplicate" parent "/main/src/kept.clj")
              (mk "own" worktree "/worktree/src/same.clj")
              (mk "shadowed-by-own-row" parent "/main/src/same.clj")
              (mk "unrelated" "other" "/other/src/kept.clj")]
        mask {:pid worktree :main-dir "/main" :worktree-dir "/worktree"
              :delta #{"src/changed.clj"}}
        queries (atom [])
        store (fn [{:keys [tags project-ids] :as opts}]
                (swap! queries conj opts)
                (filter #(and (contains? (set project-ids) (:project-id %))
                              (every? (set (:tags %)) tags)) rows))]
    (with-redefs [resolve/try-resolve (constantly store)
                  resolve/resolve-scope (constantly {:pid worktree :scopes [worktree parent]})
                  resolve/canonical-pid identity
                  file-mask/mask-for (constantly mask)
                  resolve/get-entry (constantly nil)
                  resolve/snippet->location (constantly nil)]
      (let [result (resolve/resolve-qn-uncached qn worktree)]
        (is (= "own" (:entry-id result)))
        (is (= ["own" "inherited" "inherited-duplicate"] (:entry-ids result)))
        (is (= [{:tags ["carto" "ns:demo.core" (str "qn:" qn)]
                 :limit 400 :project-ids [worktree parent]}] @queries))))))
