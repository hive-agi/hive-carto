;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.cross-dup-test
  "Tests for the :cross-dup detector: the pure join of per-scope shape rows,
   per-scope failure isolation through an injected collector, and its
   registration."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.detectors.all]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.detectors.cross-dup :as xd]
            [hive-carto.cartography.detectors.struct-dup :as sd]
            [hive-carto.cartography.handlers.detectors :as h]))

(defn- entry
  "A hydrated entry as struct-dup's `source->entry` answers it."
  [qn file line src]
  (sd/source->entry {:qn qn :file file :line line} src))

(def ^:private three-line-a "(defn resolve-deps\n  [m]\n  (reduce-kv (fn [a k v] (assoc a k v)) {} m))")
(def ^:private three-line-b "(defn resolve-all\n  [r]\n  (reduce-kv (fn [x y z] (assoc x y z)) {} r))")
(def ^:private one-liner   "(defn f [x] (inc x))")
(def ^:private one-liner-b "(defn g [y] (inc y))")

(def ^:private by-scope
  {"repo-a" [(entry "a.init/resolve-deps" "/w/repo-a/src/a/init.clj" 10 three-line-a)
             (entry "a.util/f" "/w/repo-a/src/a/util.clj" 3 one-liner)]
   "repo-b" [(entry "b.init/resolve-all" "/w/repo-b/src/b/init.clj" 20 three-line-b)
             (entry "b.util/g" "/w/repo-b/src/b/util.clj" 5 one-liner-b)]
   "repo-c" [(entry "c.init/resolve-deps" "/w/repo-c/src/c/init.clj" 7 three-line-a)
             (entry "c.init-test/resolve-deps" "/w/repo-c/test/c/init_test.clj" 7 three-line-a)]})

(deftest scope-rows-tag-every-entry-with-scope-and-hash
  (let [rows (xd/scope-rows "repo-a" (get by-scope "repo-a"))]
    (is (= #{"repo-a"} (set (map :scope rows))))
    (is (every? integer? (map :hash rows)))
    (is (not-any? :form rows) "rows drop the parsed form")
    (is (= [3 1] (mapv :lines rows)))))

(deftest join-keeps-shapes-that-span-min-repos
  (let [rows     (mapcat (fn [[s es]] (xd/scope-rows s es)) by-scope)
        clusters (xd/join-by-shape rows {})]
    (testing "defaults: 2 repos, 3 lines, tests excluded"
      (is (= 1 (count clusters)))
      (let [c (first clusters)]
        (is (= 3 (:repos c)))
        (is (= 3 (:copies c)))
        (is (= 3 (:lines c)))
        (is (= 27 (:score c)) "repos x copies x lines")
        (is (= #{"a.init/resolve-deps" "b.init/resolve-all" "c.init/resolve-deps"}
               (set (map :qn (:members c)))))
        (is (every? #(every? % [:scope :qn :file :line :lines]) (:members c)))))
    (testing ":include-tests admits the test copy"
      (is (= 4 (:copies (first (xd/join-by-shape rows {:include-tests true}))))))
    (testing ":min-lines 1 with :min-nodes 0 admits the one-line shape"
      (is (= 2 (count (xd/join-by-shape rows {:min-lines 1 :min-nodes 0})))))
    (testing ":min-repos 4 admits nothing"
      (is (= [] (xd/join-by-shape rows {:min-repos 4}))))))

(deftest one-repository-is-not-a-cross-repository-duplicate
  (let [rows (xd/scope-rows "repo-a" [(entry "a/x" "/w/repo-a/src/a.clj" 1 three-line-a)
                                      (entry "a/y" "/w/repo-a/src/b.clj" 1 three-line-b)])]
    (is (= [] (xd/join-by-shape rows {})))))

(deftest ranking-is-repos-x-copies-x-lines
  (let [big   "(defn h\n  [a b]\n  (let [c (+ a b)]\n    (* c c)))"
        rows  (concat (xd/scope-rows "r1" [(entry "r1/h" "/w/r1/src/h.clj" 1 big)
                                           (entry "r1/d" "/w/r1/src/d.clj" 9 three-line-a)])
                      (xd/scope-rows "r2" [(entry "r2/h" "/w/r2/src/h.clj" 1 big)
                                           (entry "r2/d" "/w/r2/src/d.clj" 9 three-line-a)]))
        [top next-one] (xd/join-by-shape rows {})]
    (is (= 16 (:score top)))
    (is (= 12 (:score next-one)))))

(deftest a-failing-scope-is-reported-not-thrown
  (let [collect (fn [scope]
                  (case scope
                    "boom"  (throw (ex-info "index unavailable" {}))
                    "empty" []
                    (get by-scope scope)))
        {:keys [clusters failures]}
        (xd/cross-dup {:scopes ["repo-a" "boom" "repo-c" "empty"]} collect)]
    (is (= 1 (count clusters)))
    (is (= #{"repo-a" "repo-c"} (set (map :scope (:members (first clusters))))))
    (is (= [{:scope "boom" :reason :collect-failed :error "index unavailable"}
            {:scope "empty" :reason :no-defns}]
           failures))))

(deftest clusters-become-detector-rows-anchored-in-the-asked-scope
  (let [{:keys [clusters]} (xd/cross-dup {:scopes (vec (keys by-scope))} by-scope)
        rows               (xd/clusters->results clusters {:scope "repo-c"})
        r                  (first rows)]
    (is (= 1 (count rows)))
    (is (= "c.init/resolve-deps" (:qn r)) "anchored on the member of :scope")
    (is (= "/w/repo-c/src/c/init.clj" (:file r)))
    (is (= 7 (:line r)))
    (is (<= 0.0 (:confidence r) 1.0))
    (is (= 27 (:score r)))
    (is (re-find #"3 repositories" (:reason r)))
    (testing "without a member in :scope the first member anchors the row"
      (is (= "a.init/resolve-deps"
             (:qn (first (xd/clusters->results clusters {:scope "elsewhere"}))))))))

(def ^:private big-src "(defn h\n  [a b]\n  (let [c (+ a b)]\n    (* c c)))")

(defn- node-count
  "Nodes of the struct-dup shape of the form `src` reads as."
  [src]
  (count (tree-seq coll? seq (sd/shape-of (read-string src)))))

(deftest rows-pin-to-the-member-under-the-scope-root
  (let [by-scope* (-> by-scope
                      (update "repo-a" conj (entry "a.h/h" "/w/repo-a/src/a/h.clj" 1 big-src))
                      (update "repo-b" conj (entry "b.h/h" "/w/repo-b/src/b/h.clj" 1 big-src))
                      (update "repo-c" conj (entry "c.h/h" "/w/repo-c/src/c/h.clj" 1 big-src)))
        {:keys [clusters]} (xd/cross-dup {:scopes (vec (keys by-scope*))} by-scope*)
        rows               (xd/clusters->results clusters {:scope "/w/repo-c"})
        kept               (h/rows-in-scope "/w/repo-c" rows {:root-fn (constantly "/w/repo-c")})]
    (testing "a full-path :scope over project-name :scopes keeps every cluster"
      (is (= 2 (count clusters)))
      (is (= 2 (count (:rows kept))))
      (is (= {} (:dropped kept)))
      (is (every? #(.startsWith ^String (:file %) "/w/repo-c/") rows)))
    (testing "a trailing slash names the same root"
      (is (every? #(.startsWith ^String (:file %) "/w/repo-c/")
                  (xd/clusters->results clusters {:scope "/w/repo-c/"}))))
    (testing "a resolved :scope-root pins a project-name :scope"
      (is (every? #(.startsWith ^String (:file %) "/w/repo-b/")
                  (xd/clusters->results clusters {:scope "repo-b" :scope-root "/w/repo-b"}))))
    (testing "a parent directory anchors on the first member"
      (is (= 2 (count (xd/clusters->results clusters {:scope "/w"})))))))

(deftest min-nodes-drops-small-shapes
  (let [tiny   "(defn tiny\n  [x]\n  (inc\n    x))"
        tiny-n (node-count tiny)
        rows   (concat (xd/scope-rows "r1" [(entry "r1/t" "/w/r1/src/t.clj" 1 tiny)
                                            (entry "r1/d" "/w/r1/src/d.clj" 9 three-line-a)])
                       (xd/scope-rows "r2" [(entry "r2/t" "/w/r2/src/t.clj" 1 tiny)
                                            (entry "r2/d" "/w/r2/src/d.clj" 9 three-line-a)]))
        names  (fn [opts] (set (map (comp :qn first :members) (xd/join-by-shape rows opts))))]
    (is (< tiny-n 15 (node-count three-line-a)))
    (testing "rows carry the node count of their shape"
      (is (= #{tiny-n (node-count three-line-a)} (set (map :nodes rows)))))
    (testing "default 15 drops the small shape"
      (is (= #{"r1/d"} (names {}))))
    (testing "explicit 0 keeps it"
      (is (= #{"r1/d" "r1/t"} (names {:min-nodes 0}))))
    (testing "the bound is inclusive"
      (is (= #{"r1/d" "r1/t"} (names {:min-nodes tiny-n})))
      (is (= #{"r1/d"} (names {:min-nodes (inc tiny-n)}))))
    (testing "clusters report their node count"
      (is (= (node-count three-line-a) (:nodes (first (xd/join-by-shape rows {}))))))))

(deftest params-become-options
  (is (= {:scopes ["a"] :min-repos 2 :min-lines 3 :min-nodes 15 :include-tests false}
         (xd/params->opts {:scopes ["a"]})))
  (is (= 0 (:min-nodes (xd/params->opts {:scopes ["a"] :min-nodes 0}))))
  (is (= 0 (:min-nodes (xd/params->opts {:scopes ["a"] :min-nodes "0"}))))
  (is (= 20 (:min-nodes (xd/params->opts {:scopes ["a"] :min-nodes "20"}))))
  (is (= 15 (:min-nodes (xd/params->opts {:scopes ["a"] :min-nodes -3}))))
  (is (= 15 (:min-nodes (xd/params->opts {:scopes ["a"] :min-nodes "many"}))))
  (is (= 4 (:min-repos (xd/params->opts {:scopes ["a"] :min-repos 4}))))
  (is (true? (:include-tests (xd/params->opts {:scopes ["a"] :include-tests "true"})))))

(deftest scope-failures-are-returned-when-no-cluster-survives
  (let [collect (fn [scope]
                  (case scope
                    "boom"   (throw (ex-info "index unavailable" {}))
                    "repo-a" (get by-scope "repo-a")))
        {:keys [clusters failures files]}
        (xd/cross-dup {:scopes ["repo-a" "boom"]} collect)
        rows (xd/clusters->results clusters {:scope "/w/repo-a" :files files} failures)]
    (is (= [] clusters))
    (is (= 1 (count rows)))
    (is (= failures (:scope-failures (first rows))))
    (is (= "/w/repo-a/src/a/init.clj" (:file (first rows))) "anchored under the scope root")
    (is (re-find #"boom" (:reason (first rows)))))
  (testing "no failure and no cluster is an empty answer"
    (is (= [] (xd/clusters->results [] {:scope "/w/repo-a"} [])))))

(deftest run-fn-without-scopes-is-empty
  (is (= [] (xd/run-fn {})))
  (is (= [] (xd/run-fn {:scopes []}))))

(deftest cross-dup-is-registered
  (let [entry (detectors/get-detector :cross-dup)]
    (is (some? entry))
    (is (= "cross-dup" (:name entry)))
    (is (= :score (:rank-by entry)))
    (is (= #{:scope :scopes :min-repos :min-lines :min-nodes :include-tests}
           (:params-keys (detectors/detector-footprint :cross-dup))))
    (is (contains? (into #{} (map :name) (detectors/list-detectors)) "cross-dup"))))
