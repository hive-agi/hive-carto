;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.kg-queries-facets-test
  "hive-test facets for the edge-answer shaping of `handlers.kg-queries`:
   properties over its pure row algebra (`common-root`, `compact-rows`,
   `caller-namespaces`, `caller-namespace-split`, `coerce-edge-list`), a
   golden over a fixed row set, and mutation witnesses. The handler tests
   keep the KG-backed cases. Rows are plain data whose paths are strings
   under a made-up root: nothing is read from the host filesystem."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.golden :refer [deftest-golden]]
            [hive-test.mutation :refer [deftest-mutations]]
            [hive-carto.cartography.handlers.kg-queries :as kq]))

(def ^:private root "/carto-kgq-facets/proj/")

(def ^:private gen-file
  (gen/elements (concat (map #(str root %) ["src/a/b.clj" "src/a/c.clj" "src/d.clj" "test/t.clj"])
                        ["/elsewhere/x.clj" nil])))

(def ^:private gen-row
  (gen/let [ns (gen/elements ["a.b" "a.c" "d" "t" nil])
            nm (gen/elements ["f" "g"])
            file gen-file
            line (gen/one-of [(gen/return nil) (gen/choose 1 99)])
            st (gen/elements [nil :automated "automated" "quoted-symbol" :requiring-resolve])
            conf (gen/elements [nil 1.0 0.95 0.5])]
    (cond-> {:qn (if ns (str ns "/" nm) nm) :id (str "id-" nm)}
      file (assoc :file file) line (assoc :line line)
      st (assoc :source-type st) conf (assoc :confidence conf))))

;; PROPERTY: common-root is a directory prefix (ending in /) of every path.
(defspec common-root-prefixes-every-path 300
  (prop/for-all [paths (gen/vector (gen/such-that some? gen-file) 0 5)]
    (let [r (kq/common-root paths)]
      (or (nil? r)
          (and (str/ends-with? r "/") (every? #(str/starts-with? % r) paths))))))

;; PROPERTY: compact-rows keeps one row per input row, sorted by qn, and every
;; file it relativizes is restored by prefixing :root.
(defspec compact-rows-is-lossless-on-files 300
  (prop/for-all [rows (gen/vector gen-row 0 6)
                 anchor (gen/elements [nil root (subs root 0 (dec (count root))) "relative/x"])]
    (let [{out :rows r :root} (kq/compact-rows rows anchor)]
      (and (= (count rows) (count out))
           (= (map (comp str :qn) out) (sort (map (comp str :qn) rows)))
           (= (sort (keep :file rows))
              (sort (keep #(when-let [f (:file %)] (if (and r (not (str/starts-with? f "/"))) (str r f) f)) out)))
           (every? #(not (contains? % :source-type)) (filter #(= "quoted-symbol" (:kind %)) out))
           (every? #(< (:confidence %) 0.9) (filter :confidence out))))))

;; PROPERTY: the namespace split partitions caller-namespaces.
(defspec namespace-split-partitions-the-namespaces 300
  (prop/for-all [rows (gen/vector gen-row 0 8)]
    (let [{:keys [namespaces quoted-namespaces]} (kq/caller-namespace-split rows)]
      (and (= (kq/caller-namespaces rows) (vec (sort (concat namespaces quoted-namespaces))))
           (empty? (set/intersection (set namespaces) (set quoted-namespaces)))
           (every? (fn [ns] (every? #(= "quoted-symbol" (some-> (:source-type %) name))
                                    (filter #(str/starts-with? (str (:qn %)) (str ns "/")) rows)))
                   quoted-namespaces)))))

(def ^:private gen-edge
  (gen/one-of [(gen/let [f (gen/elements ["a/f" " b/g " "" nil 3])
                         t (gen/elements ["c/h" "d/i " "  " nil])
                         k (gen/elements [[:from :to] [:caller :callee] ["from" "to"]])]
                 (cond-> {} f (assoc (first k) f) t (assoc (second k) t)))
               (gen/tuple (gen/elements ["a/f" ""]) (gen/elements ["c/h" " "]))
               (gen/elements [nil 7 ["only"]])]))

;; PROPERTY: coerce-edge-list answers only trimmed, non-blank {:from :to}
;; string pairs, never more entries than it was given.
(defspec coerce-edge-list-only-clean-pairs 300
  (prop/for-all [v (gen/one-of [(gen/vector gen-edge 0 5) (gen/elements [nil "x" 3 {}])])]
    (let [out (kq/coerce-edge-list v)]
      (and (vector? out)
           (<= (count out) (if (sequential? v) (count v) 0))
           (every? (fn [{:keys [from to] :as e}]
                     (and (= #{:from :to} (set (keys e)))
                          (string? from) (string? to)
                          (not (str/blank? from)) (not (str/blank? to))
                          (= from (str/trim from)) (= to (str/trim to))))
                   out)))))

(def ^:private golden-rows
  [{:qn "a.b/f" :file (str root "src/a/b.clj") :line 3 :source-type :automated :confidence 1.0 :id "1"}
   {:qn "a.c/g" :file (str root "src/a/c.clj") :line 9 :source-type "quoted-symbol" :id "2"}
   {:qn "d/h" :file (str root "src/d.clj") :line 1 :source-type :requiring-resolve :confidence 0.5 :id "3"}
   {:qn "zz/missing" :id "zz/missing" :missing-entry? true}
   {:qn "bare" :file (str root "test/t.clj")}])

(deftest-golden edge-shaping-of-a-fixed-row-set
  "test/golden/carto/kg-queries-edge-shaping.edn"
  {:compact          (kq/compact-rows golden-rows)
   :compact-anchored (kq/compact-rows golden-rows root)
   :namespaces       (kq/caller-namespaces golden-rows)
   :split            (kq/caller-namespace-split golden-rows)
   :common-root      (kq/common-root (keep :file golden-rows))
   :edges            (kq/coerce-edge-list [{:from " a/f " :to "b/g"} {:caller "c/h" :callee "d/i"}
                                           {"from" "e/j" "to" "f/k"} ["g/l" "h/m"] ["x"] {:from "" :to "y"}])})

(defn- root-check []
  (is (= "/r/src/" (kq/common-root ["/r/src/a.clj" "/r/src/b/c.clj"])))
  (is (nil? (kq/common-root ["/a/x.clj" "/b/y.clj"])) "only / in common is no root")
  (is (nil? (kq/common-root []))))

(deftest-mutations common-root-mutants-caught
  hive-carto.cartography.handlers.kg-queries/common-root
  [["always-nil"   (constantly nil)]
   ["first-dir"    (fn [ps] (when (seq ps) (str (str/join "/" (butlast (str/split (first ps) #"/"))) "/")))]
   ["slash-root"   (fn [ps] (when (seq ps) "/"))]]
  root-check)

(defn- split-check []
  (is (= {:namespaces ["a"] :quoted-namespaces ["q"]}
         (kq/caller-namespace-split [{:qn "a/f" :source-type "quoted-symbol"} {:qn "a/g"}
                                     {:qn "q/h" :source-type :quoted-symbol} {:qn "bare"}]))))

(deftest-mutations namespace-split-mutants-caught
  hive-carto.cartography.handlers.kg-queries/caller-namespace-split
  [["all-real"   (fn [rows] {:namespaces (kq/caller-namespaces rows) :quoted-namespaces []})]
   ["any-quoted" (fn [rows] (let [q (set (keep #(when (:source-type %) (first (str/split (:qn %) #"/"))) rows))]
                              {:namespaces (vec (remove q (kq/caller-namespaces rows))) :quoted-namespaces (vec (sort q))}))]]
  split-check)

(defn- edge-check []
  (is (= [{:from "a/f" :to "b/g"} {:from "c/h" :to "d/i"}]
         (kq/coerce-edge-list [{:from " a/f" :to "b/g "} ["c/h" "d/i"] {:from "" :to "x"}]))))

(deftest-mutations coerce-edge-list-mutants-caught
  hive-carto.cartography.handlers.kg-queries/coerce-edge-list
  [["no-trim"  (fn [v] (vec (keep #(cond (map? %) (when (seq (:from %)) {:from (:from %) :to (:to %)})
                                         (sequential? %) {:from (first %) :to (second %)}) v)))]
   ["no-pairs" (fn [v] (vec (keep #(when (map? %) (when (seq (str/trim (:from %))) {:from (str/trim (:from %)) :to (str/trim (:to %))})) v)))]]
  edge-check)
