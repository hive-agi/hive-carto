;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.staleness.stat-cache-facets-test
  "hive-test facets for the staleness cache `staleness.stat-cache`:
   properties over its pure snapshot algebra (`patch-snapshot`,
   `patch-snapshots`, `hash-removals`), a golden over a fixed snapshot map,
   and mutation witnesses for the patch rules. `stat-cache-test` keeps the
   file-hash / single-flight / loader lifecycle cases. Every input is plain
   data: no path here is read from the host filesystem."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.golden :refer [deftest-golden]]
            [hive-test.mutation :refer [deftest-mutations]]
            [hive-carto.cartography.scan.tags :as tags]
            [hive-carto.cartography.staleness.stat-cache :as sc]))

(def ^:private gen-file (gen/elements ["a.clj" "b.clj" "c.clj" "d/e.clj" "f.edn"]))
(def ^:private gen-sha (gen/elements ["s1" "s2" "s3"]))
(def ^:private gen-snap (gen/map gen-file gen-sha {:max-elements 5}))
(def ^:private gen-delta
  (gen/hash-map :upserts (gen/map gen-file gen-sha {:max-elements 3})
                :removed (gen/set gen-file {:max-elements 3})))

;; PROPERTY: a patched snapshot holds no removed file, holds every upsert that
;; was not also removed, and keeps every other file untouched.
(defspec patch-snapshot-applies-the-delta 300
  (prop/for-all [snap gen-snap {:keys [upserts removed] :as delta} gen-delta]
    (let [out (sc/patch-snapshot snap delta)]
      (and (not-any? #(contains? out %) removed)
           (every? (fn [[f s]] (or (contains? removed f) (= s (get out f)))) upserts)
           (every? (fn [[f s]] (or (contains? removed f) (contains? upserts f) (= s (get out f)))) snap)
           (set/subset? (set (keys out)) (set/union (set (keys snap)) (set (keys upserts))))))))

;; PROPERTY: an empty delta is the identity.
(defspec patch-snapshot-empty-delta-is-identity 200
  (prop/for-all [snap gen-snap]
    (= snap (sc/patch-snapshot snap {:upserts {} :removed #{}}))))

(def ^:private gen-scope (gen/elements ["p" "p@wt" "q" "p2"]))
(def ^:private gen-tier (gen/elements [tags/perfile-hash-tag tags/polyglot-hash-tag]))
(def ^:private gen-snapshots
  (gen/map (gen/tuple gen-scope gen-tier (gen/return ::loader))
           (gen/hash-map :at gen/nat :value gen-snap)
           {:max-elements 6}))

;; PROPERTY: patch-snapshots never touches a scope outside the written
;; family, drops every worktree of it, and a nil delta drops the whole family.
(defspec patch-snapshots-respects-the-family 300
  (prop/for-all [m gen-snapshots tier gen-tier delta (gen/one-of [(gen/return nil) gen-delta])]
    (let [out (sc/patch-snapshots m "p" tier delta)]
      (and (every? (fn [[[s :as k] v]] (or (#{"p" "p@wt"} s) (= v (get out k)))) m)
           (not-any? (fn [[s]] (= s "p@wt")) (keys out))
           (or delta (not-any? (fn [[s]] (= s "p")) (keys out)))
           (every? (fn [[[s t :as k] v]]
                     (or (not= s "p") (nil? delta)
                         (= (get out k)
                            (if (= t tier) (update v :value sc/patch-snapshot delta) v))))
                   m)))))

(def ^:private gen-entry
  (gen/let [id (gen/elements ["e1" "e2" "e3" "e4"])
            tier (gen/elements [tags/perfile-hash-tag tags/polyglot-hash-tag "other"])
            file (gen/one-of [(gen/return nil) gen-file])]
    {:id id :tags (cond-> [tier] file (conj (str "file:" file)))}))

;; PROPERTY: hash-removals names only deleted hash rows, each under the tier
;; tag the row carries.
(defspec hash-removals-only-deleted-hash-rows 300
  (prop/for-all [entries (gen/vector gen-entry 0 6)
                 deleted (gen/vector (gen/elements ["e1" "e2" "e3" "e4" "e9"]) 0 4)]
    (let [out (sc/hash-removals entries deleted)
          expected (set (for [{:keys [id tags]} entries
                              :let [tier (some sc/hash-tiers tags)
                                    file (some #(when (.startsWith ^String % "file:") (subs % 5)) tags)]
                              :when (and tier file (contains? (set deleted) id))]
                          [tier file]))]
      (and (set/subset? (set (keys out)) sc/hash-tiers)
           (= expected (set (for [[t fs] out f fs] [t f])))))))

(def ^:private golden-snapshots
  {["p" tags/perfile-hash-tag ::l]    {:at 1 :value {"a.clj" "s1" "b.clj" "s2"}}
   ["p" tags/polyglot-hash-tag ::l]   {:at 2 :value {"x.go" "s3"}}
   ["p@wt" tags/perfile-hash-tag ::l] {:at 3 :value {"a.clj" "s1"}}
   ["p2" tags/perfile-hash-tag ::l]   {:at 4 :value {"a.clj" "s9"}}
   ["q" tags/perfile-hash-tag ::l]    {:at 5 :value {"z.clj" "s0"}}})

(defn- printable [m]
  (into (sorted-map) (map (fn [[[s t _] v]] [[s t] v])) m))

(deftest-golden patch-snapshots-of-a-fixed-map
  "test/golden/carto/stat-cache-patch-snapshots.edn"
  {:patched (printable (sc/patch-snapshots golden-snapshots "p" tags/perfile-hash-tag
                                           {:upserts {"c.clj" "s4"} :removed #{"b.clj"}}))
   :dropped (printable (sc/patch-snapshots golden-snapshots "p" nil nil))
   :removals (into (sorted-map)
                   (sc/hash-removals [{:id "e1" :tags [tags/perfile-hash-tag "file:a.clj"]}
                                      {:id "e2" :tags [tags/polyglot-hash-tag "file:x.go"]}
                                      {:id "e3" :tags ["other" "file:y.clj"]}
                                      {:id "e4" :tags [tags/perfile-hash-tag]}]
                                     ["e1" "e2" "e3" "e4"]))})

(defn- patch-check []
  (is (= {"a.clj" "s1" "c.clj" "s4"}
         (sc/patch-snapshot {"a.clj" "s1" "b.clj" "s2"} {:upserts {"c.clj" "s4"} :removed #{"b.clj"}})))
  (is (= {"a.clj" "s9"}
         (sc/patch-snapshot {"a.clj" "s1"} {:upserts {"a.clj" "s9"} :removed #{}})) "an upsert overwrites")
  (is (= {} (sc/patch-snapshot {"a.clj" "s1"} {:upserts {"a.clj" "s9"} :removed #{"a.clj"}}))
      "a removal wins over an upsert of the same file"))

(deftest-mutations patch-snapshot-mutants-caught
  hive-carto.cartography.staleness.stat-cache/patch-snapshot
  [["ignores-removed" (fn [v {:keys [upserts]}] (merge v upserts))]
   ["ignores-upserts" (fn [v {:keys [removed]}] (apply dissoc v removed))]
   ["upserts-lose"    (fn [v {:keys [upserts removed]}] (apply dissoc (merge upserts v) removed))]]
  patch-check)

(defn- family-check []
  (let [m {["p" "hash" ::l] {:at 1 :value {"a" "1"}}
           ["p@wt" "hash" ::l] {:at 1 :value {"a" "1"}}
           ["px" "hash" ::l] {:at 1 :value {"a" "1"}}}
        out (sc/patch-snapshots m "p" "hash" {:upserts {"b" "2"} :removed #{}})]
    (is (= {"a" "1" "b" "2"} (get-in out [["p" "hash" ::l] :value])))
    (is (not (contains? out ["p@wt" "hash" ::l])) "a worktree snapshot is dropped")
    (is (contains? out ["px" "hash" ::l]) "a prefix-sibling scope is not family")))

(deftest-mutations patch-snapshots-mutants-caught
  hive-carto.cartography.staleness.stat-cache/patch-snapshots
  [["keeps-worktrees" (fn [m _ _ _] m)]
   ["drops-all"       (fn [_ _ _ _] {})]]
  family-check)

(deftest single-flight-shares-and-forgets
  (let [calls (atom 0)]
    (is (= 1 (sc/single-flight ::k #(swap! calls inc))))
    (is (= 2 (sc/single-flight ::k #(swap! calls inc))) "nothing is cached once the flight lands"))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"boom"
                        (sc/single-flight ::k2 #(throw (ex-info "boom" {}))))))
