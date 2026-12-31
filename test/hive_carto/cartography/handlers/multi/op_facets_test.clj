;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.multi.op-facets-test
  "hive-test facets for the multi op grammar `handlers.multi.op`: properties
   that every spelling normalizes to a NormalizedOp or a GrammarError, that the
   three seeded spellings agree on the same command, and that `parse-ops`
   reads EDN and JSON text the same as the value; a golden over fixed
   spellings; mutation witnesses for `command-name`, `shared-defaults` and
   `parse-ops`. No contracts here: the ns defines IOpsDecoder (protocol ns,
   m/=> would re-mint dispatch on reload). Plain-data inputs only."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.golden :refer [deftest-golden]]
            [hive-test.mutation :refer [deftest-mutations]]
            [hive-carto.cartography.handlers.multi.op :as op]))

(def ^:private gen-command (gen/elements ["read-form" "patterns-list" "carto_search" "ns"]))
(def ^:private gen-params
  (gen/map (gen/elements [:qn :scope :limit :ns-pattern]) (gen/elements ["a/b" "x" 3 nil]) {:max-elements 3}))

(def ^:private gen-op
  (gen/one-of [gen-command
               (gen/fmap keyword gen-command)
               (gen/fmap symbol gen-command)
               (gen/let [c gen-command p gen-params] (assoc p :command c))
               (gen/let [c gen-command p gen-params] [c p])
               (gen/fmap vector gen-command)
               (gen/elements [nil 42 "" "  " {} [] [1 2] ["a" 7] {:qn "x"}])]))

(defn- normalized? [m]
  (or (and (string? (:error m)) (= #{:error} (set (keys m))))
      (and (string? (:command m)) (not (str/blank? (:command m))) (map? (:params m))
           (not (contains? (:params m) :command)) (not (contains? (:params m) :id)))))

;; PROPERTY: normalize is total: every op answers a NormalizedOp or a
;; GrammarError, never throws, and a NormalizedOp's params never carry the
;; :command / :id the grammar lifted out.
(defspec normalize-is-total 400
  (prop/for-all [o gen-op]
    (normalized? (op/normalize o))))

;; PROPERTY: the :map, :vector and :token spellings of one command agree.
(defspec spellings-agree 300
  (prop/for-all [c gen-command p gen-params]
    (let [m (op/normalize (assoc p :command c))
          v (op/normalize [c p])]
      (and (= c (:command m) (:command v) (:command (op/normalize c)) (:command (op/normalize (keyword c))))
           (= (:params m) (:params v))
           (= {} (:params (op/normalize c)))))))

;; PROPERTY: parse-ops reads EDN text exactly as it reads the value itself.
(defspec parse-ops-reads-edn-like-the-value 300
  (prop/for-all [ops (gen/vector (gen/let [c gen-command p gen-params] (assoc p :command c)) 1 4)]
    (= (op/parse-ops ops) (op/parse-ops (pr-str ops)) {:ops ops})))

;; PROPERTY: shared-defaults never leaks a control key and keeps every other.
(defspec shared-defaults-drops-only-control-keys 300
  (prop/for-all [ks (gen/vector (gen/elements (concat (seq op/control-keys) [:qn :scope :limit])) 0 6)]
    (let [params (zipmap ks (range))
          out (op/shared-defaults params)]
      (and (not-any? op/control-keys (keys out))
           (= (apply dissoc params op/control-keys) out)))))

(deftest-golden op-grammar-fixed-spellings
  "test/golden/carto/multi-op-fixed-spellings.edn"
  {:normalize (into (sorted-map)
                    (map (fn [[k o]] [k (op/normalize o)]))
                    {:map        {"command" "read-form" "qn" "a/b" "id" "x"}
                     :map-alias  {:command "read-form" :dry_run true}
                     :vector     ["read-form" {:qn "a/b" :id 1}]
                     :vector-bare [:patterns-list]
                     :vector-bad ["read-form" 1]
                     :token      "patterns-list"
                     :blank      "  "
                     :map-no-cmd {:qn "a/b"}})
   :parse (into (sorted-map)
                (map (fn [[k o]] [k (op/parse-ops o)]))
                {:edn-token "patterns-list"
                 :edn-vec   "[{:command \"ns\"}]"
                 :json-vec  "[{\"command\":\"ns\",\"qn\":\"a/b\"}]"
                 :lone-map  {:command "ns"}
                 :empty     []
                 :nil       nil
                 :garbage   "{"
                 :number    42})})

(defn- command-name-check []
  (is (= "a" (op/command-name " a ")))
  (is (= "a" (op/command-name :a)))
  (is (= "a" (op/command-name 'a)))
  (is (nil? (op/command-name "  ")))
  (is (nil? (op/command-name 7))))

(deftest-mutations command-name-mutants-caught
  hive-carto.cartography.handlers.multi.op/command-name
  [["no-trim"     (fn [x] (cond (string? x) (when-not (str/blank? x) x) (keyword? x) (name x) (symbol? x) (name x)))]
   ["blank-ok"    (fn [x] (cond (string? x) (str/trim x) (keyword? x) (name x) (symbol? x) (name x)))]
   ["kw-qualified" (fn [x] (cond (string? x) (let [s (str/trim x)] (when-not (str/blank? s) s)) :else (some-> x str)))]]
  command-name-check)

(defn- shared-check []
  (is (= {:qn "a"} (op/shared-defaults {:qn "a" :ops [] :command "multi" :parallel? true}))))

(deftest-mutations shared-defaults-mutants-caught
  hive-carto.cartography.handlers.multi.op/shared-defaults
  [["identity" identity]
   ["drops-all" (constantly {})]]
  shared-check)

(defn- parse-check []
  (is (= {:ops [{:command "ns"}]} (op/parse-ops "[{:command \"ns\"}]")))
  (is (= {:ops [{:command "ns"}]} (op/parse-ops {:command "ns"})) "a lone op is lifted")
  (is (contains? (op/parse-ops []) :error))
  (is (contains? (op/parse-ops 42) :error)))

(deftest-mutations parse-ops-mutants-caught
  hive-carto.cartography.handlers.multi.op/parse-ops
  [["no-lift"   (fn [o] (if (sequential? o) {:ops (vec o)} {:error "x"}))]
   ["no-decode" (fn [o] (cond (and (coll? o) (empty? o)) {:error "e"} (sequential? o) {:ops (vec o)} (map? o) {:ops [o]} :else {:error "x"}))]
   ["empty-ok"  (fn [o] {:ops (if (sequential? o) (vec o) [o])})]]
  parse-check)

(deftest decode-text-is-total
  (doseq [t ["" "{" "]" "nil" "[1" "{\"a\":"]]
    (is (or (nil? (op/decode-text t)) (contains? (op/decode-text t) :ok)) t))
  ;; other tests may register more; only the shipped two are pinned
  (is (every? (set (op/registered-decoders)) [:edn :json])))
