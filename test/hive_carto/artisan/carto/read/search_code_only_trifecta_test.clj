;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.search-code-only-trifecta-test
  "Trifecta for carto-search's `:code-only?` filter (kanban 20260808005848).

   Measured defect: every `.edn` map key is indexed as an addressable form, so
   an unfiltered enumeration spent its row budget on config data. Scope `hive`
   held 51098 EDN forms against 2503 code forms; the 5000-row cap admitted 225
   code forms and 2278 real ones reached no detector.

   `code-entry?` gets the trifecta (cases + golden + generative + mutations).
   The carto-search boundary gets stubbed deftests - `resolve/query-memory` and
   `resolve/resolve-scope` are injected, so no qdrant and no file IO."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.artisan.carto.read.search :as search]
            [hive-carto.cartography.path-anchor :as anchor]))

;; =============================================================================
;; Generators - tag vectors in the exact shape the live store writes
;; =============================================================================

(def ^:private gen-lang
  (gen/elements ["lang:clj" "lang:cljc" "lang:cljs" "lang:cljel" "lang:edn"]))

(def ^:private gen-form
  (gen/elements ["form:defn" "form:def" "form:defprotocol" "form:deftest"
                 "form:edn-entry" "form:edn-map" "form:edn-vector"
                 "form:edn-coordinate" "form:edn-file"]))

(def ^:private gen-tags
  "Some entries carry lang:, some form:, some neither - mirrors the live mix
   where ~11.5% predate lang provenance."
  (gen/let [lang (gen/one-of [(gen/return nil) gen-lang])
            form (gen/one-of [(gen/return nil) gen-form])
            nm   (gen/elements ["a" "b" "c"])]
    (into ["carto" (str "qn:acme.core/" nm)]
          (remove nil? [lang form]))))

(def ^:private gen-args (gen/tuple gen-tags))

;; =============================================================================
;; The predicate - exclusion, not inclusion
;; =============================================================================

(deftrifecta code-entry?
  hive-carto.artisan.carto.read.search/code-entry?
  {:golden-path "test/golden/carto/code-entry.edn"
   :apply?      true
   :cases
   {:edn-by-lang-and-form [["carto" "lang:edn" "form:edn-entry"]]
    :edn-by-form-only     [["carto" "form:edn-map"]]
    :edn-by-lang-only     [["carto" "lang:edn"]]
    :edn-coordinate       [["carto" "lang:edn" "form:edn-coordinate"]]
    :clj-defn             [["carto" "lang:clj" "form:defn"]]
    :cljc-protocol        [["carto" "lang:cljc" "form:defprotocol"]]
    ;; The load-bearing pair: pre-provenance entries declare neither tag.
    ;; A positive `lang:clj` filter would drop these silently - trading one
    ;; silent-loss defect for another.
    :legacy-untagged      [["carto" "qn:acme.old/g1" "vis:public"]]
    :empty-tags           [[]]}
   :gen       gen-args
   :pred      boolean?
   :num-tests 300
   :mutations
   [;; The mutation that matters: inclusion instead of exclusion. Killed only
    ;; by :legacy-untagged / :empty-tags.
    ["positive-lang-filter"
     (fn [tags] (= "clj" (resolve/extract-tag "lang:" tags)))]
    ["known-code-lang-whitelist"
     (fn [tags] (contains? #{"clj" "cljc" "cljs" "cljel"}
                           (resolve/extract-tag "lang:" tags)))]
    ;; Half-implementations: each ignores one of the two channels.
    ["lang-channel-only"
     (fn [tags] (not= "edn" (resolve/extract-tag "lang:" tags)))]
    ["form-channel-only"
     (fn [tags] (let [f (resolve/extract-tag "form:" tags)]
                  (not (and f (str/starts-with? f "edn-")))))]
    ["always-true"
     (fn [_] true)]]})

;; =============================================================================
;; Boundary - stubbed store, budget behaviour
;; =============================================================================

(defn- code-entry-at [i]
  {:id (str "code-" i) :project-id "hive-carto"
   :tags ["carto" "ns:acme.core" "form:defn" "vis:public"
          (str "qn:acme.core/f" i) (str "name:f" i) "lang:clj"
          "file:/repo/src/acme/core.clj" "line:1"]})

(defn- edn-entry-at [i]
  {:id (str "edn-" i) :project-id "hive-carto"
   :tags ["carto" "ns:acme.deps.edn" "form:edn-entry" "vis:public"
          (str "qn:acme.deps.edn/:aliases>:k" i) (str "name:k" i) "lang:edn"
          "file:/repo/deps.edn" "line:1"]})

(defn- tags-match? [entry tags]
  (let [ts (set (:tags entry))] (every? ts tags)))

(defn- search-with
  "Stub honours :limit in pool order, exactly as the qdrant scroll does -
   which is what makes the budget assertions below meaningful."
  [pool params]
  (with-redefs [resolve/query-memory
                (fn [tags _pid & {:keys [limit] :or {limit 200}}]
                  (into [] (comp (filter #(tags-match? % tags)) (take limit)) pool))
                resolve/resolve-scope
                (constantly {:pid "hive-carto" :scopes ["hive-carto"]})]
    ;; the stub scope's checkout is /repo, where its rows live
    (binding [anchor/*anchor* (reify anchor/IPathAnchor
                                (-root [_ _] "/repo")
                                (-exists? [_ _] true))
              search/*worktree-dirs* (constantly [])]
      (search/carto-search (merge {:scope "hive-carto"} params)))))

(defn- edn-row? [r] (= "/repo/deps.edn" (:file r)))

(deftest code-only-spends-the-budget-on-code
  (testing "the limit is filled with code even when EDN dominates scroll order"
    (doseq [[n-edn n-code lim] [[0 10 5] [300 10 5] [300 3 10] [5000 1 50]]]
      (let [pool (concat (map edn-entry-at (range n-edn)) (map code-entry-at (range n-code)))
            rows (search-with pool {:ns-pattern "" :code-only? true :limit lim})]
        (is (not-any? edn-row? rows) (str "EDN leaked with n-edn=" n-edn))
        (is (= (min lim n-code) (count rows))
            (str "budget not spent on code for n-edn=" n-edn " n-code=" n-code))))))

(deftest code-only-reaches-past-the-unfiltered-window
  (testing "a code form buried behind more EDN than the caller's limit is still found

   Post-hoc filtering cannot do this: the row never survives the scroll, which
   is why :code-only? trips client-filter-scan-max rather than filtering after."
    (let [pool (concat (map edn-entry-at (range 5000)) [(code-entry-at 1)])]
      (is (empty? (remove edn-row? (search-with pool {:ns-pattern "" :limit 50})))
          "precondition: unfiltered, the code row is invisible")
      (is (= ["acme.core/f1"]
             (map :qn (search-with pool {:ns-pattern "" :code-only? true :limit 50})))))))

(deftest code-only-never-invents-rows
  (testing "the filtered set is a subset of the unfiltered set"
    (let [pool (concat (map edn-entry-at (range 40)) (map code-entry-at (range 20)))
          all  (set (map :qn (search-with pool {:ns-pattern "" :limit 100000})))
          code (set (map :qn (search-with pool {:ns-pattern "" :code-only? true :limit 100000})))]
      (is (every? all code))
      (is (= 20 (count code))))))

(deftest default-is-unfiltered
  (testing "omitting :code-only? preserves the pre-existing result set"
    (let [pool (concat (map edn-entry-at (range 20)) (map code-entry-at (range 5)))
          rows (search-with pool {:ns-pattern "" :limit 100000})]
      (is (= 25 (count rows)))
      (is (= 20 (count (filter edn-row? rows)))))))
