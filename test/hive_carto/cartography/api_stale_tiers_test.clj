;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.api-stale-tiers-test
  "`carto stale` answers for BOTH tiers.

   `baseline.polyglot` already decides the foreign tier's staleness and `auto`
   already routes on it, but the two commands a human uses to ASK -- stale and
   status -- read only the Clojure hash namespace. On a mixed repo that makes
   stale report a clean scope while the Go side is stale, which is the
   silent-zero shape: nothing distinguishes `nothing changed` from `I did not
   look`.

   The polyglot read is injected here rather than stubbed globally, so these
   are pure assertions about the MERGE and the refusal, not about the store."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.api :as api]
            [hive-carto.cartography.scan.tags :as tags]
            [hive-carto.cartography.handlers.status-view :as sv]))

(deftest stale-reports-the-foreign-tier-beside-the-clojure-one
  (testing "the injected polyglot answer lands under :polyglot, untouched"
    (let [pg  {:strategy :warm-stale :total-tracked 98 :changed-count 3
               :stale-files [{:file "/repo/cmd/main.go" :change :modified}]
               :added-detection :ok}
          res (api/stale :scope "hive-carto" :polyglot-fn (constantly pg))]
      (is (= pg (:polyglot res)))
      (is (contains? res :total-tracked) "the Clojure tier stays at the top level")
      (is (contains? res :added-detection))))

  (testing "the two tiers are reported side by side, never summed"
    (let [res (api/stale :scope "hive-carto"
                         :polyglot-fn (constantly {:strategy :warm-stale
                                                   :changed-count 3}))]
      (is (not= (:changed-count res) (:changed-count (:polyglot res)))
          "a shared count would hide which tier is stale")
      (is (= 3 (:changed-count (:polyglot res)))))))

(deftest a-scope-that-cannot-be-read-refuses-rather-than-reporting-clean
  (testing ":unresolvable is not :warm-fresh"
    (let [res (api/polyglot-stale "/no/such/directory/anywhere")]
      (is (= :unresolvable (:strategy res)))
      (is (not (contains? res :changed-count))
          "a scope that could not be read reports no count at all")))

  (testing "a scope with no foreign source is :none, which is not :warm-fresh"
    ;; hive-carto is pure Clojure, so the foreign tier has nothing to index
    ;; here. `:none` says exactly that; `:warm-fresh` would claim a baseline
    ;; was compared and found current, and there is no baseline.
    (let [res (api/polyglot-stale "hive-carto")]
      (is (= :none (:strategy res)))
      (is (zero? (:total-tracked res 0)))))

  (testing "a blank scope falls back to the cwd scope, as the Clojure tier does"
    (is (keyword? (:strategy (api/polyglot-stale nil))))))

(deftest each-tier-is-counted-from-its-own-hash-namespace
  (testing "two reads, two DIFFERENT hash tags: never one namespace for both"
    ;; The tiers must not share a hash namespace: a Clojure `sync` forwards
    ;; every stale path to scan-files!, which would hand a .go file to the
    ;; Clojure parser. Counting them through one tag is the same mistake one
    ;; step earlier, and it would read as a plausible total.
    (let [seen  (atom [])
          stub  (fn [{:keys [hash-tag]}]
                  (swap! seen conj hash-tag)
                  (if (= hash-tag tags/polyglot-hash-tag)
                    {"a.go" "sha" "b.go" "sha"}
                    {"a.clj" "sha"}))
          res   (api/tracked-by-tier "hive-carto" {:hashes-fn stub})]
      (is (= 2 (count @seen)) "one read per tier")
      (is (= 2 (count (distinct @seen))) "the two reads use different tags")
      (is (some #{tags/polyglot-hash-tag} @seen)
          "the foreign tier is read from tags/polyglot-hash-tag")
      (is (= {:clojure 1 :polyglot 2} res))))

  (testing "a failed read is nil for that tier, never 0"
    (let [res (api/tracked-by-tier "hive-carto"
                                   {:hashes-fn (fn [{:keys [hash-tag]}]
                                                 (if hash-tag
                                                   (throw (ex-info "store down" {}))
                                                   {"a.clj" "sha"}))})]
      (is (= {:clojure 1 :polyglot nil} res))))

  (testing "a nil-scope refusal from the store degrades instead of throwing"
    (let [res (api/tracked-by-tier "hive-carto"
                                   {:hashes-fn (fn [_] (throw (ex-info "missing scope"
                                                                       {:type :carto/missing-scope})))})]
      (is (= {:clojure nil :polyglot nil} res)))))

(deftest idle-message-tells-a-durable-baseline-from-a-never-indexed-scope
  (is (re-find #"baseline for this scope: 10 Clojure file\(s\), 3 foreign"
               (sv/idle-message {:clojure 10 :polyglot 3})))
  (is (= "No scan has been run for this scope."
         (sv/idle-message {:clojure 0 :polyglot 0})))
  (is (re-find #"could not be read" (sv/idle-message {:clojure nil :polyglot 0}))
      "an unreadable tier is not reported as never indexed")
  (is (string? (sv/idle-message nil)) "total on nil"))

(deftest a-store-that-answers-nil-is-unreadable-not-empty
  ;; The entry-query layer already turns an unavailable store into nil, so the
  ;; exception guard in `tracked-by-tier` never fires and `count nil` is 0:
  ;; a scope with no readable store was reported as {:clojure 0 :polyglot 0},
  ;; the very "zero tracked" claim nil exists to deny.
  (testing "nil from the store is nil from the API, for both tiers"
    (is (= {:clojure nil :polyglot nil}
           (api/tracked-by-tier "hive-carto" {:hashes-fn (constantly nil)}))))

  (testing "an EMPTY answer is still 0: it ran and found nothing"
    (is (= {:clojure 0 :polyglot 0}
           (api/tracked-by-tier "hive-carto" {:hashes-fn (constantly {})}))))

  (testing "the tiers degrade independently"
    (let [res (api/tracked-by-tier "hive-carto"
                                   {:hashes-fn (fn [{:keys [hash-tag]}]
                                                 (when-not hash-tag {"a.clj" "sha"}))})]
      (is (= 1 (:clojure res)))
      (is (nil? (:polyglot res))))))

(deftest idle-message-keeps-an-unknown-tier-unknown
  (is (re-find #"1 Clojure file\(s\), unknown foreign"
               (sv/idle-message {:clojure 1 :polyglot nil}))
      "the tier that answered is still counted; the one with no answer is not 0")
  (is (re-find #"unknown Clojure file\(s\), 3 foreign"
               (sv/idle-message {:clojure nil :polyglot 3})))
  (is (string? (sv/idle-message {:clojure nil :polyglot nil})) "total on both unknown"))
