;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipes.vcs-refactor-trifecta-test
  "deftrifecta + scenario tests for `cartography.recipes.vcs-refactor/refactor!`
   (M3.6 transactional refactor unit).

   Surface under test orchestrates `apply-patch!` inside a Yggdrasil KG
   branch. Tests inject fakes for both layers so the suite runs on any
   workstation (no live Datahike, no Yggdrasil, no actual file edits).

   Scenarios pinned:
     - :preview-mode      → no branch, no apply, summary only
     - :degraded-mode     → versioning-unavailable + :degrade? true → plain apply
     - :branched-success  → branch!/apply/checkout/merge! all fire on happy path
     - :branched-failure  → apply-patch! returns r/err → KG checkout fires,
                            no merge, refactor branch left orphan
     - :preview-passthrough — apply-patch! preview shape preserved"
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-carto.cartography.recipes.vcs-refactor :as vcs]))

;; =============================================================================
;; Test doubles
;; =============================================================================

(defn- ok-apply
  "Stub apply-patch! that always returns r/ok."
  [_ {:keys [preview? scope]}]
  (r/ok (cond-> {:ops-executed 3 :files-changed ["a.clj"]
                 :verified?    true}
          preview? (assoc :preview? true :summary {:ops 3})
          scope    (assoc :scope scope))))

(defn- err-apply
  "Stub apply-patch! that returns r/err :verify-failed."
  [_ _opts]
  (r/err :verify-failed
         {:rollback-ok? true
          :detail       {:isomorphic? false
                         :broken-edges ["x/y → x/z"]}}))

(defn- record-vcs-calls
  "Build a versioning-fn stub that records calls into `events` atom and
   returns canned values. Returns the stub map suitable for `with-redefs`."
  [events available?]
  (let [branch-state (atom :main)]
    {:available?      (constantly available?)
     :get-system      (constantly (when available? :fake-system))
     :current-branch  (fn [] (swap! events conj [:current-branch]) @branch-state)
     :snapshot-id     (fn [] (swap! events conj [:snapshot-id]) "fake-snap-1")
     :branch!         (fn [name] (swap! events conj [:branch! name])
                        (reset! branch-state name) :ok)
     :checkout        (fn [name] (swap! events conj [:checkout name])
                        (reset! branch-state name) :ok)
     :merge!          (fn [src] (swap! events conj [:merge! src]) :ok)}))

(defn- with-vcs-stub
  "Run `body` with versioning-fn rebound to lookup `stub` keys."
  [stub body-fn]
  (with-redefs
    [vcs/versioning-fn
     (fn [sym]
       (case (name sym)
         "versioning-available?"  (:available? stub)
         "get-versioned-system"   (:get-system stub)
         "current-branch"         (:current-branch stub)
         "snapshot-id"            (:snapshot-id stub)
         "branch!"                (:branch! stub)
         "checkout"               (:checkout stub)
         "merge!"                 (:merge! stub)
         nil))]
    (body-fn)))

;; =============================================================================
;; Scenarios
;; =============================================================================

(deftest preview-mode-skips-vcs-and-returns-summary
  (testing ":preview? true never branches the KG"
    (let [events (atom [])
          stub   (record-vcs-calls events true)]
      (with-redefs [patch-apply/apply-patch! ok-apply]
        (with-vcs-stub stub
          #(let [res (vcs/refactor! :fake-patch {:preview? true})]
             (is (r/ok? res))
             (is (= :preview (:vcs-mode (:ok res))))
             (is (true? (-> res :ok :preview?))))))
      (is (= [] @events) "preview must not invoke any VCS primitive"))))

(deftest degraded-mode-runs-plain-apply-when-versioning-unavailable
  (testing "Yggdrasil unavailable + :degrade? true → plain apply-patch!"
    (let [events (atom [])
          stub   (record-vcs-calls events false)]
      (with-redefs [patch-apply/apply-patch! ok-apply]
        (with-vcs-stub stub
          #(let [res (vcs/refactor! :fake-patch {:scope "test-proj"})]
             (is (r/ok? res))
             (is (= :degraded (:vcs-mode (:ok res))))
             (is (= "test-proj" (:scope (:ok res))))))))))

(deftest degraded-mode-can-fail-fast-when-degrade-false
  (testing ":degrade? false → r/err :versioning-unavailable"
    (let [events (atom [])
          stub   (record-vcs-calls events false)]
      (with-redefs [patch-apply/apply-patch! ok-apply]
        (with-vcs-stub stub
          #(let [res (vcs/refactor! :fake-patch {:degrade? false})]
             (is (r/err? res))
             (is (= :versioning-unavailable (:error res)))))))))

(deftest branched-success-checkout-and-merge
  (testing "happy path: branch! → apply → checkout origin → merge! refactor"
    (let [events (atom [])
          stub   (record-vcs-calls events true)]
      (with-redefs [patch-apply/apply-patch! ok-apply]
        (with-vcs-stub stub
          #(let [res (vcs/refactor! :fake-patch
                                    {:branch :refactor/test-1
                                     :scope  "p"})
                 ev  @events]
             (is (r/ok? res))
             (is (= :branched (:vcs-mode (:ok res))))
             (is (= :refactor/test-1 (:refactor-branch (:ok res))))
             (is (= :main (:origin-branch (:ok res))))
             (is (= "fake-snap-1" (:origin-snapshot (:ok res))))
             ;; Order: capture origin → branch → checkout origin → merge
             (is (some #{[:current-branch]} ev))
             (is (some #{[:branch! :refactor/test-1]} ev))
             (is (some #{[:checkout :main]} ev))
             (is (some #{[:merge! :refactor/test-1]} ev))))))))

(deftest branched-failure-checkout-but-no-merge
  (testing "iso-fault: KG returned to origin, refactor branch left orphan"
    (let [events (atom [])
          stub   (record-vcs-calls events true)]
      (with-redefs [patch-apply/apply-patch! err-apply]
        (with-vcs-stub stub
          #(let [res (vcs/refactor! :fake-patch
                                    {:branch :refactor/bad-1
                                     :scope  "p"})
                 ev  @events]
             (is (r/err? res))
             (is (= :verify-failed (:error res)))
             (is (= :branched (:vcs-mode res)))
             (is (= :refactor/bad-1 (:refactor-branch res)))
             ;; Branch + checkout must fire …
             (is (some #{[:branch!  :refactor/bad-1]} ev))
             (is (some #{[:checkout :main]}          ev))
             ;; … but merge must NOT fire on failure
             (is (not (some (fn [e] (= :merge! (first e))) ev))
                 "failed refactor must not merge into mainline")))))))

(deftest minted-branch-name-is-fresh-each-call
  (testing "refactor-branch-name produces unique :refactor/<8hex> keywords"
    (let [a (vcs/refactor-branch-name)
          b (vcs/refactor-branch-name)]
      (is (keyword? a))
      (is (keyword? b))
      (is (not= a b))
      (is (= "refactor" (namespace a)))
      (is (= 8 (count (name a)))))))

(deftest result-with-vcs-meta-is-pure
  (testing "metadata decorator is pure and conditional"
    (let [base {:ops-executed 5}]
      (is (= base (#'vcs/result-with-vcs-meta base {})))
      (is (= (assoc base :refactor-branch :r/x :origin-branch :main
                    :origin-snapshot "abc" :vcs-mode :branched)
             (#'vcs/result-with-vcs-meta
              base
              {:branch :r/x :origin-branch :main
               :origin-snapshot "abc" :mode :branched}))))))
