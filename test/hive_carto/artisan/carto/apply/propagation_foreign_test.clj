;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.propagation-foreign-test
  "`index-file-now!` is a SEQUENCING BOUNDARY: create-file returns it, and the
   caller's next qn operation trusts it. These cases hold it to that claim for
   a file the Clojure outliner cannot read.

   The defect they pin: the Clojure outliner parses a .go file into forms that
   all have `:name` nil, every one is dropped, `failed` is therefore empty, and
   the boundary reported `:ok? true` with `:forms-indexed 0` — a file on disk
   that no qn resolves, announced as success."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.artisan.carto.apply.propagation :as prop]
            [hive-carto.artisan.carto.apply.propagation.common :as common]
            [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.lang.stub-tier :as stub]
            [hive-carto.cartography.lang.tier :as lang-tier]
            [hive-carto.cartography.scan.polyglot.tier-analyzer :as tier-analyzer]))

(def ^:private go-ish "/tmp/acme/internal/probe/probe.toy")

(defn- leg-report
  "What `foreign-ops/polyglot-reindex!` answers: a LegReport wrapping the
   polyglot scan's own report."
  [forms]
  {:strategy :cold
   :indexed? true
   :report   {:provider :toy :files 8 :forms forms :entries forms
              :edges-committed 0 :edges-dropped 0 :warnings []}})

(defmacro ^:private with-foreign-tier
  "Route every path to the toy tier."
  [& body]
  `(with-redefs [lang-tier/any-tier?          (constantly true)
                 lang-tier/tier-for-path      (fn [~'_] (stub/toy-tier))
                 tier-analyzer/indexes?       (constantly true)
                 carto-config/resolve-scope-or-pwd (constantly "acme")]
     ~@body))

;; =============================================================================
;; The foreign arm
;; =============================================================================

(deftest a-foreign-file-is-indexed-through-its-tier-not-the-clojure-outliner
  (with-foreign-tier
    (let [scanned (atom ::never)
          result  (prop/index-file-now!
                   {:file     go-ish
                    :scope    "acme"
                    :scan-fn  (fn [scope] (reset! scanned scope) (leg-report 38))
                    :count-fn (fn [_ _] 3)})]
      (testing "the foreign scan ran, for this scope"
        (is (= "acme" @scanned)))
      (testing "the answer names the arm that produced it"
        (is (true? (:ok? result)))
        (is (= :foreign-module (:mode result)))
        (is (= :toy (:language result))))
      (testing ":forms-indexed counts rows for THIS file, not the scan total"
        (is (= 3 (:forms-indexed result)))
        (is (= 38 (get-in result [:module :forms])))))))

(deftest a-scan-that-did-not-run-is-reported-as-such-not-as-zero-rows
  (testing "an unresolvable scope degrades the leg, and the arm says so"
    (with-foreign-tier
      (let [counted (atom false)
            result  (prop/index-file-now!
                     {:file     go-ish
                      :scope    "acme"
                      :scan-fn  (constantly {:strategy :none
                                             :reason   :unresolvable-scope})
                      :count-fn (fn [_ _] (reset! counted true) 7)})]
        (is (false? (:ok? result)))
        (is (re-find #"did not run" (:error result)))
        (is (re-find #"unresolvable-scope" (:error result)))
        (is (false? @counted)
            "a scan that never ran is not asked how many rows it produced")))))

(deftest an-unresolvable-scope-is-retried-from-the-files-own-anchor
  (testing "the anchor canonicalizes to the same key: one retry, and it is verified"
    (with-foreign-tier
      (with-redefs [carto-config/worktree-of-path    (constantly {:worktree-dir "/tmp/acme-wt"})
                    carto-config/canonical-project-id (fn [s] (if (= s "/tmp/acme-wt") "acme" s))]
        (let [scanned (atom [])
              result  (prop/index-file-now!
                       {:file     go-ish
                        :scope    "acme"
                        :scan-fn  (fn [scope]
                                    (swap! scanned conj scope)
                                    (if (= scope "acme")
                                      {:strategy :none :reason :unresolvable-scope}
                                      (leg-report 5)))
                        :count-fn (fn [_ _] 2)})]
          (is (= ["acme" "/tmp/acme-wt"] @scanned) "exactly one retry, from the anchor")
          (is (true? (:ok? result)))
          (is (true? (:verified? result)))
          (is (= 2 (:forms-indexed result)))
          (is (= [{:scope "acme" :indexed? false :reason :unresolvable-scope}
                  {:scope "/tmp/acme-wt" :indexed? true}]
                 (:searched result))
              "every scope tried is reported, in order"))))))

(deftest an-anchor-under-another-identity-is-not-scanned
  (testing "rows written under a different key would not answer a read of this scope"
    (with-foreign-tier
      (with-redefs [carto-config/worktree-of-path    (constantly {:worktree-dir "/tmp/other"})
                    carto-config/canonical-project-id (constantly "other")]
        (let [scanned (atom [])
              result  (prop/index-file-now!
                       {:file     go-ish
                        :scope    "acme"
                        :scan-fn  (fn [scope]
                                    (swap! scanned conj scope)
                                    {:strategy :none :reason :unresolvable-scope})
                        :count-fn (fn [_ _] 9)})]
          (is (= ["acme"] @scanned))
          (is (false? (:ok? result)))
          (is (false? (:verified? result)))
          (is (= {:scope "/tmp/other" :indexed? false :reason :identity-mismatch
                  :identity "other"}
                 (second (:searched result))))
          (is (re-find #"searched acme \(unresolvable-scope\), /tmp/other \(identity-mismatch\)"
                       (:error result))))))))

(deftest the-clojure-outliner-is-never-consulted-for-a-foreign-file
  (with-foreign-tier
    (with-redefs [common/get-outline
                  (fn [_] (throw (ex-info "outliner must not run" {})))]
      (is (true? (:ok? (prop/index-file-now!
                        {:file     go-ish
                         :scope    "acme"
                         :scan-fn  (fn [_] (leg-report 38))
                         :count-fn (fn [_ _] 1)})))))))

(deftest a-scan-that-produced-no-row-for-the-file-is-not-ok
  (testing "the scope indexed, but nothing landed for this file (which a root holds)"
    (with-foreign-tier
      (let [result (prop/index-file-now!
                    {:file     go-ish
                     :scope    "acme"
                     :scan-fn  (fn [_] (leg-report 38))
                     :count-fn (fn [_ _] 0)
                     :roots-fn (constantly ["/tmp/acme"])})]
        (is (false? (:ok? result)))
        (is (zero? (:forms-indexed result)))
        (is (re-find #"NOT resolvable by qn" (:error result)))
        (is (re-find (re-pattern go-ish) (:error result))
            "the error names the file the caller asked about")))))

;; =============================================================================
;; The Clojure arm: the same false green, reached the other way
;; =============================================================================

(deftest an-outline-that-names-no-form-is-refused-not-reported-ok
  (testing "21 forms, none with a name — what the outliner answers for Go"
    (with-redefs [lang-tier/any-tier? (constantly false)
                  common/get-outline  (fn [_] {:ns nil
                                               :forms (repeat 21 {:name nil
                                                                  :type :other
                                                                  :line 1})})]
      (let [result (prop/index-file-now! {:file "/tmp/acme/x.go" :scope "acme"})]
        (is (false? (:ok? result))
            "a whole-file pass that named no form is not a success")
        (is (zero? (:forms-indexed result)))
        (is (re-find #"named no form" (:error result)))
        (is (re-find #"NOT resolvable by qn" (:error result)))))))

(deftest an-incremental-pass-that-matches-nothing-is-not-a-barren-file
  (testing ":stale-forms naming a form this file lacks is a no-op, not a defect"
    (with-redefs [lang-tier/any-tier? (constantly false)
                  common/get-outline  (fn [_] {:ns "acme.x"
                                               :forms [{:name "present" :type :defn :line 1}]})]
      (let [result (prop/index-file-now! {:file        "/tmp/acme/x.clj"
                                          :scope       "acme"
                                          :stale-forms ["absent"]})]
        (is (true? (:ok? result)))
        (is (zero? (:forms-indexed result)))
        (is (nil? (:error result)))))))
