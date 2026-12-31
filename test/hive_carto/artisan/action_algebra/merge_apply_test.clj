;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.action-algebra.merge-apply-test
  "CARTO-RBT-A2 — orchestration of the effectful merge gate. The disk round-trip
   of `verify-merge!` is validated live (nREPL); here we stub it to pin down
   `gate-merge!`'s decision mapping and the apply-failed path, plus the pure
   non-:auto pass-through and caller-expansion."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-dsl.result :as r]
            [hive-carto.artisan.action-algebra.merge-apply :as ma]
            [hive-carto.artisan.action-algebra.commit]
            [hive-carto.artisan.action-algebra.store]
            [hive-carto.carto-editing.patch-apply]
            [hive-carto.carto-editing.behavior-iso]
            [hive-carto.artisan.carto.read]))

(def ^:private auto {:status :auto :base "r" :merged-patch :PATCH
                     :a-patch :A :b-patch :B})

(deftest anchor-qns-expand-callers
  (testing "anchors = touched qns ∪ their ctx callers, distinct"
    (with-redefs [hive-carto.artisan.action-algebra.commit/touched-qns
                  (fn [_] ["a/b" "a/c"])]
      (let [qns (ma/merge-anchor-qns :PATCH {:callers {"a/b" #{"x/y"} "a/c" #{"a/b"}}})]
        (is (= #{"a/b" "a/c" "x/y"} (set qns)))
        (is (= (count qns) (count (distinct qns))) "no dupes (a/b is both touched and a caller)")))))

(deftest auto-plus-verified-is-ready
  (with-redefs [ma/verify-merge! (fn [_ _] {:verdict :verified :required? true})]
    (let [d (ma/gate-merge! auto {})]
      (is (= :ready (:decision d)))
      (is (= :PATCH (:merged-patch d)))
      (is (= "r" (:base d))))))

(deftest auto-plus-abstain-is-review
  (with-redefs [ma/verify-merge! (fn [_ _] {:verdict :abstain :behavior :skipped})]
    (let [d (ma/gate-merge! auto {})]
      (is (= :review (:decision d)))
      (is (= {:verdict :abstain :behavior :skipped} (:verification d))))))

(deftest auto-plus-divergent-is-blocked
  (with-redefs [ma/verify-merge! (fn [_ _] {:verdict :divergent :behavior :divergent})]
    (is (= :blocked (:decision (ma/gate-merge! auto {}))))))

(deftest auto-apply-failure-is-review-apply-failed
  (testing "merged patch no longer applies on disk => held for review, honest abstain"
    (with-redefs [ma/verify-merge! (fn [_ _] (r/err :rollback {:reason :write-failed}))]
      (let [d (ma/gate-merge! auto {})]
        (is (= :review (:decision d)))
        (is (= :apply-failed (get-in d [:verification :behavior])))
        (is (= :abstain (get-in d [:verification :verdict])))
        (is (= :rollback (get-in d [:verification :error])))))))

(deftest conflict-passes-through-without-dry-run
  (testing ":conflict carries no merged patch — verify-merge! must NOT be called"
    (let [called (atom false)]
      (with-redefs [ma/verify-merge! (fn [_ _] (reset! called true) {:verdict :verified})]
        (let [mr {:status :conflict :base "r" :conflicts [{:type :replace-replace}]}
              d  (ma/gate-merge! mr {})]
          (is (= :conflict (:decision d)))
          (is (= [{:type :replace-replace}] (:conflicts d)))
          (is (false? @called) "no dry-run for a structural conflict"))))))

(deftest no-base-passes-through
  (with-redefs [ma/verify-merge! (fn [_ _] {:verdict :verified})]
    (is (= :no-base (:decision (ma/gate-merge! {:status :disjoint-roots} {}))))
    (is (= :no-base (:decision (ma/gate-merge! {:status :unknown-tip :tip "x"} {}))))))

(deftest merge!-ready-mints-two-parent-commit-and-advances-ref
  (testing ":ready => mint a first-parent-linear merge commit + advance the target ref"
    (let [appended (atom nil)
          ref-set  (atom nil)]
      (with-redefs [ma/verify-merge! (fn [_ _] {:verdict :verified :required? true})
                    hive-carto.artisan.action-algebra.store/ref-commit-id (fn [_] "TGT")
                    hive-carto.artisan.action-algebra.commit/touched-files (fn [_ _] [])
                    hive-carto.carto-editing.patch-apply/snapshot-files! (fn [_] {})
                    hive-carto.carto-editing.patch-apply/apply-patch! (fn [_ _] (r/ok {:ops-executed 0}))
                    hive-carto.carto-editing.behavior-iso/reload-changed-namespaces! (fn [_] nil)
                    hive-carto.artisan.action-algebra.store/append-commit! (fn [c] (reset! appended c) c)
                    hive-carto.artisan.action-algebra.store/set-ref! (fn [rn cid] (reset! ref-set [rn cid]) nil)]
        (let [mr {:status :auto :base "B" :merged-patch :PATCH :a-patch :A :b-patch :BB
                  :a-tip "TGT" :b-tip "SRC"}
              d  (ma/merge! mr {} "HEAD")]
          (is (= :merged (:decision d)))
          (is (= "HEAD" (:ref d)))
          (is (= (:commit-id d) (:commit/id @appended)))
          (is (= "TGT" (:commit/parent-id @appended)) "target tip is the first parent")
          (is (= "SRC" (:commit/merge-parent-id @appended)) "source tip is the second parent")
          (is (= :PATCH (:commit/patch @appended)))
          (is (nil? (:commit/action @appended)) "a merge has no single Action")
          (is (= ["HEAD" (:commit/id @appended)] @ref-set) "ref advanced to the merge commit"))))))

(deftest merge!-non-ready-leaves-refs-untouched
  (testing ":review/abstain passes through — nothing appended, no ref advanced"
    (let [touched (atom false)]
      (with-redefs [ma/verify-merge! (fn [_ _] {:verdict :abstain :behavior :skipped})
                    hive-carto.artisan.action-algebra.store/append-commit! (fn [c] (reset! touched true) c)
                    hive-carto.artisan.action-algebra.store/set-ref! (fn [_ _] (reset! touched true))]
        (let [mr {:status :auto :base "B" :merged-patch :PATCH :a-tip "TGT" :b-tip "SRC"}
              d  (ma/merge! mr {} "HEAD")]
          (is (= :review (:decision d)))
          (is (false? @touched) "no commit appended, no ref advanced"))))))

(deftest merge!-ref-not-at-a-tip-is-held
  (testing "target-ref points at neither merge tip => held with :stale-ref, no advance"
    (let [touched (atom false)]
      (with-redefs [ma/verify-merge! (fn [_ _] {:verdict :verified :required? true})
                    hive-carto.artisan.action-algebra.store/ref-commit-id (fn [_] "ELSEWHERE")
                    hive-carto.artisan.action-algebra.store/append-commit! (fn [c] (reset! touched true) c)
                    hive-carto.artisan.action-algebra.store/set-ref! (fn [_ _] (reset! touched true))]
        (let [mr {:status :auto :base "B" :merged-patch :PATCH :a-tip "TGT" :b-tip "SRC"}
              d  (ma/merge! mr {} "HEAD")]
          (is (= :review (:decision d)))
          (is (= :stale-ref (get-in d [:verification :behavior])))
          (is (false? @touched) "no commit appended, no ref advanced"))))))

(deftest merge!-reapply-failure-is-held-apply-failed
  (testing "verified in dry-run but the merged patch no longer applies => held, no advance"
    (let [touched (atom false)]
      (with-redefs [ma/verify-merge! (fn [_ _] {:verdict :verified :required? true})
                    hive-carto.artisan.action-algebra.store/ref-commit-id (fn [_] "TGT")
                    hive-carto.artisan.action-algebra.commit/touched-files (fn [_ _] [])
                    hive-carto.carto-editing.patch-apply/snapshot-files! (fn [_] {})
                    hive-carto.carto-editing.patch-apply/apply-patch! (fn [_ _] (r/err :rollback {:reason :write-failed}))
                    hive-carto.artisan.action-algebra.store/append-commit! (fn [c] (reset! touched true) c)
                    hive-carto.artisan.action-algebra.store/set-ref! (fn [_ _] (reset! touched true))]
        (let [mr {:status :auto :base "B" :merged-patch :PATCH :a-tip "TGT" :b-tip "SRC"}
              d  (ma/merge! mr {} "HEAD")]
          (is (= :review (:decision d)))
          (is (= :apply-failed (get-in d [:verification :behavior])))
          (is (false? @touched) "no commit appended, no ref advanced"))))))

(deftest anchor-resolution-no-scope-is-legacy-resolved
  (testing "no :scope => ctx-only anchors, resolved? true (no carto-KG claim)"
    (with-redefs [hive-carto.artisan.action-algebra.commit/touched-qns (fn [_] ["a/b"])]
      (let [{:keys [anchor-qns resolved? unresolved]}
            (ma/anchor-resolution :PATCH {:callers {"a/b" #{"x/y"}}})]
        (is (true? resolved?))
        (is (= #{"a/b" "x/y"} (set anchor-qns)))
        (is (= [] unresolved))))))

(deftest anchor-resolution-scope-unions-kg-callers
  (testing ":scope => anchors = touched UNION ctx-callers UNION carto-KG callers"
    (with-redefs [hive-carto.artisan.action-algebra.commit/touched-qns (fn [_] ["a/b"])
                  hive-carto.artisan.carto.read/carto-definition (fn [_] [{:file "a.clj"}])
                  hive-carto.artisan.carto.read/carto-callers
                  (fn [{:keys [qn]}] (when (= qn "a/b") [{:qn "g/h"} {:qn "i/j"}]))]
      (let [{:keys [anchor-qns resolved? unresolved]}
            (ma/anchor-resolution :PATCH {:scope "S" :callers {"a/b" #{"x/y"}}})]
        (is (true? resolved?))
        (is (= #{"a/b" "x/y" "g/h" "i/j"} (set anchor-qns)))
        (is (= [] unresolved))))))

(deftest anchor-resolution-kg-miss-is-unresolved
  (testing "a touched qn absent from the carto KG => resolved? false (silent-zero guard)"
    (with-redefs [hive-carto.artisan.action-algebra.commit/touched-qns (fn [_] ["a/b" "c/d"])
                  hive-carto.artisan.carto.read/carto-definition
                  (fn [{:keys [qn]}] (when (= qn "a/b") [{:file "a.clj"}]))
                  hive-carto.artisan.carto.read/carto-callers (fn [_] [])]
      (let [{:keys [resolved? unresolved]}
            (ma/anchor-resolution :PATCH {:scope "S"})]
        (is (false? resolved?))
        (is (= ["c/d"] unresolved))))))

(deftest verify-merge!-abstains-on-unresolved-anchors
  (testing "scope + a KG-missing qn => :anchors-unresolved abstain, no dry-run"
    (let [applied? (atom false)]
      (with-redefs [hive-carto.artisan.action-algebra.commit/touched-qns (fn [_] ["a/b"])
                    hive-carto.artisan.carto.read/carto-definition (fn [_] [])
                    hive-carto.artisan.carto.read/carto-callers (fn [_] [])
                    hive-carto.carto-editing.patch-apply/apply-patch! (fn [_ _] (reset! applied? true) (r/ok {}))]
        (let [v (ma/verify-merge! :PATCH {:scope "S"})]
          (is (= :abstain (:verdict v)))
          (is (= :anchors-unresolved (:behavior v)))
          (is (= ["a/b"] (:unresolved v)))
          (is (false? @applied?) "no dry-run when anchors are unreliable"))))))

(deftest merge!-ready-reprojects-carto-kg
  (testing ":merged => the carto KG is re-projected (best-effort) over the touched files"
    (let [reproj (atom nil)]
      (with-redefs [ma/verify-merge! (fn [_ _] {:verdict :verified :required? true})
                    hive-carto.artisan.action-algebra.store/ref-commit-id (fn [_] "TGT")
                    hive-carto.artisan.action-algebra.commit/touched-files (fn [_ _] ["/x/a.clj"])
                    hive-carto.carto-editing.patch-apply/snapshot-files! (fn [_] {})
                    hive-carto.carto-editing.patch-apply/apply-patch! (fn [_ _] (r/ok {}))
                    hive-carto.carto-editing.behavior-iso/reload-changed-namespaces! (fn [_] nil)
                    hive-carto.artisan.action-algebra.store/append-commit! (fn [c] c)
                    hive-carto.artisan.action-algebra.store/set-ref! (fn [_ _] nil)
                    hive-carto.artisan.action-algebra.commit/refresh-carto-kg!
                    (fn [files scope] (reset! reproj {:files files :scope scope}))]
        (let [mr {:status :auto :base "B" :merged-patch :PATCH :a-tip "TGT" :b-tip "SRC"}
              d  (ma/merge! mr {:scope "S"} "HEAD")]
          (is (= :merged (:decision d)))
          (is (= {:files ["/x/a.clj"] :scope "S"} @reproj)
              "re-projected exactly the touched files under the ctx scope"))))))

(deftest merge!-marks-then-clears-reproject-scope-on-success
  (testing ":merged with a scope => the commit is persisted carrying the owed
            :commit/reproject-scope, and a successful re-projection clears it (CARTO-RBT-A4)"
    (let [appended (atom nil)
          cleared  (atom nil)]
      (with-redefs [ma/verify-merge! (fn [_ _] {:verdict :verified :required? true})
                    hive-carto.artisan.action-algebra.store/ref-commit-id (fn [_] "TGT")
                    hive-carto.artisan.action-algebra.commit/touched-files (fn [_ _] ["/x/a.clj"])
                    hive-carto.carto-editing.patch-apply/snapshot-files! (fn [_] {})
                    hive-carto.carto-editing.patch-apply/apply-patch! (fn [_ _] (r/ok {}))
                    hive-carto.carto-editing.behavior-iso/reload-changed-namespaces! (fn [_] nil)
                    hive-carto.artisan.action-algebra.store/append-commit! (fn [c] (reset! appended c) c)
                    hive-carto.artisan.action-algebra.store/set-ref! (fn [_ _] nil)
                    hive-carto.artisan.action-algebra.commit/refresh-carto-kg! (fn [_ _] {:snippets 1})
                    hive-carto.artisan.action-algebra.store/clear-reproject-scope! (fn [id] (reset! cleared id) id)]
        (let [mr {:status :auto :base "B" :merged-patch :PATCH :a-tip "TGT" :b-tip "SRC"}
              d  (ma/merge! mr {:scope "S"} "HEAD")]
          (is (= :merged (:decision d)))
          (is (= "S" (:commit/reproject-scope @appended))
              "the commit is persisted carrying the owed re-projection scope")
          (is (= (:commit/id @appended) @cleared)
              "a successful re-projection clears the marker by commit id"))))))

(deftest merge!-keeps-reproject-scope-when-reprojection-fails
  (testing "a re-projection that yields nil (scan failure, rescued) leaves the
            :commit/reproject-scope marker uncleared for boot reconcile (CARTO-RBT-A4)"
    (let [appended (atom nil)
          cleared? (atom false)]
      (with-redefs [ma/verify-merge! (fn [_ _] {:verdict :verified :required? true})
                    hive-carto.artisan.action-algebra.store/ref-commit-id (fn [_] "TGT")
                    hive-carto.artisan.action-algebra.commit/touched-files (fn [_ _] ["/x/a.clj"])
                    hive-carto.carto-editing.patch-apply/snapshot-files! (fn [_] {})
                    hive-carto.carto-editing.patch-apply/apply-patch! (fn [_ _] (r/ok {}))
                    hive-carto.carto-editing.behavior-iso/reload-changed-namespaces! (fn [_] nil)
                    hive-carto.artisan.action-algebra.store/append-commit! (fn [c] (reset! appended c) c)
                    hive-carto.artisan.action-algebra.store/set-ref! (fn [_ _] nil)
                    hive-carto.artisan.action-algebra.commit/refresh-carto-kg! (fn [_ _] nil)
                    hive-carto.artisan.action-algebra.store/clear-reproject-scope! (fn [_] (reset! cleared? true))]
        (let [mr {:status :auto :base "B" :merged-patch :PATCH :a-tip "TGT" :b-tip "SRC"}
              d  (ma/merge! mr {:scope "S"} "HEAD")]
          (is (= :merged (:decision d)))
          (is (= "S" (:commit/reproject-scope @appended)))
          (is (false? @cleared?)
              "the failed re-projection leaves the marker for boot reconcile"))))))

(deftest merge!-no-scope-sets-no-reproject-marker
  (testing "no :scope => no re-projection owed; the commit carries nil
            :commit/reproject-scope and nothing is cleared (legacy path, CARTO-RBT-A4)"
    (let [appended (atom nil)
          cleared? (atom false)]
      (with-redefs [ma/verify-merge! (fn [_ _] {:verdict :verified :required? true})
                    hive-carto.artisan.action-algebra.store/ref-commit-id (fn [_] "TGT")
                    hive-carto.artisan.action-algebra.commit/touched-files (fn [_ _] ["/x/a.clj"])
                    hive-carto.carto-editing.patch-apply/snapshot-files! (fn [_] {})
                    hive-carto.carto-editing.patch-apply/apply-patch! (fn [_ _] (r/ok {}))
                    hive-carto.carto-editing.behavior-iso/reload-changed-namespaces! (fn [_] nil)
                    hive-carto.artisan.action-algebra.store/append-commit! (fn [c] (reset! appended c) c)
                    hive-carto.artisan.action-algebra.store/set-ref! (fn [_ _] nil)
                    hive-carto.artisan.action-algebra.store/clear-reproject-scope! (fn [_] (reset! cleared? true))]
        (let [mr {:status :auto :base "B" :merged-patch :PATCH :a-tip "TGT" :b-tip "SRC"}
              d  (ma/merge! mr {} "HEAD")]
          (is (= :merged (:decision d)))
          (is (nil? (:commit/reproject-scope @appended)))
          (is (false? @cleared?) "no scope => nothing owed, nothing cleared"))))))