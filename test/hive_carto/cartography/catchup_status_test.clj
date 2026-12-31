(ns hive-carto.cartography.catchup-status-test
  "Regression tests for the catchup carto-status diagnostic.

   Locks the secondary fix: last-scan-info must surface the underlying scan
   error message (from :result :errors when a top-level :error is absent) so
   derive-readiness's :error warning is not detail-less. Also pins the
   sibling-safety contract: a clean :done scan must NOT flip to :error."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.catchup-status :as cs]
            [hive-carto.runtime.ports :as ports]))

(defn- last-scan-info-for
  "Drive the private last-scan-info with a controlled scan-state map by
   intercepting the :carto/scan-state-snapshot extension lookup."
  [state]
  (with-redefs [ports/invoke-or (fn [k fallback & args]
                                  (if (and (= k :extension/get)
                                           (= (first args) :carto/scan-state-snapshot))
                                    (fn [_pid] state)
                                    fallback))]
    (#'cs/last-scan-info "any-pid")))

(deftest last-scan-info-surfaces-result-errors-as-scan-error
  (testing "a (seq :errors) finalize with no top-level :error surfaces the message"
    (let [info (last-scan-info-for {:status      :error
                                    :finished-at 1784734589509
                                    :result      {:snippets 0 :edges 0 :files 0
                                                  :errors ["lsp sidecar down"]}})]
      (is (= "error" (:scan-status info)))
      (is (= "lsp sidecar down" (:scan-error info))
          "the underlying message is surfaced, not a bare 'error'")))
  (testing "multiple result errors are joined"
    (let [info (last-scan-info-for {:status :error
                                    :result {:errors ["a" "b"]}})]
      (is (= "a; b" (:scan-error info))))))

(deftest last-scan-info-top-level-error-wins
  (testing "an explicit top-level :error takes precedence over :result :errors"
    (let [info (last-scan-info-for {:status :error
                                    :error  "boom"
                                    :result {:errors ["ignored"]}})]
      (is (= "boom" (:scan-error info))))))

(deftest last-scan-info-clean-done-has-no-scan-error
  (testing "a clean :done scan (empty :result :errors) carries no scan-error"
    (let [info (last-scan-info-for {:status      :done
                                    :finished-at 1784734589509
                                    :result      {:snippets 5 :files 1 :edges 0
                                                  :errors []}})]
      (is (= "done" (:scan-status info)))
      (is (not (contains? info :scan-error))
          "no scan-error key on a clean scan — must not fabricate one"))))

(deftest derive-readiness-error-warning-carries-message
  (testing "the :error readiness warning includes the surfaced scan-error"
    (let [{:keys [readiness warnings]}
          (#'cs/derive-readiness {:lsp-up? true :carto-store? true
                                  :indexed-forms 2730
                                  :scan-status "error"
                                  :scan-error "lsp sidecar down"})]
      (is (= :error readiness))
      (is (some #(re-find #"lsp sidecar down" %) warnings)
          "the underlying error must appear in the warning, not a bare 'scan error'"))))

(deftest derive-readiness-clean-scan-stays-ready
  (testing "sibling-safety: a populated store with no scan-error is :ready, not :error"
    (let [{:keys [readiness]}
          (#'cs/derive-readiness {:lsp-up? true :carto-store? true
                                  :indexed-forms 2730
                                  :scan-status "done"})]
      (is (= :ready readiness)))))

;; =============================================================================
;; index health — a degraded scan stays visible to a status reader
;;
;; =============================================================================

(deftest scan-result-carries-index-degradation
  (testing "a source-only scan's :degraded + :warnings survive into :scan-result"
    (let [warning "Analysis failed for demo: sidecar exit code 1 — indexed source-only: no call-graph edges"
          res (:scan-result
               (last-scan-info-for
                {:status      :done
                 :finished-at 1784734589509
                 :result      {:snippets 900 :files 120 :edges 0
                               :degraded :source-only
                               :warnings [warning]
                               :errors []}}))]
      (is (= :source-only (:degraded res))
          "the degradation is persisted-visible, not only in the scan's own output")
      (is (= [warning] (:warnings res)))
      (is (= 0 (:edges res))
          "beside the 0-edge count that explains the blind relation queries")))
  (testing "a healthy scan fabricates neither key"
    (let [res (:scan-result (last-scan-info-for
                             {:status :done :finished-at 1
                              :result {:snippets 5 :files 1 :edges 9 :errors []}}))]
      (is (not (contains? res :degraded)))
      (is (not (contains? res :warnings))))))
