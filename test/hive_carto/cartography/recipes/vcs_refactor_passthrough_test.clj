;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.recipes.vcs-refactor-passthrough-test
  "Semantic verification options must survive the VCS orchestration seam."
  (:require [clojure.test :refer [deftest is]]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-carto.cartography.recipes.vcs-refactor :as sut]))

(defn- unavailable-versioning
  [sym]
  (case (name sym)
    "versioning-available?" (constantly false)
    "get-versioned-system"  (constantly nil)
    nil))

(deftest degraded-path-forwards-transactional-verification-options
  (let [seen (atom nil)
        post-check (fn [_] (r/ok {:certificate :proven}))
        opts {:scope "acme"
              :degrade? true
              :branch :ignored/when-degraded
              :allowed-new-edges [{:from "a/f" :to "b/g"}]
              :verify-load? true
              :rollback-on-load-fail? true
              :post-verify post-check}]
    (with-redefs [sut/versioning-fn unavailable-versioning
                  patch-apply/apply-patch!
                  (fn [_ forwarded]
                    (reset! seen forwarded)
                    (r/ok {:ops-executed 0 :files-changed []}))]
      (is (r/ok? (sut/refactor! :patch opts))))
    (is (= (dissoc opts :branch :degrade?) @seen))))

(deftest preview-forwards-verification-policy-without-vcs
  (let [seen (atom nil)
        opts {:preview? true
              :scope "acme"
              :allowed-new-edges [{:from "a/f" :to "b/g"}]
              :verify-load? true}]
    (with-redefs [patch-apply/apply-patch!
                  (fn [_ forwarded]
                    (reset! seen forwarded)
                    (r/ok {:preview? true :summary {}}))]
      (is (r/ok? (sut/refactor! :patch opts))))
    (is (= opts @seen))))
