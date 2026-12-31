;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.action-algebra.commit-verify-test
  "CARTO-RBT-B0 — commit! runs the behaviour oracle BY DEFAULT for
   behaviour-preserving verbs, stamps an honest verdict, and blocks only on a
   sampled divergence. Mirrors store-undo-test's in-memory store + temp fs."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-dsl.result :as r]
            [hive-carto.artisan.action-algebra.store :as store]
            [hive-carto.artisan.action-algebra.commit :as commit]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.queries :as cq]))

(use-fixtures :each
  (fn [t]
    (store/reset-for-test!)
    (store/set-db-path! (store/make-mem-config (str (java.util.UUID/randomUUID))))
    (store/ensure-conn!)
    (try (t) (finally (store/reset-for-test!)))))

(defn- tmp-file [content]
  (let [dir (str (System/getProperty "java.io.tmpdir") "/aacv-" (java.util.UUID/randomUUID))]
    (.mkdirs (java.io.File. dir))
    (let [p (str dir "/foo.clj")] (spit p content) p)))

(defn- rf [qn file body]
  (patch/carto-patch :patch/replace-form {:qn qn :file file :new-body body}))

(defn- verdict [variant qn fwd inv]
  {:patch fwd :inverse inv :law {:ok? true}
   :action {:adt/type :Action :adt/variant variant :qn qn :new-name "g2"}
   :conformal-delta {}})

(defn- commit-g [variant ctx]
  (let [p (or (get-in ctx [:file-of "foo/g"]))]
    (commit/commit! (verdict variant "foo/g"
                             (rf "foo/g" p "(defn g [] 2)")
                             (rf "foo/g" p "(defn g [] 1)"))
                    ctx)))

(deftest make-pure-commit-has-no-verification
  (testing "make-pure is NOT behaviour-preserving -> verify does not run, no stamp"
    (let [p   (tmp-file "(ns foo)\n\n(defn g [] 1)\n")
          res (commit-g :action/make-pure {:file-of {"foo/g" p}})]
      (is (r/ok? res))
      (is (not (contains? (:ok res) :verification))))))

(deftest rename-commit-runs-verify-by-default-abstains-but-lands
  (testing "a behaviour-preserving verb runs verify BY DEFAULT; unsamplable -> ABSTAIN, commit still lands"
    (let [p   (tmp-file "(ns foo)\n\n(defn g [] 1)\n")
          res (commit-g :action/rename-symbol {:file-of {"foo/g" p}})]
      (is (r/ok? res) "an ABSTAIN verdict does NOT block the commit")
      (is (string? (get-in res [:ok :commit-id])) "the commit landed in the log")
      (is (= :abstain (get-in res [:ok :verification :verdict])) "loud ABSTAIN stamp present")
      (is (true? (get-in res [:ok :verification :required?]))))))

(deftest explicit-opt-out-disables-verify-even-for-rename
  (testing "explicit :verify-behavior? false opts out even for a behaviour-preserving verb"
    (let [p   (tmp-file "(ns foo)\n\n(defn g [] 1)\n")
          res (commit-g :action/rename-symbol {:file-of {"foo/g" p} :verify-behavior? false})]
      (is (r/ok? res))
      (is (not (contains? (:ok res) :verification))))))

(deftest split-rebound-edge-reaches-both-structural-gates
  (let [qn "foo/g"
        edges [{:from qn :to "clojure.core/->"}]
        ctx {:scope "test" :allowed-new-edges edges}]
    (is (= ctx (#'commit/apply-opts ctx)))
    (with-redefs [cq/verify-isomorphism
                  (fn [opts]
                    (is (= edges (:allowed-new-edges opts)))
                    (r/err :iso/not-isomorphic {:new-edges [{:from qn :to "foo/unapproved"}]}))]
      (is (= :iso/not-isomorphic
             (:error (#'commit/run-oracle {:verify? true :anchor-qns [qn]} {} [] ctx)))))))
