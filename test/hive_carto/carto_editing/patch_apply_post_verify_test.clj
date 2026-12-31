;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.carto-editing.patch-apply-post-verify-test
  "In-transaction post verification: success commits; failure/throw rolls back."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as sut]))

(def ^:private original
  "(ns post-verify.fixture)\n\n(defn value [] :before)\n")

(defn- temp-source!
  []
  (let [f (java.io.File/createTempFile "post-verify-" ".clj")]
    (.deleteOnExit f)
    (spit f original)
    (.getAbsolutePath f)))

(defn- replacement
  [file]
  (patch/carto-patch
   :patch/replace-form
   {:qn "post-verify.fixture/value"
    :file file
    :new-body "(defn value [] :after)"}))

(deftest post-verification-success-commits-and-attaches-evidence
  (let [file (temp-source!)
        res  (sut/apply-patch!
              (replacement file)
              {:post-verify
               (fn [{:keys [files-changed]}]
                 (r/ok {:certificate :proven
                        :files files-changed}))})]
    (is (r/ok? res))
    (is (= :proven (get-in res [:ok :post-verify :certificate])))
    (is (re-find #":after" (slurp file)))))

(deftest post-verification-shortfall-rolls-back
  (testing "an explicit Result error restores the exact snapshot"
    (let [file (temp-source!)
          res  (sut/apply-patch!
                (replacement file)
                {:post-verify
                 (fn [_]
                   (r/err :certificate/shortfall
                          {:required :generative :achieved :malli}))})]
      (is (r/err? res))
      (is (= :post-verify-failed (:error res)))
      (is (true? (:rollback-ok? res)))
      (is (= :certificate/shortfall (get-in res [:detail :error])))
      (is (= original (slurp file))))))

(deftest post-verifier-throw-rolls-back
  (let [file (temp-source!)
        res  (sut/apply-patch!
              (replacement file)
              {:post-verify (fn [_] (throw (ex-info "boom" {})))})]
    (is (r/err? res))
    (is (= :post-verify-failed (:error res)))
    (is (= :post-verify-threw (get-in res [:detail :error])))
    (is (= original (slurp file)))))

(deftest preview-never-runs-post-verifier
  (let [called? (atom false)
        res (sut/apply-patch!
             (replacement "/tmp/preview-never-written.clj")
             {:preview? true
              :post-verify (fn [_] (reset! called? true) (r/ok {}))})]
    (is (r/ok? res))
    (is (false? @called?))))
