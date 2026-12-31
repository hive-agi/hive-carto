;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.carto-editing.patch-apply-post-verify-create-test
  "Post-verification rollback restores absence for greenfield formula files."
  (:require [clojure.test :refer [deftest is]]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as sut]))

(deftest post-verification-shortfall-removes-created-file
  (let [root (java.nio.file.Files/createTempDirectory
              "post-verify-create-"
              (make-array java.nio.file.attribute.FileAttribute 0))
        file (str (.resolve root "fresh.clj"))
        create (patch/carto-patch
                :patch/create-file
                {:file file
                 :ns-form "(ns post-verify.fresh)"})
        result (sut/apply-patch!
                create
                {:post-verify
                 (fn [_]
                   (r/err :certificate/post-shortfall
                          {:required :generative
                           :achieved :structural}))})]
    (is (r/err? result))
    (is (= :post-verify-failed (:error result)))
    (is (true? (:rollback-ok? result)))
    (is (false? (.exists (java.io.File. file))))))
