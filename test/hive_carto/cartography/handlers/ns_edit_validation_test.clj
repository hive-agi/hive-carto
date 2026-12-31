(ns hive-carto.cartography.handlers.ns-edit-validation-test
  "Operation-specific boundary contract for ns-edit. Invalid parameter unions
   must fail clearly before hive-shape can touch the filesystem."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.structural :as sut]
            [hive-shape.fs.ops :as file-ops]))

(defn- response-body
  [response]
  (json/read-str (:text response) :key-fn keyword))

(defn- invoke-invalid
  [params]
  (with-redefs [file-ops/ns-edit-file
                (fn [_]
                  (throw (ex-info "invalid input reached filesystem code" {})))]
    (response-body
     (sut/handle-ns-edit
      (merge {:file "/fixture/not-touched.clj" :preview? true} params)))))

(deftest rename-params-on-add-require-fail-before-file-io
  (let [result (invoke-invalid {:op "add-require"
                                :new-ns "replacement.ns"
                                :new-as "replacement"})]
    (is (= "carto/ns-edit-invalid-params" (:error-type result)))
    (is (= "add-require" (:op result)))
    (is (= ["ns"] (:missing result)))
    (is (= ["new-ns" "new-as"] (:unexpected result)))
    (is (str/includes? (:error result)
                       "add-require expects :ns (+ optional :as, :refer)"))
    (is (str/includes? (:error result)
                       ":new-ns/:new-as are for rename-require"))))

(deftest every-operation-reports-its-own-required-params
  (doseq [[op expected]
          [["add-require" "add-require expects :ns"]
           ["remove-require" "remove-require expects :ns"]
           ["rename-require" "rename-require expects :ns + :new-ns"]
           ["add-import" "add-import expects :class"]
           ["remove-import" "remove-import expects :class"]
           ["add-refer" "add-refer expects :ns + :symbol"]
           ["remove-refer" "remove-refer expects :ns + :symbol"]]]
    (testing op
      (let [result (invoke-invalid {:op op})]
        (is (= "carto/ns-edit-invalid-params" (:error-type result)))
        (is (str/includes? (:error result) expected))))))

(deftest malformed-op-and-refer-values-are-typed-errors
  (testing "unknown operation"
    (let [result (invoke-invalid {:op "transmogrify"})]
      (is (= "carto/ns-edit-unknown-op" (:error-type result)))
      (is (str/includes? (:error result) "Unknown ns-edit :op"))
      (is (= 7 (count (:supported result))))))
  (testing "add-require refer must contain strings"
    (let [result (invoke-invalid {:op :add-require
                                  :ns "target.ns"
                                  :refer [:not-a-string]})]
      (is (= "carto/ns-edit-invalid-params" (:error-type result)))
      (is (= ["refer"] (:invalid result)))
      (is (str/includes? (:error result) "invalid value for :refer")))))

(deftest valid-operation-input-is-normalized-and-delegated
  (let [received (atom nil)]
    (with-redefs [file-ops/ns-edit-file
                  (fn [params]
                    (reset! received params)
                    {:changed? false})]
      (let [result (response-body
                    (sut/handle-ns-edit
                     {:file "/fixture/source.clj"
                      :op ":add-require"
                      :ns "target.ns"
                      :as "target"
                      :refer "member"
                      :preview? true}))]
        (is (= {:file "/fixture/source.clj"
                :op :add-require
                :preview? true
                :ns "target.ns"
                :as "target"
                :refer ["member"]}
               @received))
        (is (= "ns-edit" (:command result)))
        (is (= false (:changed? result)))))))

(deftest standalone-add-require-merges-alias-and-refer-into-existing-libspec
  (let [file (java.io.File/createTempFile "carto-ns-edit-merge" ".clj")]
    (try
      (spit file "(ns demo.core\n  (:require [clojure.string :as str]))\n")
      (let [result (response-body
                    (sut/handle-ns-edit
                     {:file (.getPath file)
                      :op :add-require
                      :ns "clojure.string"
                      :as "str"
                      :refer ["join"]
                      :preview? false}))]
        (is (= "ns-edit" (:command result)))
        (is (= true (:changed? result)))
        (is (str/includes? (:reason result) "merged into existing clojure.string require"))
        (is (= "(ns demo.core\n  (:require [clojure.string :as str :refer [join]]))\n"
               (slurp file))))
      (finally
        (.delete file)))))

(deftest unknown-ns-edit-param-reports-accepted-and-call-shape
  (let [result (sut/validate-ns-edit-params
                {:op :add-require :file "/fixture/source.clj"
                 :add-require "target.ns"})
        message (:error result)]
    (is (= :carto/ns-edit-unknown-params (:error-type result)))
    (is (= ["add-require"] (:unknown result)))
    (is (str/includes? message "Accepted parameters:"))
    (is (str/includes? message "as, directory, file"))
    (is (str/includes? message "ns, op"))
    (is (str/includes? message "Call: ns-edit :op add-require :file <path> :ns <namespace>"))
    (is (not (str/includes? message "new-ns")))))
