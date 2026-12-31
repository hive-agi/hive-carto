;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.defmethod-address-test
  "Regression for CARTO-DEFMETHOD-ADDRESS.

   A defmethod belongs to the namespace that extends the multimethod, not the
   namespace (or alias) written on the multifn symbol. Its dispatch-qualified
   qn must therefore survive scan, KG lookup, and the write-form safety gate."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.bridges :as bridges]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-carto.cartography.scan.adapters :as adapters]
            [hive-carto.cartography.scan.collect :as collect]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-schemas.test :as schemas-test]
            [hive-test.mutation :as mut]))

(def ^:private extension-source
  (str "(ns ext.core (:require [base.core :as base]))\n\n"
       "(defmethod base/run :carto [_] :old)\n"
       "(defmethod base/run :other [_] :other)\n"))

(def ^:private multifn-source
  (str "(ns base.core)\n\n"
       "(defmulti run identity)\n"))

(defn- temp-clj-file
  [prefix content]
  (let [file (doto (java.io.File/createTempFile prefix ".clj")
               .deleteOnExit)]
    (spit file content)
    (.getAbsolutePath file)))

(defn- entries-for
  [path]
  (let [outline (adapters/get-outline path)]
    (collect/forms->entries (:forms outline) path (:ns outline))))

(defn- indexed-entry
  [entry id]
  (assoc entry :id id :project-id "hive-carto"))

(defn- query-stub
  [lookup queries]
  (fn [tags _project-id & _]
    (swap! queries conj tags)
    (if-let [entry (some-> (second tags)
                           (str/replace-first "qn:" "")
                           lookup)]
      [entry]
      [])))

(defn- result-text
  [result]
  (or (:text result) (pr-str result)))

(defn- canonical-dispatch
  [dispatch]
  (-> dispatch
      str/trim
      (str/replace #"^\"|\"$" "")
      (str/replace #"^:+" "")))

(defn- expected-defmethod-qn
  [[ns-name form]]
  (str ns-name "/" (last (str/split (:name form) #"/"))
       "::" (canonical-dispatch (:dispatch form))))

(def DefmethodQnInput
  [:cat
   [:enum "ext.core" "plugin.layer"]
   [:map
    [:name [:enum "run" "base/run" "base.core/run"]]
    [:type [:enum :defmethod]]
    [:dispatch [:enum ":carto" "::carto" ":cmd/create"
                "[:vector :dispatch]"]]]])

(schemas-test/deftrifecta-from-schema defmethod-qn-contract
  hive-carto.cartography.scan.digest/form->qn
  {:in DefmethodQnInput
   :out [:string {:min 1}]
   :rel (fn [input output]
          (= (expected-defmethod-qn input) output))
   :mutation false
   :num-tests 40})

(mut/deftest-mutations defmethod-qn-mutants-caught
  hive-carto.cartography.scan.digest/form->qn
  [["multifn namespace incorrectly owns the extension"
    (fn [_ form]
      (str "base.core/" (last (str/split (:name form) #"/"))
           "::" (canonical-dispatch (:dispatch form))))]
   ["source alias leaks into the local qn"
    (fn [ns-name form]
      (str ns-name "/" (:name form)
           "::" (canonical-dispatch (:dispatch form))))]
   ["dispatch is dropped, collapsing sibling methods"
    (fn [ns-name form]
      (str ns-name "/" (last (str/split (:name form) #"/"))))]]
  (fn []
    (is (= "ext.core/run::carto"
           (digest/form->qn
            "ext.core" {:type :defmethod :name "base/run" :dispatch ":carto"})))
    (is (= "plugin.layer/run::cmd/create"
           (digest/form->qn
            "plugin.layer"
            {:type :defmethod :name "base.core/run" :dispatch ":cmd/create"})))))

(deftest scan-indexes-cross-namespace-defmethods-by-extender-and-dispatch
  (let [path    (temp-clj-file "defmethod-index-" extension-source)
        entries (entries-for path)]
    (testing "the extending namespace owns two distinct dispatch addresses"
      (is (contains? entries "ext.core/run::carto"))
      (is (contains? entries "ext.core/run::other"))
      (is (= 2 (count (filter #(str/starts-with? % "ext.core/run::")
                              (keys entries))))))
    (testing "the source alias is not mistaken for qn ownership"
      (is (not (contains? entries "ext.core/base/run")))
      (is (not (contains? entries "base.core/run::carto"))))
    (testing "the LOCAL name keeps its dispatch — the qn minus the extending ns"
      ;; Pins the projection `artisan.carto.kernel.target/qn->name` must use.
      ;; anchor/->short-name would yield "run" here and silently collapse the
      ;; name of every sibling dispatch onto one string.
      (is (= ["name:run::carto"]
             (filterv #(str/starts-with? % "name:")
                      (:tags (get entries "ext.core/run::carto")))))
      (is (= ["name:run::other"]
             (filterv #(str/starts-with? % "name:")
                      (:tags (get entries "ext.core/run::other"))))))))

(deftest dispatch-qualified-write-resolves-with-and-without-explicit-file
  (let [path        (temp-clj-file "defmethod-write-" extension-source)
        entries     (entries-for path)
        entry       (indexed-entry (get entries "ext.core/run::carto") "ext-carto")
        queries     (atom [])
        replacement "(defmethod base/run :carto [_] :new)"]
    (with-redefs [bridges/query-memory
                  (query-stub {"ext.core/run::carto" entry} queries)]
      (let [without-file (result-text
                          (form-ops/handle-write-form
                           {:qn "ext.core/run::carto"
                            :new-body replacement
                            :scope "hive-carto"
                            :preview? true}))
            with-file    (result-text
                          (form-ops/handle-write-form
                           {:qn "ext.core/run::carto"
                            :new-body replacement
                            :scope "hive-carto"
                            :file path
                            :preview? true}))]
        (testing "both calls retain the dispatch in the KG lookup"
          (is (= 2 (count (filter #(= ["carto" "qn:ext.core/run::carto"] %)
                                  @queries))))
          (is (not-any? #(= ["carto" "qn:ext.core/run"] %) @queries)))
        (testing "both calls resolve and preview the extension"
          (doseq [text [without-file with-file]]
            (is (str/includes? text "\"ok\":true"))
            (is (str/includes? text "run::carto"))
            (is (str/includes? text ":new"))))
        (is (= extension-source (slurp path))
            "previews leave the extension byte-unchanged")))))

(deftest bare-multifn-qn-with-extension-file-keeps-data-safety-refusal
  (let [extension-path (temp-clj-file "defmethod-extension-" extension-source)
        multifn-path   (temp-clj-file "defmethod-multifn-" multifn-source)
        base-entry     (indexed-entry
                        (get (entries-for multifn-path) "base.core/run")
                        "base-run")
        queries        (atom [])]
    (with-redefs [bridges/query-memory
                  (query-stub {"base.core/run" base-entry} queries)]
      (let [result (result-text
                    (form-ops/handle-write-form
                     {:qn "base.core/run"
                      :new-body "(defmethod base/run :carto [_] :unsafe)"
                      :scope "hive-carto"
                      :file extension-path
                      :preview? true}))]
        (is (str/includes? result "data-safety"))
        (is (= [["carto" "qn:base.core/run"]] @queries))
        (is (= extension-source (slurp extension-path)))
        (is (= multifn-source (slurp multifn-path)))))))
