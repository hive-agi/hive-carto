;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.outside-scope-hint-trifecta-test
  "A path outside its scope is still refused, and the refusal now names the
   way through: create-file with :scope = a directory that contains the file.
   Schema, property and mutation checks for the pure hint, plus the handler
   path end to end over a temp directory."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-schemas.test :as hst]
            [hive-test.properties :refer [defprop-metamorphic]]
            [hive-carto.carto-editing.patch-scope :as psc]
            [hive-carto.cartography.handlers.form-ops :as form-ops])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private cases
  [{:resolved-file "/tmp/cabi-cljrs-shim/malli/core.cljc" :project-dir "/w/hive-cabi"}
   {:resolved-file "/tmp/clojureclr-diagnostic-shim/malli/core.clj" :project-dir "/w/hive-cabi"}
   {:resolved-file "/w/other/src/a.clj" :project-dir "/w/hive-carto"}
   {:resolved-file "/x.clj" :project-dir "/w/p"}])

(def ^:private Case (into [:enum] cases))

(defn- hint-law
  "The hint names the file, the root, and the :scope way through it."
  [{:keys [resolved-file project-dir]} out]
  (and (str/includes? out resolved-file)
       (str/includes? out project-dir)
       (str/includes? out ":scope")))

(hst/deftrifecta-from-schema outside-scope-hint-contract
  #'psc/outside-scope-hint
  {:in Case
   :out :string
   :rel hint-law
   :contract true
   :num-tests 40
   :seed 0
   :n-cases 4})

(defn- move-file [c] (update c :resolved-file #(str/replace-first % "/" "/moved/")))

(defn- follows-the-file? [_ moved] (str/includes? moved "/moved/"))

(defprop-metamorphic the-hint-follows-the-file
  psc/outside-scope-hint
  move-file
  follows-the-file?
  (gen/elements cases)
  {:num-tests 40})

(defn- tmp-dir ^java.io.File []
  (.toFile (Files/createTempDirectory "carto-outside-scope" (into-array FileAttribute []))))

(defn- body [result] (json/read-str (:text result) :key-fn keyword))

(deftest the-refusal-names-the-way-through
  (let [project (tmp-dir)
        scratch (tmp-dir)
        target  (str (io/file scratch "shim" "malli" "core.cljc"))]
    (testing "outside the scope: refused, nothing written, and told how"
      (let [res (body (form-ops/handle-create-file
                       {:path target :content "(ns malli.core)\n" :scope (.getPath project)}))]
        (is (string? (:error res)))
        (is (str/includes? (:error res) ":scope"))
        (is (str/includes? (:error res) target))
        (is (not (.exists (io/file target))))))
    (testing "scoped to the scratch directory: the path is inside it"
      (let [planned (atom nil)]
        (binding [form-ops/*create-file-apply* (fn [patch _opts] (reset! planned patch) {:ok {}})
                  form-ops/*create-file-index* (fn [{:keys [file]}] {:ok? true :file file})]
          (let [res (body (form-ops/handle-create-file
                           {:path target :content "(ns malli.core)\n" :scope (.getPath scratch)}))]
            (is (true? (:ok? res)) (pr-str res))
            (is (some? @planned) "the create reached the patch apply")))))))
