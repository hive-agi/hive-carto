(ns hive-carto.artisan.carto.read.definition-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.protocols :as cp]
            [hive-carto.artisan.carto.read.definition :as defin]
            [hive-carto.artisan.carto.read.resolve :as rsl]))

(defn- resolved-stub
  "A resolve-qn result whose snippet payload has NO :content key — the
   vectordb shape since content stopped being stored (kanban 20260626165023)."
  [form-text]
  {:qn        "fake.ns/f"
   :entry-id  "e-1"
   :entry-ids ["e-1"]
   :snippet   {:id "e-1" :project-id "fake" :tags ["carto" "qn:fake.ns/f"]
               :content-hash "abc"}
   :location  {:file "/tmp/fake/ns.clj" :line 7 :col 1
               :form-text form-text}})

(defn- stub-resolver
  "ISnippetResolver returning `resolved` for every qn. Swapped in for
   `resolve/default-resolver` because protocol callsites invoke the interface
   directly — with-redefs on cp/resolve-qn never intercepts."
  [resolved]
  (reify cp/ISnippetResolver
    (resolve-qn [_ _ _] resolved)))

(deftest content-falls-back-to-location-form-text
  (testing "payload without :content hydrates :content (+ :docstring) from :form-text"
    (let [src "(defn f\n  \"doc here\"\n  [x] x)"]
      (with-redefs [rsl/default-resolver (stub-resolver (resolved-stub src))
                    defin/count-callers-safe (constantly 0)]
        (let [row (first (defin/carto-definition {:qn "fake.ns/f" :scope "fake"}))]
          (is (= src (:content row)))
          (is (= "doc here" (:docstring row)))
          (is (= "/tmp/fake/ns.clj" (:file row)))
          (is (= 7 (:line row))))))))

(deftest stored-content-still-wins
  (testing "a snippet that DOES carry :content is preferred over :form-text"
    (let [resolved (-> (resolved-stub "(defn stale [])")
                       (assoc-in [:snippet :content] "(defn fresh [])"))]
      (with-redefs [rsl/default-resolver (stub-resolver resolved)
                    defin/count-callers-safe (constantly 0)]
        (let [row (first (defin/carto-definition {:qn "fake.ns/f" :scope "fake"}))]
          (is (= "(defn fresh [])" (:content row))))))))