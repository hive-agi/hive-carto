;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipes.anchors-trifecta-test
  "Scan-recipe hits resolve to certificate anchors: the qn of the top-level
   form holding each hit, read through a stub `FormIndex` port."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.handlers.recipes :as h]
            [hive-carto.cartography.recipes.anchors :as anchors]
            [hive-test.trifecta :refer [deftrifecta]]))

(defrecord StubFormIndex [by-file reads]
  anchors/FormIndex
  (form-ranges [_ file]
    (swap! reads conj file)
    (get by-file file [])))

(defn- stub
  "A FormIndex over the fixed `by-file` ranges, counting reads."
  [by-file]
  (->StubFormIndex by-file (atom [])))

(def ^:private ranges
  {"a.clj" [{:qn "demo.a/ns"  :line 1 :end-line 2}
            {:qn "demo.a/foo" :line 4 :end-line 8}
            {:qn "demo.a/bar" :line 10 :end-line 12}]
   "b.clj" [{:qn "demo.b/baz" :line 3 :end-line 5}]})

(defn- anchors-of
  "hits->anchors over the fixed stub ranges."
  [hits]
  (anchors/hits->anchors (stub ranges) hits))

(def ^:private gen-hit
  (gen/hash-map :file (gen/elements ["a.clj" "b.clj" "c.clj"])
                :line (gen/choose 0 14)))

(defn- anchors-in-index?
  "Every anchor is a qn the stub index knows."
  [out]
  (and (set? out)
       (every? (set (map :qn (mapcat val ranges))) out)))

(deftrifecta hits-resolve-to-enclosing-qns anchors-of
  {:golden-path "test/golden/hive-carto/recipe-hit-anchors.edn"
   :cases {:inside-a-form        [{:file "a.clj" :line 5 :col 3}]
           :between-forms        [{:file "a.clj" :line 9 :col 1}]
           :two-hits-one-form    [{:file "a.clj" :line 5} {:file "a.clj" :line 7}]
           :form-boundaries      [{:file "a.clj" :line 4} {:file "a.clj" :line 12}]
           :two-files            [{:file "a.clj" :line 11} {:file "b.clj" :line 3}]
           :unknown-file         [{:file "c.clj" :line 5}]
           :missing-line-or-file [{:file "a.clj"} {:line 5}]
           :no-hits              []}
   :xf (comp vec sort)
   :gen (gen/vector gen-hit 0 6)
   :pred anchors-in-index?
   :mutations [["always-empty" (fn [_] #{})]
               ["first-form-of-file"
                (fn [hits]
                  (into #{} (keep #(:qn (first (get ranges (:file %))))) hits))]
               ["ignore-end-line"
                (fn [hits]
                  (into #{}
                        (keep (fn [{:keys [file line]}]
                                (:qn (last (filter #(<= (:line %) (or line -1))
                                                   (get ranges file))))))
                        hits))]]})

(deftest each-file-is-read-once
  (testing "two hits in one file cost one form-ranges read"
    (let [idx (stub ranges)]
      (anchors/hits->anchors idx [{:file "a.clj" :line 5} {:file "a.clj" :line 11}])
      (is (= ["a.clj"] @(:reads idx))))))

(deftest source-ranges-names-forms-like-the-index
  (let [src "(ns demo.x\n  (:require [a.b]))\n\n(defn f [x]\n  x)\n\n(comment 1)\n(def ^:private y 2)\n"]
    (is (= [{:qn "demo.x/ns" :line 1 :end-line 2}
            {:qn "demo.x/f" :line 4 :end-line 5}
            {:qn "demo.x/y" :line 8 :end-line 8}]
           (anchors/source-ranges src))
        "unnamed (comment 1) is skipped; metadata does not hide the name")
    (is (= [] (anchors/source-ranges "(defn f [] 1)"))
        "no ns form, no qns")))

(deftest handle-recipe-certificate-carries-anchors
  (let [tmp  (java.io.File/createTempFile "pccr_anchor" ".clj")
        body (fn [params]
               ;; the reply is JSON, which escapes "/" as "\/"
               (str/replace (str (:text (h/handle-recipe
                                         (merge {:recipe "eq-nil-to-nil-pred"
                                                 :file (.getAbsolutePath tmp)}
                                                params))))
                            "\\/" "/"))]
    (try
      (spit tmp "(ns pccr-anchor-demo)\n(defn check [x] (= nil x))\n")
      (testing "the disk adapter names the form holding the match"
        (let [out (body {})]
          (is (str/includes? out "\"matches\":1"))
          (is (str/includes? out "\"anchors\":[\"pccr-anchor-demo/check\"]"))))
      (testing "an injected port is the one consulted"
        (let [out (body {:form-index (stub {(.getAbsolutePath tmp)
                                            [{:qn "stub.ns/held"
                                              :line 1 :end-line 9}]})})]
          (is (str/includes? out "\"anchors\":[\"stub.ns/held\"]"))
          (is (not (str/includes? out "pccr-anchor-demo/check")))))
      (finally (.delete tmp)))))
