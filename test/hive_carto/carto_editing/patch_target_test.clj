;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.patch-target-test
  "Unit + property tests for first-class CartoPatch targets."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-carto.cartography.handlers.refactor-tx :as refactor-tx]))

(def ^:private src-inline
  (str "(ns my.app.core)\n\n"
       "(defn alpha [x]\n"
       "  (+ x 1))\n"))

(defn- temp-clj-file
  [content]
  (let [f (doto (java.io.File/createTempFile "patch-target-" ".clj")
            .deleteOnExit)]
    (spit f content)
    (.getAbsolutePath f)))

(def ^:private gen-name
  (gen/elements ["alpha" "beta" "gamma" "delta"]))

(def ^:private gen-qn
  (gen/fmap #(str "my.app/" %) gen-name))

(def ^:private gen-file
  (gen/fmap #(str "/tmp/" % ".clj") gen-name))

(def ^:private gen-pos
  (gen/large-integer* {:min 1 :max 80}))

(deftest target-projection-unit
  (testing "qn target projects legacy qn data"
    (let [t (patch/qn-target "my.app/alpha")]
      (is (= "my.app/alpha" (patch/target-qn t)))
      (is (= "my.app/alpha" (patch/target-full-qn t)))
      (is (= "alpha" (patch/target-form-name t)))))
  (testing "dispatch target preserves base qn and full qn"
    (let [t (patch/dispatch-target {:qn "my.app/calc" :dispatch "premium"})]
      (is (= "my.app/calc" (patch/target-qn t)))
      (is (= "my.app/calc::premium" (patch/target-full-qn t)))
      (is (= "calc::premium" (patch/target-form-name t)))))
  (testing "file-position target preserves concrete file and coordinates"
    (let [t (patch/file-position-target {:file "/tmp/a.clj"
                                         :line 10
                                         :col 4
                                         :qn "my.app/alpha"})]
      (is (= "/tmp/a.clj" (patch/target-file t)))
      (is (= 10 (patch/target-line t)))
      (is (= 4 (patch/target-col t))))))

(deftest patch-files-prefers-concrete-target-file
  (let [target (patch/file-position-target {:file "/tmp/real.clj"
                                            :line 3
                                            :col 3
                                            :qn "missing.ns/alpha"})
        p      (patch/carto-patch :patch/replace-form
                                  {:qn "missing.ns/alpha"
                                   :target target
                                   :new-body "(+ 1 2)"})]
    (is (= #{"/tmp/real.clj"} (patch/patch-files p)))
    (is (= "/tmp/real.clj" (patch/op-file p)))
    (is (= "missing.ns/alpha" (patch/op-qn p)))))

(deftest render-preview-includes-target-summary
  (let [target (patch/file-position-target {:file "/tmp/real.clj"
                                            :line 3
                                            :col 3
                                            :qn "my.app/alpha"})
        p      (patch/carto-patch :patch/replace-form
                                  {:qn "my.app/alpha"
                                   :target target
                                   :new-body "(+ 1 2)"})
        op     (first (:operations (patch/render-preview p)))]
    (is (= :replace (:op op)))
    (is (= {:qn "my.app/alpha"
            :full-qn "my.app/alpha"
            :file "/tmp/real.clj"
            :target-line 3
            :target-col 3}
           (:target op)))))

(deftest execute-op-uses-target-coordinates-for-inline-replace
  (testing "target file/line/col reaches write-form-file inline mode"
    (let [path   (temp-clj-file src-inline)
          target (patch/file-position-target {:file path
                                              :line 4
                                              :col 3
                                              :qn "my.app.core/alpha"})
          p      (patch/carto-patch :patch/replace-form
                                    {:qn "my.app.core/alpha"
                                     :target target
                                     :new-body "(* x 2)"})
          res    (patch-apply/execute-op! p)]
      (is (not (r/err? res)) (pr-str res))
      (is (str/includes? (slurp path) "(* x 2)"))
      (is (str/includes? (slurp path) "(defn alpha [x]")))))

(deftest refactor-tx-preserves-target-data
  (let [spec->patch @#'refactor-tx/spec->patch
        p           (spec->patch {:op :replace-form
                                  :qn "my.app/alpha"
                                  :file "/tmp/alpha.clj"
                                  :target-line 4
                                  :target-col 3
                                  :new-body "(* x 2)"}
                                 0)]
    (is (= :patch/replace-form (:adt/variant p)))
    (is (patch/code-target? (:target p)))
    (is (= "/tmp/alpha.clj" (patch/target-file p)))
    (is (= 4 (patch/target-line p)))
    (is (= 3 (patch/target-col p)))))

(tc/defspec target-legacy-map-preserves-qn-file-and-position 100
  (prop/for-all [qn gen-qn
                 file gen-file
                 line gen-pos
                 col gen-pos]
    (let [t (patch/file-position-target {:file file :line line :col col :qn qn})
          m (patch/target->legacy-map t)]
      (and (= qn (:qn m))
           (= qn (:full-qn m))
           (= file (:file m))
           (= line (:target-line m))
           (= col (:target-col m))))))

(tc/defspec targeted-patch-files-use-target-file 100
  (prop/for-all [qn gen-qn
                 file gen-file
                 line gen-pos
                 col gen-pos]
    (let [target (patch/file-position-target {:file file :line line :col col :qn qn})
          p      (patch/carto-patch :patch/replace-form
                                    {:qn qn :target target :new-body "(+ 1 2)"})]
      (= #{file} (patch/patch-files p)))))