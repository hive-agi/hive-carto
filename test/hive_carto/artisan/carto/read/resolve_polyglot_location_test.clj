;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.resolve-polyglot-location-test
  "snippet->location over a FOREIGN-tier entry.

   Both of the pre-existing paths are Clojure-shaped: one parses the file to
   locate the form, the other derives a candidate path from the ns tag by the
   Clojure naming convention. A .go/.py/.ts definition satisfies neither, so
   its location came back nil and every caller row referring to it carried a
   nil definition-file/definition-line.

   The scan already measured that location and wrote it onto the entry as
   `file:`/`line:` tags. These tests pin that it is read back."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.java.io :as io]
            [hive-carto.cartography.scan.tags :as tags]
            [hive-carto.artisan.carto.read.resolve :as resolve]))

(defn- tmp-project ^java.io.File []
  (let [d (java.io.File/createTempFile "carto-polyglot-loc" "")]
    (.delete d)
    (.mkdirs d)
    d))

(defn- entry
  [{:keys [ns-name qn file line end-line lang]}]
  {:type    "snippet"
   :content (str "(" qn ")")
   :tags    (tags/entry-tags {:ns-name   ns-name
                              :qualified qn
                              :form-type "method"
                              :vis       "public"
                              :lang      lang
                              :file      file
                              :line      line
                              :end-line  end-line})})

(def ^:private go-source
  "Go that the Clojure reader CANNOT read — `\"a\": 1` is an invalid token.
   A fixture the reader happens to survive would let the parsing path answer
   by accident and the test would pass without the foreign branch existing."
  (str "package main\n\n"
       "import \"fmt\"\n\n"
       "func CreateBoleto(id string) error {\n"
       "\tm := map[string]int{\"a\": 1}\n"
       "\tfmt.Println(m, id)\n"
       "\treturn nil\n"
       "}\n"))

(deftest a-foreign-source-is-located-from-its-recorded-tags
  (testing "a .go definition resolves although it cannot be read as Clojure"
    (let [d (tmp-project)
          f (io/file d "svc.go")]
      (spit f go-source)
      (let [loc (resolve/snippet->location
                 (entry {:ns-name "svc" :qn "svc/CreateBoleto"
                         :file (.getAbsolutePath f) :line 5 :lang :go})
                 (.getAbsolutePath d))]
        (is (= (.getAbsolutePath f) (:file loc)))
        (is (= 5 (:line loc))))))

  (testing "a RELATIVE file tag names nothing openable — the scan must record an absolute one"
    (let [d (tmp-project)]
      (spit (io/file d "svc.go") go-source)
      (is (nil? (resolve/snippet->location
                 (entry {:ns-name "svc" :qn "svc/CreateBoleto"
                         :file "svc.go" :line 5 :lang :go})
                 (.getAbsolutePath d))))))

  (testing "a foreign entry with no line tag reports the file it knows, not a guess"
    (let [d (tmp-project)
          f (io/file d "svc.go")]
      (spit f go-source)
      (let [loc (resolve/snippet->location
                 (entry {:ns-name "svc" :qn "svc/CreateBoleto"
                         :file (.getAbsolutePath f) :line nil :lang :go})
                 (.getAbsolutePath d))]
        (is (= (.getAbsolutePath f) (:file loc)))
        (is (= 1 (:line loc)))))))

(deftest a-foreign-definition-reports-its-EXTENT-not-just-its-start
  ;; The engine measures the end line and the scan renders it into the entry
  ;; preview, so a reader that wants it as a number had to parse the rendering
  ;; back. It travels as a tag now, the same way the start line does.
  (let [d (tmp-project)
        f (io/file d "svc.go")
        _ (spit f go-source)
        located (fn [end-line]
                  (resolve/snippet->location
                   (entry {:ns-name "svc" :qn "svc/CreateBoleto"
                           :file (.getAbsolutePath f) :line 5
                           :end-line end-line :lang :go})
                   (.getAbsolutePath d)))]

    (testing "the recorded end line is read back as a number"
      (is (= 9 (:end-line (located 9)))))

    (testing "an entry indexed before the tag existed reports NO end line"
      (is (nil? (:end-line (located nil)))
          "a start line repeated as an end line would claim every declaration
           is one line long, which is worse than saying nothing"))))

(deftest a-clojure-entry-still-takes-the-parsing-path
  (testing "the form text is extracted, which only the Clojure path can do"
    (let [d (tmp-project)
          f (io/file d "core.clj")]
      (spit f "(ns t.core)\n\n(defn greet [] :hi)\n")
      (let [loc (resolve/snippet->location
                 (entry {:ns-name "t.core" :qn "t.core/greet"
                         :file (.getAbsolutePath f) :line 3 :lang :clj})
                 (.getAbsolutePath d))]
        (is (= (.getAbsolutePath f) (:file loc)))
        (is (some? (:form-text loc))
            "a Clojure source is still located by parsing, not by its tags")
        (testing "and the parse establishes the extent without needing a tag"
          (is (= 3 (:end-line loc))))))))
