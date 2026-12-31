;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.move-forms-external-requires-test
  "Regression: move-forms must carry the moved forms' aliased EXTERNAL library
   requires into the target ns. compute-cut-edges derives requires only from KG
   :depends-on edges (indexed carto forms), so external libs (clojure.string
   etc.) were dropped and the moved code failed to compile
   (an earlier bug report, part A)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.move-forms]))

(def ^:private source-external-requires
  (deref (resolve 'hive-carto.carto-editing.move-forms/source-external-requires)))

(deftest carries-used-external-aliases-drops-unused
  (testing "an aliased lib the moved source uses is carried (with :as); an unused one is not"
    (let [tmp  (doto (java.io.File/createTempFile "move-ext-" ".clj") .deleteOnExit)
          _    (spit tmp (str "(ns t.src\n  (:require [clojure.string :as str]\n"
                              "            [clojure.set :as set]))\n"
                              "(defn u [x] (str/join \",\" x))\n"))
          path (.getAbsolutePath tmp)
          forms [{:file path :name "u" :source "(defn u [x] (str/join \",\" x))"}]]
      (is (= [{:ns "clojure.string" :as "str"}] (source-external-requires forms))
          "clojure.string carried with its alias; unused clojure.set excluded"))))

(deftest no-external-requires-when-no-aliased-use
  (testing "a form using no aliased symbols carries nothing"
    (let [tmp  (doto (java.io.File/createTempFile "move-ext-" ".clj") .deleteOnExit)
          _    (spit tmp "(ns t.src (:require [clojure.string :as str]))\n(defn u [x] (inc x))\n")
          path (.getAbsolutePath tmp)
          forms [{:file path :name "u" :source "(defn u [x] (inc x))"}]]
      (is (= [] (source-external-requires forms))))))
