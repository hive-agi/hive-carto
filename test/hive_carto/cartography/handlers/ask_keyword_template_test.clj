;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.ask-keyword-template-test
  "A structural template holding a keyword literal must match that keyword and
   must be REPORTED as that keyword. JSON renders a keyword as its bare name, so
   an answer echoing the template as data showed `\"block/frontier\"`, which reads
   as a symbol and made a real miss look like a parse bug."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.ask :as handler]))

(defn- with-source [src f]
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                      "carto-ask-kw" (make-array java.nio.file.attribute.FileAttribute 0)))
        file (io/file dir "src" "demo" "reg.clj")]
    (try
      (io/make-parents file)
      (spit file src)
      (f (str (io/file dir "src")))
      (finally
        (.delete file)
        (.delete (.getParentFile file))
        (.delete (io/file dir "src"))
        (.delete dir)))))

(defn- answer [question paths]
  (json/read-str (:text (handler/handle-ask {:question question :paths [paths]}))
                 :key-fn keyword))

(deftest keyword-literal-template-matches-and-is-reported-as-a-keyword
  (with-source "(ns demo.reg)\n(register! :block/frontier f)\n(register! \"block/frontier\" g)\n"
    (fn [src-dir]
      (let [a (answer "(register! :block/frontier ?f)" src-dir)]
        (testing "the keyword matches the keyword and not the string"
          (is (= "structural" (:modality a)))
          (is (= 1 (get-in a [:result :count])))
          (is (= "f" (get-in a [:result :hits 0 :bindings :f]))))
        (testing "the echoed template keeps the colon"
          (is (= "(register! :block/frontier ?f)" (get-in a [:params :pattern]))))))))

(deftest saved-pattern-key-is-reported-as-a-keyword
  (testing "a routed :pattern-key renders with its colon too"
    (is (= {:pattern-key ":silent-catch"}
           (#'handler/render-params {:pattern-key :silent-catch})))
    (is (= {:query "prose"} (#'handler/render-params {:query "prose"})))))
