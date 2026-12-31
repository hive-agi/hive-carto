;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.test-support.raw-splice-source
  "A malformed Clojure source a raw-splice test can repair, alone in its own
   temporary directory so the test can also take that directory away."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [hive-carto.cartography.handlers.raw-splice :as raw-splice]))

(def malformed "(ns broken)\n(defn x [] [1 2)\n")

(def repaired "(ns broken)\n(defn x [] [1 2])\n")

(def repair
  "The range and text that turn `malformed` into `repaired`."
  {:start-line 2 :start-col 16 :end-line 2 :end-col 17 :new-text "])"})

(defn source-in-own-dir
  "A `malformed` source alone in a fresh directory. -> {:dir File :file path}"
  []
  (let [dir  (.toFile (java.nio.file.Files/createTempDirectory
                       "carto-raw-splice-"
                       (make-array java.nio.file.attribute.FileAttribute 0)))
        file (io/file dir "broken.clj")]
    (spit file malformed)
    {:dir dir :file (.getAbsolutePath file)}))

(defn discard!
  "Remove a `source-in-own-dir` source and its directory, whatever is left."
  [{:keys [dir file]}]
  (.delete (io/file file))
  (.delete (io/file dir)))

(defn splice!
  "Apply `repair` to FILE in scope raw-splice-test; the handler's MCP answer."
  [file]
  (raw-splice/handle-raw-splice
   (merge {:file file :scope "raw-splice-test" :apply? true} repair)))

(defn payload
  "The JSON payload of an MCP text answer, keywordized."
  [answer]
  (json/read-str (:text answer) :key-fn keyword))
