;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.foreign-write-guard-test
  "[CARTO-FOREIGN-INSERT-HASH-GUARD] an earlier bug report.

   A foreign-tier edit reads the file, plans, then writes. The write now
   carries the hash of the text it read, so a file another writer changed
   in between is refused, nothing is written, and the racer's bytes stay."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.cartography.handlers.foreign-ops :as fo]
            [hive-carto.cartography.lang.ports :as ports]
            [hive-test.trifecta :refer [deftrifecta]]
            [clojure.string :as str]))

(def ^:private error-kinds
  "Ex-data :error values a guarded write can throw, and the reason each maps to."
  {:carto/write-conflict :changed-after-read
   :carto/file-locked    :locked
   :io/other             :unwritable})

(def ^:private failure-args-gen
  (gen/let [kind (gen/elements (keys error-kinds))
            msg  gen/string-alphanumeric]
    ["/x/a.go" {:message msg :data {:error kind :expected kind}}]))

(defn- failure-holds?
  "Every answer is a Failure whose reason matches its error kind and whose
   prose says nothing was written."
  [out]
  (and (map? out)
       (string? (:error out))
       (str/includes? (str/lower-case (:error out)) "nothing written")
       (contains? (set (vals error-kinds)) (:reason out))))

(deftrifecta foreign-write-failure
  hive-carto.cartography.handlers.foreign-ops/write-failure
  {:golden-path "test/golden/cartography/handlers/foreign-write-failure.edn"
   :cases {:conflict ["/x/a.go" {:message "changed" :data {:error :carto/write-conflict}}]
           :locked   ["/x/a.go" {:message "carto edit refused: locked." :data {:error :carto/file-locked}}]
           :disk     ["/x/a.go" {:message "disk full" :data nil}]}
   :apply? true
   :gen failure-args-gen
   :pred failure-holds?
   :property-type :pred-fn
   :num-tests 50
   :mutations [["conflict reported as unwritable"
                (fn [file {:keys [message]}]
                  {:error (str "cannot write " file ": " message "; nothing written")
                   :reason :unwritable})]
               ["claims success" (fn [_ _] {:ok true})]
               ["omits nothing-written"
                (fn [file {:keys [message]}] {:error (str file message) :reason :locked})]]})

(deftest raced-file-is-refused-and-untouched
  (let [f    (doto (java.io.File/createTempFile "carto-race" ".go") (.deleteOnExit))
        path (.getAbsolutePath f)
        ws   (fo/->FileWorkspace (fn [_] nil))
        read (do (spit f "package a\n\nfunc A() {}\n") (ports/read-source ws path))]
    (testing "another writer lands between the read and the write"
      (spit f "package a\n\nfunc Racer() {}\n")
      (let [out (ports/write-source! ws path "package a\n\nfunc B() {}\n"
                                     (fg/content-hash read))]
        (is (= :changed-after-read (:reason out)))
        (is (str/includes? (str/lower-case (:error out)) "nothing written"))
        (is (= "package a\n\nfunc Racer() {}\n" (slurp f)) "the racer's bytes stay")))
    (testing "an unraced write with the read's hash lands"
      (let [now (ports/read-source ws path)
            out (ports/write-source! ws path "package a\n\nfunc C() {}\n"
                                     (fg/content-hash now))]
        (is (= {:ok true} out))
        (is (= "package a\n\nfunc C() {}\n" (slurp (io/file path))))))))
