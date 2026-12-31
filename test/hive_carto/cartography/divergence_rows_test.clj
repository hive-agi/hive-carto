;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.divergence-rows-test
  "The divergence probe over a file holding more than 200 index rows: it reads
   every row of the file, and only the fields it uses. The previous query
   stopped at the store default of 200 rows, so every form past row 200 was
   reported missing."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.divergence :as dv]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.ports :as mem]))

(defn- big-file-fixture!
  "A temp file `src/acme/big.clj` of `n` top-level defns and one row per form
   (the ns form included) under `pid`, ids minted as the scanner mints them."
  [n pid]
  (let [dir  (.toFile (java.nio.file.Files/createTempDirectory
                       "carto-drift-probe" (make-array java.nio.file.attribute.FileAttribute 0)))
        file (io/file dir "src" "acme" "big.clj")]
    (io/make-parents file)
    (spit file (str "(ns acme.big)\n\n"
                    (str/join "\n\n" (map #(str "(defn f" % " [] " % ")") (range n)))
                    "\n"))
    (let [path (.getAbsolutePath file)
          row  (fn [qn line]
                 {:id         (str (digest/generate-entry-id qn pid))
                  :project-id pid
                  :type       "snippet"
                  :content    (apply str (take 600 (repeat \x)))
                  :tags       ["carto" (str "file:" path) "ns:acme.big"
                               (str "qn:" qn) (str "line:" line)]})
          rows (into [(row "acme.big/ns" 1)]
                     (map (fn [i] (row (str "acme.big/f" i) (+ 3 (* 2 i)))))
                     (range n))]
      {:file path :dir dir :rows rows})))

(defn- recording-store
  "An IMemoryStore over `rows` that records every query-entries call, answers
   with `:output-fields` projected and `:content` dropped, as the facade does."
  [rows calls]
  (reify mem/IMemoryStore
    (connect! [_ _] true)
    (disconnect! [_] true)
    (connected? [_] true)
    (health-check [_] {:ok true})
    (add-entry! [_ e] (:id e))
    (get-entry [_ id] (first (filter #(= id (:id %)) rows)))
    (update-entry! [_ _ _] nil)
    (delete-entry! [_ _] nil)
    (query-entries [_ opts]
      (swap! calls conj opts)
      (let [{:keys [tags project-id project-ids include-content? output-fields]} opts
            pids (or (seq project-ids) (when project-id [project-id]))
            hit  (filter (fn [r]
                           (and (or (nil? pids) (some #{(:project-id r)} pids))
                                (every? (set (:tags r)) tags)))
                         rows)]
        (mapv (fn [r]
                (cond
                  (seq output-fields)
                  (select-keys r (concat [:id] (map #(keyword (name %)) output-fields)))

                  include-content? r
                  :else (dissoc r :content)))
              hit)))
    (search-similar [_ _ _] rows)
    (supports-semantic-search? [_] true)
    (cleanup-expired! [_] {:count 0 :deleted-ids []})
    (entries-expiring-soon [_ _ _] [])
    (find-duplicate [_ _ _ _] nil)
    (store-status [_] {:status :ok})
    (reset-store! [_] nil)))

(deftest a-file-past-200-rows-reports-no-missing-form
  (let [pid   "drift-probe"
        fx    (big-file-fixture! 260 pid)
        calls (atom [])]
    (try
      (ports/with-ports
        (merge (ports/snapshot) {:memory/store (fn [_] (recording-store (:rows fx) calls))})
        (let [probe (dv/default-divergence-probe pid)
              r     (dv/divergence probe (:file fx))]
          (is (some? r) "the probe answers for the file")
          (is (false? (:diverged? r))
              (str "no form is missing past row 200: " (pr-str (take 12 (:missing r)))))
          (is (nil? (:missing r)))
          (is (= 261 (:checked r)))
          (is (= 261 (:agreed r)))
          (testing "the probe's query asks for the fields it uses and never for content"
            (let [q (last @calls)]
              (is (false? (:include-content? q)))
              (is (= #{"id" "tags" "project-id"}
                     (set (map #(name %) (:output-fields q)))))))))
      (finally (.delete (:dir fx))))))
