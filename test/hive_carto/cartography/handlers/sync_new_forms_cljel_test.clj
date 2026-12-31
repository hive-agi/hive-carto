;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.sync-new-forms-cljel-test
  "Regression (CARTO-SYNC-NEW-FORMS, an earlier bug report): an
   incremental rescan of an already indexed .cljel file mints the top-level
   forms ADDED since the last scan, re-mints the edited ones, and leaves the
   removed ones out of the per-file keep set the snippet reconcile retracts
   against, in one pass and without a full scan."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.cartography.test-support.carto-sandbox :as sandbox]
            [hive-carto.cartography.reconcile.entries :as entries]))

(def ^:private before
  "(ns demo.sessions)\n\n(defn register [x] x)\n\n(defn list-all [] (register 1))\n\n(defn gone-later [] 2)\n")

(def ^:private after
  (str "(ns demo.sessions)\n\n(defn register [x] (registry-has-name-p x))\n\n"
       "(defn registry-has-name-p [x] x)\n\n(defn enum-label [k] (name k))\n\n"
       "(defn list-all [] (enum-label (register 1)))\n"))

(defn- rescan
  "scan-files! over one file with snippet reconcile on, its entry indexer, the
   existing-row lookup and the snippet-retraction bridge all served by one
   in-memory store `store` ({id -> entry}). `indexed` records each pass's
   upserts."
  [root file indexed store]
  (binding [scan/*scan-entry-indexer*
            (reify ports/IEntryIndexer
              (-index-chunk! [_ chunk]
                (swap! indexed into chunk)
                (swap! store into (map (juxt :id identity)) chunk)
                (mapv :id chunk)))
            scan/*scan-find-existing* (fn [id] (get @store id))
            entries/*snippet-bridge-port*
            {:query-by-tags (fn [tags _pid]
                              (filter #(every? (set (:tags %)) tags) (vals @store)))
             :delete!       (fn [id] (swap! store dissoc id))
             :file->ns      (constantly "demo.sessions")}]
    (scan/scan-files! {:scope root :files [file] :reconcile-snippets? true})))

(defn- add-update-delete
  "Scan sessions.cljel, rewrite it (two forms added, two edited, one removed)
   and rescan it incrementally. Returns the qns each pass minted, the second
   pass's keep set for the file, its per-kind counts and the qns left in the
   store."
  []
  (sandbox/run!
   {:tree {"deps.edn" "{:paths [\"src\"]}\n"
           "src/demo/sessions.cljel" before}}
   (fn [{:keys [root files]}]
     (let [file      (get files "src/demo/sessions.cljel")
           indexed   (atom [])
           store     (atom {})
           r1        (rescan root file indexed store)
           first-qns (set (map :_qname @indexed))
           _         (reset! indexed [])
           _         (spit file after)
           r2        (rescan root file indexed store)]
       {:first    first-qns
        :second   (set (map :_qname @indexed))
        :file-qns (get-in r2 [:file-qns file])
        :counts   (select-keys r2 [:inserted :updated :retracted])
        :stored   (set (map :_qname (vals @store)))
        :errors   [(:errors r1) (:errors r2)]}))))

(deftest cljel-rescan-mints-added-forms
  (let [{:keys [status value error]} (add-update-delete)
        {:keys [first second file-qns counts stored]} value]
    (is (= :ok status) (pr-str error))
    (testing "baseline scan indexes the original forms"
      (is (every? (or first #{}) ["demo.sessions/register" "demo.sessions/list-all"
                                  "demo.sessions/gone-later"])
          (pr-str value)))
    (testing "the rescan mints the inserted forms"
      (is (contains? second "demo.sessions/registry-has-name-p") (pr-str value))
      (is (contains? second "demo.sessions/enum-label") (pr-str value)))
    (testing "the keep set names added and updated forms, not the removed one"
      (is (contains? file-qns "demo.sessions/enum-label") (pr-str value))
      (is (contains? file-qns "demo.sessions/register") (pr-str value))
      (is (not (contains? file-qns "demo.sessions/gone-later")) (pr-str value)))
    (testing "the result counts inserted, updated and retracted forms apart"
      (is (= 2 (:inserted counts)) (pr-str value))
      (is (= 2 (:updated counts)) (pr-str value))
      (is (= 1 (:retracted counts)) (pr-str value))
      (is (not (contains? stored "demo.sessions/gone-later")) (pr-str value)))))
