;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.reprojection-test
  "One success rule for a KG re-projection, and the single entry point that
   applies it: the pure judgement (`reprojection`), the projection-lock plan,
   and `commit/refresh-carto-kg!` through its bound scan port."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.artisan.action-algebra.commit :as commit]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.projection-lock :as plock]
            [hive-carto.carto-editing.reprojection :as reprojection]))

(def ^:private real-failure reprojection/failure)
(def ^:private real-settle reprojection/settle)
(def ^:private real-refresh commit/refresh-carto-kg!)

(def ^:private reports
  {:done            {:snippets 1 :edges 2 :errors []}
   :errors          {:snippets 0 :edges 0 :errors ["lsp down"] :needs-rescan true}
   :needs-rescan    {:snippets 1 :errors [] :needs-rescan true}
   :superseded      {:snippets 1 :errors [] :superseded ["/src/a.clj"]}
   :collect-errors  {:snippets 0 :errors [] :collect-errors ["/src/a.clj: outline exploded"]}
   :nil             nil
   :truthy-non-map  true})

(deftrifecta reprojection-failure reprojection/failure
  {:golden-path "test/golden/hive-carto/reprojection-failure.edn"
   :cases reports
   :gen (gen/one-of [(gen/hash-map :errors (gen/vector gen/string-alphanumeric 0 2)
                                   :needs-rescan gen/boolean)
                     gen/any-printable-equatable])
   :num-tests 100
   :pred (fn [why] (or (nil? why) (string? why)))
   :mutations [["truthy-is-success" (fn [report] (when-not report "did not complete"))]
               ["ignore-needs-rescan" (fn [report] (real-failure (dissoc report :needs-rescan)))]
               ["ignore-collect-errors" (fn [report]
                                          (real-failure (cond-> report
                                                          (map? report) (dissoc :collect-errors))))]
               ["ignore-superseded" (fn [report]
                                      (real-failure (cond-> report
                                                      (map? report) (dissoc :superseded))))]]})

(def ^:private hash-cases
  {:unchanged [{:snippets 1 :errors []} {"/a" "h1"} {"/a" "h1"}]
   :moved     [{:snippets 1 :errors []} {"/a" "h1" "/b" "h2"} {"/a" "h9" "/b" "h2"}]
   :deleted   [{:snippets 1 :errors []} {"/a" "h1"} {"/a" nil}]
   :non-map   [nil {"/a" "h1"} {"/a" "h2"}]})

(deftrifecta reprojection-settle reprojection/settle
  {:golden-path "test/golden/hive-carto/reprojection-settle.edn"
   :apply? true
   :cases hash-cases
   :gen (gen/tuple (gen/return {:errors []})
                   (gen/map gen/string-alphanumeric (gen/elements ["h1" "h2" nil]))
                   (gen/map gen/string-alphanumeric (gen/elements ["h1" "h2" nil])))
   :num-tests 100
   :pred (fn [settled] (or (nil? settled) (map? settled)))
   :mutations [["never-supersede" (fn [report _ _] report)]
               ["compare-keys-only" (fn [report before after]
                                      (real-settle report before
                                                   (zipmap (keys after) (map before (keys after)))))]]})

(deftest a-settled-report-succeeds-exactly-when-no-file-moved
  (doseq [[before after] [[{"/a" "h1"} {"/a" "h1"}]
                          [{"/a" "h1"} {"/a" "h2"}]
                          [{"/a" "h1"} {"/a" nil}]
                          [{"/a" "h1" "/b" "h1"} {"/a" "h1" "/b" "h3"}]]]
    (is (= (= before after)
           (reprojection/succeeded? (reprojection/settle {:errors []} before after))))))

(deftest projection-stripes-are-ascending-and-distinct
  (let [files ["/x/b.clj" "/x/a.clj" "/x/a.clj" nil ""]
        plan  (plock/stripe-plan files)]
    (is (= plan (vec (sort (distinct plan)))))
    (is (= 2 (count plan)))))

(defn- temp-file [content]
  (let [f (java.io.File/createTempFile "reprojection-" ".clj")]
    (spit f content)
    (.getAbsolutePath f)))

(defn- refresh-row
  "One `refresh-carto-kg!` over a temp file with the scan port answering
   REPORT (or throwing it), and, when MOVE?, a write landing while the scan runs."
  [report move?]
  (let [file (temp-file "(ns a)\n")]
    (try
      (binding [commit/*scan-files!* (fn [_]
                                       (when move? (spit file "(ns a)\n(def moved 1)\n"))
                                       (if (instance? Throwable report) (throw report) report))]
        (let [answer (commit/refresh-carto-kg! [file] "reprojection-test")]
          {:succeeded? (reprojection/succeeded? answer)
           :superseded? (boolean (seq (:superseded answer)))
           :errors (mapv #(first (str/split-lines (str %))) (:errors answer))}))
      (finally (io/delete-file file true)))))

(def ^:private refresh-cases
  {:done       [{:snippets 1 :errors []} false]
   :errors     [{:snippets 0 :errors ["lsp down"] :needs-rescan true} false]
   :moved      [{:snippets 1 :errors []} true]
   :threw      [(ex-info "scan exploded" {}) false]})

(defn refresh-rows
  "Golden rows of `refresh-carto-kg!` through its bound scan port."
  []
  (into (sorted-map) (for [[k [report move?]] refresh-cases] [k (refresh-row report move?)])))

(deftrifecta refresh-carto-kg-entry commit/refresh-carto-kg!
  {:golden-path "test/golden/hive-carto/refresh-carto-kg.edn"
   :golden-expr (refresh-rows)
   :gen (gen/tuple (gen/return ["/nonexistent/reprojection-test.clj"]) (gen/return nil))
   :apply? true
   :num-tests 10
   :pred (fn [answer] (or (nil? answer) (map? answer)))
   :mutations [["no-settle" (fn [files scope]
                              (when (and scope (seq files))
                                (commit/*scan-files!* {:scope scope :files (vec files)})))]
               ["rescue-nil" (fn [files scope]
                               (when (and scope (seq files))
                                 (try (commit/*scan-files!* {:scope scope :files (vec files)})
                                      (catch Throwable _ nil))))]
               ["settle-ignored" (fn [files scope]
                                   (let [answer (real-refresh files scope)]
                                     (cond-> answer (map? answer) (dissoc :superseded))))]]
   :assert (fn []
             (is (= {:done   {:succeeded? true :superseded? false :errors []}
                     :errors {:succeeded? false :superseded? false :errors ["lsp down"]}
                     :moved  {:succeeded? false :superseded? true :errors []}
                     :threw  {:succeeded? false :superseded? false
                              :errors ["KG re-projection threw: scan exploded"]}}
                    (refresh-rows))))})

(deftest a-projection-that-read-superseded-bytes-is-not-a-success
  ;; Fails on 60b88d7: refresh-carto-kg! answered the scan's truthy report
  ;; whatever happened to the file meanwhile, and callers cleared on truthy.
  (testing "a write landing during the scan supersedes the projection"
    (is (= {:succeeded? false :superseded? true :errors []}
           (refresh-row {:snippets 1 :errors []} true))))
  (testing "a scan reporting errors is not a success"
    (is (false? (:succeeded? (refresh-row {:snippets 0 :errors ["lsp down"]} false)))))
  (testing "the hash check names the canonical path"
    (let [file (temp-file "(ns a)\n")]
      (try
        (is (= {(fg/canonical-path file) (fg/file-hash file)} (plock/disk-hashes [file])))
        (finally (io/delete-file file true))))))
