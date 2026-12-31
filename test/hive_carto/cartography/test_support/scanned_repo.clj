;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.test-support.scanned-repo
  "A real git repository, indexed by the real scan into an in-memory store.

   No test writes an index row by hand here: what a scan stores for a file, and
   what it leaves out (it stores no hash for a file with an unnamed form), is
   part of what the write verbs have to live with. clj-kondo stands in for the
   clojure-lsp sidecar, the embedder is a constant, and the background read heal
   is off."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.cartography.read-heal :as read-heal]
            [hive-carto.cartography.read-model :as read-model]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.kondo-data :as kondo-data]
            [hive-carto.cartography.scope :as scope]
            [hive-carto.cartography.store-breaker :as breaker]
            [hive-carto.cartography.test-support.mem-slot :as mem-slot]
            [hive-carto.runtime.ports :as ports]
            [hive-carto.structural :as structural]
            [hive-spi.memory.stub :as stub]
            [hive-test.fixtures :as fx])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defonce ^:private serial (atom 0))

(defn- put! [root path content]
  (let [f (io/file root path)] (io/make-parents f) (spit f content)))

(defn- repo!
  "A committed git repository holding `files` ({path content}), and its linked
   worktree on `feat/x`."
  [files]
  (let [root (.getCanonicalFile
              (.toFile (Files/createTempDirectory "carto-scanned" (into-array FileAttribute []))))
        main (io/file root "main")
        wt   (io/file root "wt")
        pid  (str "scanned-" (swap! serial inc))]
    (doseq [[path content] (merge {".hive-project.edn" (pr-str {:project-id pid})
                                   "deps.edn"          "{:paths [\"src\"]}\n"}
                                  files)]
      (put! main path content))
    (fx/init-repo! main)
    (fx/git! main "add" ".")
    (fx/git! main "commit" "-q" "-m" "init")
    (fx/git! main "worktree" "add" "-q" "-b" "feat/x" (.getPath wt))
    {:main (str main) :wt (str wt) :pid pid :wt-scope (str pid "@feat~x")}))

(defn- source-files [dir]
  (->> (file-seq (io/file dir "src"))
       (filter #(.isFile ^java.io.File %))
       (mapv str)))

(defn- scan! [{:keys [main pid]}]
  (scan/scan-project!
   {:scope main
    :ports {:scope-resolver-fn      (fn [_] {:project-id pid :project-dir main})
            :lsp-data-fn            (fn [_] (kondo-data/resolve-for-files
                                             {:files      (source-files main)
                                              :outline-fn structural/outline}))
            :sidecar-degradation-fn (constantly nil)
            :dependency-entries-fn  (constantly [])
            :edge-writer-fn         (fn [edges _] (let [n (count (vec edges))]
                                                    {:requested n :committed n :chunks-err 0}))
            :transactor-present-fn  (constantly true)}}))

(defn- forget-caches! []
  (scope/clear-project-dir-cache!)
  (read-model/clear!)
  (resolve/clear-qn-cache!))

(defn- with-index [{:keys [pid]} f]
  (forget-caches!)
  (let [kg    (mem-slot/create!)
        store (stub/create-store)]
    (try
      (binding [breaker/*slots* (atom {})]
        (with-redefs [read-heal/maybe-heal! (fn [& _] nil)]
          (ports/with-ports (merge (mem-slot/port-map kg)
                                   {:memory/store          (fn [& _] store)
                                    :embedding/embed-batch (fn [_ texts] (mapv (constantly [1.0 0.0 0.0]) texts))
                                    :embedding/configured? (constantly true)
                                    :kg/resolve-project-id (fn [& _] pid)
                                    :kg/infer-scope        (fn [& _] pid)})
            (f))))
      (finally
        (mem-slot/destroy! kg)
        (forget-caches!)))))

(defn answer
  "The body of a tool result."
  [result]
  (json/read-str (:text result) :key-fn keyword))

(defn call-on
  "Scan a repository whose `path` (default src/acme/a.clj) holds `indexed`
   (default `source`), then let the file hold `source` and run `call!` on
   {:main :wt :pid :wt-scope :file}. -> [answer, the file's text after]."
  [{:keys [source indexed path extra]} call!]
  (let [path (or path "src/acme/a.clj")
        repo (repo! (assoc extra path (or indexed source)))
        file (str (:main repo) "/" path)]
    (with-index repo
      (fn []
        (scan! repo)
        (spit file source)
        [(answer (call! (assoc repo :file file))) (slurp file)]))))

(defn without
  "`source` with the one occurrence of `text` replaced by `new-text`."
  [source text new-text]
  (assert (= 1 (count (re-seq (re-pattern (java.util.regex.Pattern/quote text)) source))) text)
  (str/replace source text new-text))
