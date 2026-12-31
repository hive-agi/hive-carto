;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.cbm-engine-contract-test
  "The SHAPE of the real engine's answer, read through the cbm adapter.

   `engine-answers-in-a-shape-the-adapter-reads` runs the installed
   codebase-memory-mcp once against a one-file Python fixture: index it, read
   its nodes and its edges, and check each answer's shape, never its size.
   When the binary is not on PATH the test prints SKIP and asserts nothing.
   When it is present and answers in a shape the adapter cannot read, the
   test fails.

   The two `stub-engine-...` tests apply the same check to an engine stub
   that renders differently, so the check itself is proven able to fail."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan.polyglot.cbm :as cbm]
            [hive-carto.cartography.scan.polyglot.ports :as ports]))

(def ^:private fixture-source
  "def helper(x):\n    return x\n\n\ndef greet(name):\n    return helper(name)\n")

(def ^:private node-columns
  "Every column the adapter's node projection asks for."
  (into #{} (map #(str/trim (second (str/split % #" AS "))))
        (str/split cbm/node-projection #",")))

(defn- integer-text?
  [v]
  (boolean (re-matches #"\d+" (str v))))

(defn- index-violations
  [index]
  (cond
    (ports/error? index) [(str "index_repository answered an error: " (pr-str index))]
    :else (cond-> []
            (not (true? (:indexed? index)))
            (conj (str "index_repository did not answer status indexed: " (pr-str index)))
            (or (not (string? (:handle index))) (str/blank? (:handle index)))
            (conj (str "index_repository answered no project handle: " (pr-str index)))
            (not (pos-int? (:nodes index)))
            (conj (str "index_repository answered no positive node count: " (pr-str index))))))

(defn- node-violations
  [nodes]
  (if (ports/error? nodes)
    [(str "node read answered an error: " (pr-str nodes))]
    (let [greet (first (filter #(and (= "Function" (get % "label")) (= "greet" (get % "name")))
                               nodes))
          missing (when greet (remove #(contains? greet %) node-columns))]
      (cond-> []
        (nil? greet)
        (conj (str "no Function row named greet among " (count nodes) " node rows"))
        (seq missing)
        (conj (str "the greet row lacks the projected columns " (vec (sort missing))))
        (and greet (not (str/ends-with? (str (get greet "file")) "m.py")))
        (conj (str "the greet row's file column is not m.py: " (pr-str (get greet "file"))))
        (and greet (not (integer-text? (get greet "line"))))
        (conj (str "the greet row's line column is not an integer: " (pr-str (get greet "line"))))))))

(defn- edge-violations
  [edges]
  (if (ports/error? edges)
    [(str "edge read answered an error: " (pr-str edges))]
    (let [{:keys [from to]} (:edge cbm/row-spec)
          call (first (filter #(and (= :calls (:rel %))
                                    (str/ends-with? (str (get % from)) ".greet")
                                    (str/ends-with? (str (get % to)) ".helper"))
                              (:rows edges)))]
      (cond-> []
        (nil? call)
        (conj (str "no CALLS edge from greet to helper among " (count (:rows edges)) " edge rows"))
        (seq (:skipped edges))
        (conj (str "the edge read skipped reads: " (pr-str (:skipped edges))))))))

(defn- violations
  "Index `project-dir` through `analyzer` and read it back. -> {:handle h
   :violations [str]}, empty violations when every answer has the shape the
   adapter reads."
  [analyzer project-dir]
  (let [index (ports/-ensure-index! analyzer project-dir {})
        found (index-violations index)]
    (if (seq found)
      {:handle nil :violations found}
      (let [handle (:handle index)]
        {:handle handle
         :violations (into (node-violations (ports/-nodes analyzer handle))
                           (edge-violations (ports/-edges analyzer handle)))}))))

(defn- fixture-repo!
  []
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                      "carto-cbm-contract" (into-array java.nio.file.attribute.FileAttribute [])))]
    (spit (io/file dir "m.py") fixture-source)
    (.getCanonicalPath dir)))

(defn- delete-tree!
  [^String root]
  (doseq [f (reverse (file-seq (io/file root)))] (.delete ^java.io.File f)))

(deftest engine-answers-in-a-shape-the-adapter-reads
  (let [analyzer (cbm/make-analyzer {:timeout-ms 120000})]
    (if-not (ports/-available? analyzer)
      (println "SKIP engine-answers-in-a-shape-the-adapter-reads:" cbm/default-binary
               "is not on PATH, so the engine contract is not checked")
      (let [repo (fixture-repo!)
            handle (atom nil)]
        (try
          (let [{h :handle found :violations} (violations analyzer repo)]
            (reset! handle h)
            (is (empty? found) (str/join "\n" found)))
          (finally
            (when @handle
              (cbm/run-cli analyzer "delete_project" {:project @handle}))
            (delete-tree! repo)))))))

(def ^:private captured-index-answer
  "{\"project\":\"m-0000\",\"nodes\":18,\"edges\":18,\"status\":\"indexed\"}")

(defn- stub-engine
  "An analyzer over a fake engine: index_repository answers as engine 0.10.8
   did, query_graph answers `query-answer`."
  [query-answer]
  (cbm/make-analyzer
   {:args-file-fn (constantly "/dev/null")
    :exec-fn (fn [cmd _opts]
               (case (nth cmd 2 nil)
                 "index_repository" {:exit 0 :stdout captured-index-answer :stderr ""}
                 "query_graph"      {:exit 0 :stdout query-answer :stderr ""}
                 {:exit 0 :stdout "" :stderr ""}))}))

(deftest stub-engine-with-a-new-renderer-violates-the-contract
  (testing "a markdown table, which is neither JSON nor the 0.10.8 table"
    (let [{found :violations} (violations (stub-engine "| name | qn |\n|---|---|\n| greet | m.greet |")
                                          "/nonexistent/m")]
      (is (some #(str/starts-with? % "node read answered an error") found) (pr-str found)))))

(deftest stub-engine-with-a-new-envelope-violates-the-contract
  (testing "columns and rows moved under a key the adapter does not read: zero rows, not an error"
    (let [{found :violations} (violations (stub-engine "{\"result\":{\"columns\":[\"name\"],\"rows\":[[\"greet\"]]}}")
                                          "/nonexistent/m")]
      (is (some #(str/starts-with? % "no Function row named greet") found) (pr-str found))
      (is (some #(str/starts-with? % "no CALLS edge") found) (pr-str found)))))
