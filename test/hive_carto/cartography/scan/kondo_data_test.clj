;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.kondo-data-test
  "The kondo-direct provider must be shape-faithful to the resolve-lsp-data
   contract: same keys, file:// URIs, and complete call-site coordinates."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan.edge :as edge]
            [hive-carto.cartography.scan.kondo-data :as kd]
            [hive-shape.fs.source-exts :as ext]
            [hive-test.trifecta :refer [deftrifecta]]
            [clojure.test.check.generators]))

(def ^:private kondo-analysis-fixture
  "A raw clj-kondo analysis map as `resolve-for-files` receives it."
  {:var-definitions
   [{:ns 'acme.core :name 'greet :filename "/tmp/acme/core.clj"
     :row 3 :col 1 :end-row 5 :arglist-strs ["[who]"]
     :defined-by 'clojure.core/defn}
    {:ns 'acme.core :name 'secret :filename "/tmp/acme/core.clj"
     :row 7 :col 1 :end-row 7 :private true
     :defined-by 'clojure.core/def}]
   :var-usages
   [{:from 'acme.core :from-var 'greet :to 'clojure.core :name 'str
     :filename "/tmp/acme/core.clj" :row 4 :col 3}
    ;; top-level usage — no :from-var — must be excluded like the LSP extractor
    {:from 'acme.core :to 'clojure.core :name 'println
     :filename "/tmp/acme/core.clj" :row 9 :col 1}]})

(def ^:private interop-analysis-fixture
  "Kondo's Java class usages include imports and methods; only called methods
   inside a named caller may produce edges."
  {:var-definitions [{:ns 'acme.core :name 'tick :filename "/tmp/acme/core.clj"
                      :row 3 :end-row 8 :defined-by 'clojure.core/defn}]
   :java-class-usages [{:class "java.lang.System" :method-name "currentTimeMillis"
                        :call true :filename "/tmp/acme/core.clj" :row 4 :col 5}
                       {:class "java.net.InetAddress" :filename "/tmp/acme/core.clj"
                        :row 1 :col 10}
                       {:class "java.lang.Thread" :method-name "sleep" :call false
                        :filename "/tmp/acme/core.clj" :row 5 :col 5}
                       {:class "java.lang.System" :method-name "nanoTime" :call true
                        :filename "/tmp/acme/core.clj" :row 9 :col 2}]})

(deftrifecta interop-calls-are-attributed-without-import-edges
  hive-carto.cartography.scan.kondo-data/analysis->lsp-data
  {:golden-path "test/golden/cartography/scan/kondo-interop.edn"
   :cases {:method [interop-analysis-fixture]}
   :property {:gen (clojure.test.check.generators/return [interop-analysis-fixture])
              :pred (fn [{:keys [call-graph]}]
                      (= [{:caller-ns 'acme.core :caller-fn 'tick
                           :callee-ns 'java.lang.System :callee-fn 'currentTimeMillis
                           :file "file:///tmp/acme/core.clj" :row 4 :col 5}]
                         call-graph))}
   :mutants {:lost-method (fn [_] {:var-defs [] :call-graph [] :ns-graph []})}})

(deftest the-projection-is-shape-faithful-to-the-lsp-contract
  (let [{:keys [var-defs call-graph ns-graph]}
        (kd/analysis->lsp-data kondo-analysis-fixture)]
    (testing "var-defs carry the exact keys the pipeline consumes"
      (is (= 2 (count var-defs)))
      (let [greet (first var-defs)]
        (is (= {:ns 'acme.core :name 'greet
                :file "file:///tmp/acme/core.clj"
                :row 3 :col 1 :end-row 5
                :arglists ["[who]"]
                :private? false :macro? false
                :defined-by 'clojure.core/defn}
               greet)))
      (is (true? (:private? (second var-defs)))
          "kondo's truthy :private must become :private? true"))
    (testing "call rows are the LSP edge shape plus the exact column"
      (is (= [{:caller-ns 'acme.core :caller-fn 'greet
               :callee-ns 'clojure.core :callee-fn 'str
               :file "file:///tmp/acme/core.clj" :row 4 :col 3}]
             call-graph)
          "the top-level :from-var-less usage must not become an edge"))
    (testing "ns-graph is present (empty) so the contract keys are total"
      (is (= [] ns-graph)))))

(deftest clj-file?-admits-every-analyzer-surfaced-dialect
  ;; Drawn from the registry's analyzer half rather than from a list spelled
  ;; here: this gate decides whether a file's kondo rows are ingested at all,
  ;; so an extension it drops is indexed by nothing.
  (testing "true for every extension the analyzer surfaces"
    (doseq [e ext/lsp-source-exts]
      (testing e
        (is (true? (kd/clj-file? (str "/tmp/acme/core" e)))))))
  (testing "false for the fs-walked half, which the analyzer does not surface"
    (doseq [e ext/fs-walked-source-exts]
      (testing e
        (is (false? (kd/clj-file? (str "/tmp/acme/core" e)))))))
  (testing "total over non-strings"
    (is (false? (kd/clj-file? nil)))
    (is (false? (kd/clj-file? 42)))))

(def ^:private kondo-defrecord-fixture
  "A raw analysis map whose calls sit in a defrecord body, where clj-kondo
   reports no :from-var."
  {:var-definitions
   [{:ns 'acme.hot :name 'Remount :filename "/tmp/acme/hot.clj"
     :row 10 :col 1 :end-row 20 :defined-by 'clojure.core/defrecord}
    {:ns 'acme.hot :name '->Remount :filename "/tmp/acme/hot.clj"
     :row 10 :col 1 :end-row 20 :defined-by 'clojure.core/defrecord}
    {:ns 'acme.hot :name 'map->Remount :filename "/tmp/acme/hot.clj"
     :row 10 :col 1 :end-row 20 :defined-by 'clojure.core/defrecord}
    {:ns 'acme.hot :name 'plain :filename "/tmp/acme/hot.clj"
     :row 30 :col 1 :end-row 32 :defined-by 'clojure.core/defn}]
   :var-usages
   [;; the defrecord HEAD row: the defining macro must never become a callee
    {:from 'acme.hot :to 'clojure.core :name 'defrecord
     :filename "/tmp/acme/hot.clj" :row 10 :col 1}
    ;; a call in the record's method body, which kondo attributes to no var
    {:from 'acme.hot :to 'acme.port :name '-mount!
     :filename "/tmp/acme/hot.clj" :row 15 :col 7}
    ;; the same row range in a DIFFERENT file must not be attributed
    {:from 'acme.other :to 'acme.port :name '-mount!
     :filename "/tmp/acme/other.clj" :row 15 :col 7}
    ;; an ordinary attributed call is carried through untouched
    {:from 'acme.hot :from-var 'plain :to 'clojure.core :name 'inc
     :filename "/tmp/acme/hot.clj" :row 31 :col 3}]})

(deftest a-defrecord-body-call-is-attributed-to-the-record
  (let [{:keys [call-graph]} (kd/analysis->lsp-data kondo-defrecord-fixture)]
    (testing "the body call becomes an edge, the ordinary one is unchanged"
      (is (= [{:caller-ns 'acme.hot :caller-fn 'Remount
               :callee-ns 'acme.port :callee-fn '-mount!
               :file "file:///tmp/acme/hot.clj" :row 15 :col 7}
              {:caller-ns 'acme.hot :caller-fn 'plain
               :callee-ns 'clojure.core :callee-fn 'inc
               :file "file:///tmp/acme/hot.clj" :row 31 :col 3}]
             call-graph)))
    (testing "the record's own name wins over its generated constructors"
      (is (= '#{Remount plain} (set (map :caller-fn call-graph)))))
    (testing "the defining macro on the head row is never a callee"
      (is (not-any? #(= 'defrecord (:callee-fn %)) call-graph)))
    (testing "containment is per-file, never by row alone"
      (is (not-any? #(= 'acme.other (:caller-ns %)) call-graph)))))

(deftest kondo-rows-need-no-location-enrichment
  (testing "a projected edge is already a complete occurrence, so the
            incremental scan never re-runs kondo for columns"
    (let [{:keys [call-graph]} (kd/analysis->lsp-data kondo-analysis-fixture)
          normalized (edge/normalize-call-graph call-graph identity)]
      (is (every? edge/complete-occurrence? normalized))
      (is (false? (edge/needs-location-enrichment? normalized))))))

(deftest non-clj-inputs-yield-empty-data-without-running-kondo
  (testing "an .edn/.cljel-only file set answers the empty contract, not an error"
    (is (= {:var-defs [] :call-graph [] :ns-graph []}
           (kd/resolve-for-files {:files ["/tmp/x.edn" "/tmp/y.cljel" nil]}))))
  (testing "clj-file? draws the dialect boundary"
    (is (kd/clj-file? "a/b.clj"))
    (is (kd/clj-file? "a/b.cljc"))
    (is (kd/clj-file? "a/b.cljs"))
    (is (not (kd/clj-file? "a/b.cljel")))
    (is (not (kd/clj-file? "a/b.edn")))
    (is (not (kd/clj-file? nil)))))

(deftest a-real-file-round-trips-through-the-live-analyzer
  (testing "resolve-for-files over a real source file yields defs + edges with
            absolute file:// URIs and integer coordinates"
    (let [tmp (io/file (System/getProperty "java.io.tmpdir")
                       (str "kondo-data-test-" (System/nanoTime) ".clj"))]
      (try
        (spit tmp "(ns kondo-data-test.sample)\n(defn caller [x]\n  (inc x)\n  (System/currentTimeMillis))\n")
        (let [{:keys [var-defs call-graph error]}
              (kd/resolve-for-files {:files [(.getAbsolutePath tmp)]})]
          (is (nil? error))
          (is (= ['caller] (map :name var-defs)))
          (is (= ["[x]"] (:arglists (first var-defs))))
          (is (clojure.string/starts-with? (:file (first var-defs)) "file:///"))
          (is (= 2 (count call-graph)))
          (let [e (first call-graph)]
            (is (= 'clojure.core (:callee-ns e)))
            (is (= 'inc (:callee-fn e)))
            (is (integer? (:col e))))
          (let [e (second call-graph)]
            (is (= 'kondo-data-test.sample (:caller-ns e)))
            (is (= "caller" (str (:caller-fn e))))
            (is (= 'java.lang.System (:callee-ns e)))
            (is (= 'currentTimeMillis (:callee-fn e)))
            (is (= 4 (:row e)))
            (is (integer? (:col e)))))
        (finally (.delete tmp))))))