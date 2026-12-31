;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.proto-source-test
  "The property that matters: an :implements edge exists because the SOURCE
   names it. The predecessor paired every defrecord with every protocol in the
   project, so `carto implements <record>` answered with the whole repo.

   Hermetic — writes its own tiny project into a temp dir and synthesizes the
   var-defs clojure-lsp would have produced. No store, no fixture, no scan."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan.proto-source :as ps]))

(defn- tmp-file!
  "Write `content` to a fresh temp .clj file and return its absolute path."
  [stem content]
  (let [f (java.io.File/createTempFile stem ".clj")]
    (.deleteOnExit f)
    (spit f content)
    (.getAbsolutePath f)))

(defn- proto-vd [ns-sym name-sym]
  {:ns ns-sym :name name-sym :defined-by 'clojure.core/defprotocol})

(defn- impl-vd [ns-sym name-sym file row defined-by]
  {:ns ns-sym :name name-sym :file file :row row :defined-by defined-by})

(defn- impl-pairs
  "Graph :impls projected to comparable [protocol-ns protocol-name impl-name] tuples."
  [graph]
  (into #{} (map (juxt :protocol-ns :protocol-name :impl-name)) (:impls graph)))

;; Rows are load-bearing — the readers extract the form AT a line.
;;  1 (ns ...)
;;  3 (defrecord Rec1 ...)
;;  7 (deftype Ty1 ...)
(def ^:private aliased-src
  (str "(ns fake.impls (:require [fake.protos :as p]))\n"
       "\n"
       "(defrecord Rec1 []\n"
       "  p/IAlpha\n"
       "  (a [_] 1))\n"
       "\n"
       "(deftype Ty1 []\n"
       "  p/IBeta\n"
       "  (b [_] 2))\n"))

(deftest names-only-the-protocols-the-source-names
  (testing "two records, two protocols — two edges, not the four-way cross join"
    (let [path (tmp-file! "proto-aliased" aliased-src)
          vds  [(proto-vd 'fake.protos 'IAlpha)
                (proto-vd 'fake.protos 'IBeta)
                (impl-vd 'fake.impls 'Rec1 path 3 'clojure.core/defrecord)
                (impl-vd 'fake.impls 'Ty1  path 7 'clojure.core/deftype)]
          g    (ps/proto-graph vds)]
      (is (= 2 (count (:impls g)))
          "the cross join would give 4")
      (is (= #{['fake.protos 'IAlpha 'Rec1]
               ['fake.protos 'IBeta  'Ty1]}
             (impl-pairs g)))
      (is (= #{:defrecord :deftype} (set (map :impl-kind (:impls g)))))
      (is (= 2 (count (:protocols g))))
      (is (= 2 (count (:edges g))))
      (is (every? #(= :implements (:relation %)) (:edges g))))))

(deftest host-interfaces-assert-nothing
  (testing "a Java interface in the protocol position is not in the index, so no edge"
    (let [src  (str "(ns fake.host)\n"
                    "\n"
                    "(defrecord R []\n"
                    "  java.io.Closeable\n"
                    "  (close [_] nil))\n")
          path (tmp-file! "proto-host" src)
          vds  [(proto-vd 'fake.protos 'IAlpha)
                (impl-vd 'fake.host 'R path 3 'clojure.core/defrecord)]]
      (is (empty? (:impls (ps/proto-graph vds)))))))

(deftest ambiguous-bare-name-yields-no-edge
  (testing "a bare name owned by two namespaces stays unresolved — under-report, never guess"
    (let [src  (str "(ns fake.bare)\n"
                    "\n"
                    "(defrecord R []\n"
                    "  IShared\n"
                    "  (m [_] nil))\n")
          path (tmp-file! "proto-bare" src)
          two  [(proto-vd 'owner.one 'IShared)
                (proto-vd 'owner.two 'IShared)
                (impl-vd 'fake.bare 'R path 3 'clojure.core/defrecord)]
          one  [(proto-vd 'owner.one 'IShared)
                (impl-vd 'fake.bare 'R path 3 'clojure.core/defrecord)]]
      (is (empty? (:impls (ps/proto-graph two)))
          "ambiguous: no edge")
      (is (= #{['owner.one 'IShared 'R]} (impl-pairs (ps/proto-graph one)))
          "unambiguous: the one owner wins"))))

(deftest same-ns-protocol-resolves-to-itself
  (testing "a bare name the impl's OWN namespace defines resolves there first"
    (let [src  (str "(ns fake.self)\n"
                    "\n"
                    "(defprotocol ILocal (m [this]))\n"
                    "\n"
                    "(defrecord R []\n"
                    "  ILocal\n"
                    "  (m [_] nil))\n")
          path (tmp-file! "proto-self" src)
          vds  [(proto-vd 'fake.self  'ILocal)
                (proto-vd 'other.ns   'ILocal)
                (impl-vd 'fake.self 'R path 5 'clojure.core/defrecord)]]
      (is (= #{['fake.self 'ILocal 'R]} (impl-pairs (ps/proto-graph vds)))
          "own-namespace ownership beats the ambiguity rule"))))

(deftest missing-file-is-a-miss-not-a-throw
  (testing "a var-def whose file vanished between analysis and this read"
    (let [vds [(proto-vd 'fake.protos 'IAlpha)
               (impl-vd 'fake.gone 'R "/nonexistent/definitely/not/here.clj" 3
                        'clojure.core/defrecord)]]
      (is (empty? (:impls (ps/proto-graph vds)))))))

(def ^:private clean-impl-src
  ;;  1 (ns ...)
  ;;  3 (defrecord Fine ...)  — reads clean, resolves p/IAlpha
  (str "(ns fake.clean (:require [fake.protos :as p]))\n"
       "\n"
       "(defrecord Fine []\n"
       "  p/IAlpha\n"
       "  (a [_] 1))\n"))

(def ^:private unreadable-impl-src
  ;; Body names 'a/b/c, which clojure.core reads but clojure.tools.reader
  ;; REJECTS ("Invalid symbol"). hive-shape's extract-form-at-line reads the
  ;; whole file, so the WHOLE file's proto edges are unrecoverable — the fix
  ;; isolates it to that file, never an abort of the scan's edge phase.
  (str "(ns fake.rough (:require [fake.protos :as p]))\n"
       "\n"
       "(defrecord Bad []\n"
       "  p/IBeta\n"
       "  (b [_] (name 'a/b/c)))\n"))

(deftest an-unreadable-file-is-isolated-not-a-scope-abort
  (testing "a file with a form clojure.tools.reader rejects (the multi-slash
            symbol 'a/b/c) drops just THAT file's proto edges — proto-graph
            never throws it out to abort the whole scan's edge phase (the
            cloture bug), and other files still resolve"
    (let [clean (tmp-file! "proto-clean" clean-impl-src)
          rough (tmp-file! "proto-rough" unreadable-impl-src)
          vds   [(proto-vd 'fake.protos 'IAlpha)
                 (proto-vd 'fake.protos 'IBeta)
                 (impl-vd 'fake.clean 'Fine clean 3 'clojure.core/defrecord)
                 (impl-vd 'fake.rough 'Bad  rough 3 'clojure.core/defrecord)]
          g     (ps/proto-graph vds)]
      (is (map? g) "proto-graph returns a graph, it does not throw")
      (is (contains? (impl-pairs g) ['fake.protos 'IAlpha 'Fine])
          "the readable file is still indexed")
      (is (every? #(not= 'Bad (nth % 2)) (impl-pairs g))
          "the unreadable file contributes no edge, but silently — not by abort"))))

(deftest file-uri-paths-are-read
  (testing ":file arrives from clojure-lsp as a file: URI"
    (let [path (tmp-file! "proto-uri" aliased-src)
          vds  [(proto-vd 'fake.protos 'IAlpha)
                (impl-vd 'fake.impls 'Rec1 (str "file://" path) 3
                         'clojure.core/defrecord)]]
      (is (= #{['fake.protos 'IAlpha 'Rec1]} (impl-pairs (ps/proto-graph vds)))))))

(deftest protocol-index-flags-ambiguous-owners
  (testing "index maps a protocol name to every namespace that defines it"
    (let [idx (ps/protocol-index [(proto-vd 'a.one 'IDup)
                                  (proto-vd 'a.two 'IDup)
                                  (proto-vd 'a.one 'ISolo)
                                  {:ns 'a.one :name 'not-a-protocol
                                   :defined-by 'clojure.core/defn}])]
      (is (= #{"a.one" "a.two"} (get idx "IDup")))
      (is (= #{"a.one"} (get idx "ISolo")))
      (is (nil? (get idx "not-a-protocol"))
          "only defprotocol var-defs enter the index"))))

(deftest resolve-protocol-honours-the-alias-map
  (testing "an alias resolves through the file's own ns form, not by name matching"
    (let [index   {"IAlpha" #{"fake.protos"}}
          aliases {"p" "fake.protos"}]
      (is (= ["fake.protos" "IAlpha"]
             (ps/resolve-protocol "p/IAlpha" aliases index "fake.impls")))
      (is (= ["fake.protos" "IAlpha"]
             (ps/resolve-protocol "fake.protos/IAlpha" aliases index "fake.impls"))
          "a fully-qualified name needs no alias")
      (is (nil? (ps/resolve-protocol "q/IAlpha" aliases index "fake.impls"))
          "an unknown alias resolves to nothing, not to a guess"))))
