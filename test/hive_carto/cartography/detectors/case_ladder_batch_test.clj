;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.case-ladder-batch-test
  "Trifecta for the batch slicing path of the case-ladder detector:
   `file-source->rows` (pure) and `entries->rows` over a STUB source port —
   one read per file, every defn sliced from that one read."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.cartography.detectors.case-ladder :as cl]
            [rewrite-clj.zip :as z]))

(def ^:private src
  (str "(ns demo.shapes\n"
       "  (:require [clojure.string :as str]))\n"
       "\n"
       "(defn area [shape]\n"
       "  (case (:kind shape)\n"
       "    :circle (* 3 (:r shape))\n"
       "    :square (* (:s shape) (:s shape))\n"
       "    :tri    0))\n"
       "\n"
       ";; a comment between forms\n"
       "(defn- plain [x] (inc x))\n"
       "\n"
       "(defn label [shape]\n"
       "  (case (:kind shape)\n"
       "    :circle \"c\"\n"
       "    \"other\"))\n"))

(def ^:private entries
  [{:qn "demo.shapes/area"  :line 4}
   {:qn "demo.shapes/plain" :line 11}
   {:qn "demo.shapes/label" :line 13}])

;; ---------------------------------------------------------------------------
;; Golden
;; ---------------------------------------------------------------------------

(deftest file-source->rows-golden
  (let [rows (cl/file-source->rows {:file "f.clj" :source src :entries entries})
        by   (into {} (map (juxt :qn identity)) rows)]
    (testing "only the two ladders produce rows"
      (is (= #{"demo.shapes/area" "demo.shapes/label"} (set (keys by)))))
    (testing "the closed 3-branch ladder"
      (let [r (by "demo.shapes/area")]
        (is (= [:circle :square :tri] (:variant-keys r)))
        (is (= :kind (:dispatch-key r)))
        (is (false? (:has-default? r)))
        (is (= 0.8 (:confidence r)))
        (is (= 4 (:line r)))
        (is (= "f.clj" (:file r)))
        (is (= [{:ns "clojure.string" :as "str"}] (:requires r)))
        (is (.startsWith ^String (:source r) "(defn area [shape]"))
        (is (.endsWith ^String (:source r) ":tri    0))"))))
    (testing "the open ladder with a default"
      (is (true? (:has-default? (by "demo.shapes/label")))))))

(deftest file-source->rows-stale-line-falls-back-to-name
  (let [rows (cl/file-source->rows {:file "f.clj" :source src
                                    :entries [{:qn "demo.shapes/area" :line 99}]})]
    (is (= ["demo.shapes/area"] (mapv :qn rows)))))

(deftest file-source->rows-nil-and-garbage
  (is (= [] (cl/file-source->rows {:file "f" :source nil :entries entries})))
  (is (= [] (cl/file-source->rows {:file "f" :source "(defn broken [" :entries entries}))))

(deftest file-source->rows-parse-once-equals-three-parse-path
  ;; H2 parse-once: rows from the single shared parse must equal the old
  ;; three-parse path (whole-file z/of-string top-level walk for the form
  ;; text, ns-source->requires, then source->row re-parsing each form
  ;; string) field for field, :source and :requires included.
  (let [batch  (cl/file-source->rows {:file "f.clj" :source src :entries entries})
        reqs   (cl/ns-source->requires src)
        forms  (->> (z/of-string src {:track-position? true})
                    (iterate z/right)
                    (take-while some?)
                    (filter #(= :list (z/tag %)))
                    (into {} (map (fn [loc] [(first (z/position loc)) (z/string loc)]))))
        single (keep (fn [{:keys [qn line]}]
                       (cl/source->row {:qn qn :file "f.clj" :line line
                                        :source (forms line) :requires reqs}))
                     entries)]
    (is (= 2 (count batch)))
    (is (= single batch))))

(deftest entries->rows-reads-each-file-once
  (let [reads (atom [])
        port  (fn [f] (swap! reads conj f) (when (= f "a.clj") src))
        rows  (cl/entries->rows port (constantly nil)
                                (concat (map #(assoc % :file "a.clj") entries)
                                        [{:qn "x/y" :line 1 :file "missing.clj"}]
                                        ;; duplicate qn (defn + defn- enumeration overlap)
                                        [{:qn "demo.shapes/area" :line 4 :file "a.clj"}]))]
    (is (= ["a.clj" "missing.clj"] @reads) "exactly one read per distinct file")
    (is (= 2 (count rows)) "duplicate qn emitted once")))

(deftest entries->rows-fallback-for-fileless
  (let [seen (atom [])
        rows (cl/entries->rows (fn [_] (throw (ex-info "no read expected" {})))
                               (fn [e] (swap! seen conj (:qn e)) {:qn (:qn e)})
                               [{:qn "n/a" :line 1}])]
    (is (= ["n/a"] @seen))
    (is (= [{:qn "n/a"}] rows))))

;; ---------------------------------------------------------------------------
;; Property: batch slicing == per-form parse
;; ---------------------------------------------------------------------------

(def ^:private gen-kw (gen/elements [:a :b :c :d :e :f]))

(def ^:private gen-defn-src
  (gen/let [nm   (gen/elements ["f1" "f2" "f3" "f4" "f5"])
            ks   (gen/vector-distinct gen-kw {:min-elements 1 :max-elements 5})
            dflt gen/boolean]
    {:name nm
     :src  (str "(defn " nm " [m]\n  (case (:kind m)\n"
                (apply str (map #(str "    " % " 1\n") ks))
                (when dflt "    0\n")
                "    ))")}))

(defspec batch-slice-matches-single-form-parse 50
  (prop/for-all [forms (gen/vector-distinct-by :name gen-defn-src {:min-elements 1 :max-elements 5})]
    (let [lines   (reductions + 1 (map #(inc (count (re-seq #"\n" (:src %)))) forms))
          source  (apply str (map #(str (:src %) "\n") forms))
          es      (mapv (fn [f l] {:qn (str "p/" (:name f)) :line l}) forms lines)
          batch   (cl/file-source->rows {:file "g.clj" :source source :entries es})
          single  (remove nil?
                          (map (fn [f e] (cl/source->row {:qn (:qn e) :file "g.clj"
                                                          :line (:line e) :source (:src f)}))
                               forms es))]
      (and (= (count forms) (count batch))
           (= (map #(dissoc % :requires) batch) single)))))
