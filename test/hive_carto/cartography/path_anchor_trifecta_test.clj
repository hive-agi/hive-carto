;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.path-anchor-trifecta-test
  "Trifecta for the stored-path codec (hive-carto.cartography.path-anchor).

   Subject: `run-codec` takes a root, the set of files present on the host
   and a tag vector, and answers what is STORED (encode) and what a reader
   SEES (decode of the stored tags). Stubs stand in for the filesystem; no
   test touches a real home directory.

   Facets:
   - golden: one case per decode branch (relative, under root, other checkout
     present, re-anchorable, unanchored, no root)
   - property: stored tags never carry an absolute path under the root, and
     decode . encode is the identity on tags under the root
   - mutation: storing absolute, skipping re-anchoring, and returning
     unanchored rows as-is must each break a golden case"
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.path-anchor :as pa]))

(def ^:private root "/w/host-b/proj")

(defn- stub-anchor
  "Anchor port over a fixed root map and a set of present files."
  [roots present]
  (reify pa/IPathAnchor
    (-root [_ pid] (get roots pid))
    (-exists? [_ p] (contains? present p))))

(defn run-codec
  [{:keys [root present tags]}]
  (let [exists? #(contains? (set present) %)
        stored  (pa/encode-tags root (pa/decode-tags root exists? tags))]
    {:stored stored
     :seen   (pa/decode-tags root exists? stored)}))

(def ^:private cases
  {:relative       {:root root :present [] :tags ["carto" "file:src/a.clj"]}
   :under-root     {:root root :present [] :tags ["carto" "file:/w/host-b/proj/src/a.clj"]}
   :other-checkout {:root root :present ["/w/host-b/other/x.clj"]
                    :tags ["carto" "file:/w/host-b/other/x.clj"]}
   :reanchored     {:root root :present ["/w/host-b/proj/src/b.clj"]
                    :tags ["carto" "file:/w/host-a/PP/proj/src/b.clj"]}
   :unanchored     {:root root :present []
                    :tags ["carto" "file:/w/host-a/PP/proj/src/gone.clj"]}
   :no-root        {:root nil :present [] :tags ["carto" "file:/w/host-a/x.clj"]}
   :no-file-tag    {:root root :present [] :tags ["carto" "ns:a"]}})

(defn- stored-safe?
  "No stored file: tag is absolute under the root; the marker is never stored."
  [{:keys [stored]}]
  (and (not-any? #{pa/unanchored-tag} stored)
       (not-any? #(str/starts-with? % (str "file:" root "/")) stored)))

(def ^:private gen-input
  (gen/let [rel  (gen/fmap #(str "src/" % ".clj") gen/string-alphanumeric)
            abs? gen/boolean]
    {:root root :present []
     :tags ["carto" (str "file:" (if abs? (str root "/" rel) rel))]}))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta path-codec-contract
  hive-carto.cartography.path-anchor-trifecta-test/run-codec
  {:golden-path   "test/golden/cartography/path-anchor/codec.edn"
   :cases         cases
   :gen           gen-input
   :pred          stored-safe?
   :property-type :pred
   :num-tests     200
   :mutations
   [["stores-absolute"
     (fn [{:keys [tags]}] {:stored (vec tags) :seen (vec tags)})]
    ["no-reanchor"
     (fn [{:keys [root tags]}]
       (let [stored (pa/encode-tags root tags)]
         {:stored stored :seen (pa/decode-tags root (constantly true) stored)}))]
    ["unanchored-passes-through"
     (fn [{:keys [root tags]}]
       (let [stored (pa/encode-tags root tags)]
         {:stored stored
          :seen   (vec (remove #{pa/unanchored-tag}
                               (pa/decode-tags root (constantly false) stored)))}))]]})

(deftest stored-rows-carry-no-home-path
  (testing "an absolute path under the root is stored relative"
    (is (= ["carto" "file:src/a.clj"]
           (:stored (run-codec (:under-root cases))))))
  (testing "a reader sees the absolute path on THIS host"
    (is (= ["carto" "file:/w/host-b/proj/src/a.clj"]
           (:seen (run-codec (:relative cases))))))
  (testing "a path from another host is re-anchored when the file exists here"
    (is (= ["carto" "file:src/b.clj"] (:stored (run-codec (:reanchored cases))))))
  (testing "a path naming no file here is marked, never returned as locatable"
    (is (pa/unanchored? (:seen (run-codec (:unanchored cases)))))))

(deftest entry-codec-uses-the-port
  (let [a (stub-anchor {"proj" root} #{})]
    (is (= ["file:src/a.clj"]
           (:tags (pa/encode-entry a {:project-id "proj"
                                      :tags ["file:/w/host-b/proj/src/a.clj"]}))))
    (is (= ["file:/w/host-b/proj/src/a.clj"]
           (:tags (pa/decode-entry a nil {:project-id "proj" :tags ["file:src/a.clj"]}))))
    (testing "fallback pid anchors a row without its own project-id"
      (is (= ["file:/w/host-b/proj/src/a.clj"]
             (:tags (pa/decode-entry a "proj" {:tags ["file:src/a.clj"]})))))
    (testing "envelope answers decode their :results"
      (is (= ["file:/w/host-b/proj/x.clj"]
             (-> (pa/decode-result a "proj" {:results [{:tags ["file:x.clj"]}]})
                 :results first :tags))))))

(deftest query-matches-both-spellings
  (is (= [["carto" "file:/w/host-b/proj/src/a.clj"] ["carto" "file:src/a.clj"]]
         (pa/query-tag-variants root ["carto" "file:/w/host-b/proj/src/a.clj"])))
  (is (= [["carto"]] (pa/query-tag-variants root ["carto"]))))

(deftest search-rows-are-compact-and-locatable
  (let [a   (stub-anchor {"proj" root} #{})
        out (pa/locatable-response a "proj"
                                   [{:qn "a/b" :file "/w/host-b/proj/src/a.clj"
                                     :line 3 :preview nil}]
                                   false)]
    (is (= {:results [{:qn "a/b" :file "src/a.clj" :line 3}]
            :roots   {"proj" root}}
           out))
    (testing "verbose keeps the stored row"
      (is (= [{:qn "a/b" :file "/x.clj" :line nil}]
             (:results (pa/locatable-response a "proj" [{:qn "a/b" :file "/x.clj" :line nil}] true)))))))

(deftest a-search-answer-names-the-commit-each-root-was-read-at
  (let [a     (stub-anchor {"proj" root "other" "/w/host-b/other"} #{})
        heads {root "1111111111111111111111111111111111111111"}
        rows  [{:qn "a/b" :file "/w/host-b/proj/src/a.clj" :line 3}
               {:qn "c/d" :file "/w/host-b/other/c.clj" :line 1 :scope "other"}]
        out   (pa/locatable-response a "proj" rows false heads)]
    (is (= {"proj" root "other" "/w/host-b/other"} (:roots out)))
    (testing "a root whose head is known is stated with its sha"
      (is (= {"proj" "1111111111111111111111111111111111111111"} (:heads out))))
    (testing "no readable head anywhere leaves :heads out"
      (is (not (contains? (pa/locatable-response a "proj" rows false (constantly nil))
                          :heads))))
    (testing "verbose answers carry neither"
      (is (= #{:results} (set (keys (pa/locatable-response a "proj" rows true heads))))))))
