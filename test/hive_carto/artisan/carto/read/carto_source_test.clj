;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.carto-source-test
  "The index snippet is not source.

   `carto-definition`'s :content is compressed on the semantic-qn path: a body
   spanning more than one line is replaced by an elision marker. Every test
   here pins one half of the consequence — that parsing such a snippet yields
   silence rather than an error, and that `carto-source` does not.

   Nothing here touches the :carto slot: `carto-source` given an explicit
   :file goes straight to disk, so these run on a cold JVM with no store."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.read.definition :as defin]
            [hive-carto.cartography.detectors.case-ladder :as ladder]
            [hive-carto.cartography.structural-search :as ss]))

(def ladder-source
  "A four-branch keyword `case` ladder — multi-line, as every real one is."
  (str "(ns fixture.routing)\n"
       "\n"
       "(defn route\n"
       "  [order]\n"
       "  (case (:order/kind order)\n"
       "    :digital  :fulfil/download\n"
       "    :physical :fulfil/ship\n"
       "    :service  :fulfil/schedule\n"
       "    :gift     :fulfil/wrap))\n"))

(def elided-rendering
  "What the index hands back for `route`: the signature line, then the marker.
   Constructed by hand so the test states the shape it is defending against
   rather than depending on the compressor."
  (str "(defn route\n"
       "    " defin/elision-marker "\n"))

(defn- temp-file
  "Write `content` to a throwaway .clj file and return its absolute path."
  [content]
  (let [f (java.io.File/createTempFile "carto-source-test" ".clj")]
    (.deleteOnExit f)
    (spit f content)
    (.getAbsolutePath f)))

;; =============================================================================
;; The marker is recognisable
;; =============================================================================

(deftest body-elided?-identifies-a-snippet
  (testing "a snippet carrying the marker is reported elided"
    (is (true? (defin/body-elided? elided-rendering))))
  (testing "verbatim source is not"
    (is (false? (defin/body-elided? ladder-source))))
  (testing "nil and non-strings are not elided rather than an error"
    (is (false? (defin/body-elided? nil)))
    (is (false? (defin/body-elided? 42)))))

;; =============================================================================
;; carto-source returns the body; the snippet does not
;; =============================================================================

(deftest carto-source-reads-verbatim-from-disk
  (let [path (temp-file ladder-source)
        src  (defin/carto-source {:qn "fixture.routing/route" :file path})]
    (testing "the whole form comes back, body included"
      (is (some? src))
      (is (str/includes? src "case"))
      (is (str/includes? src ":fulfil/wrap")))
    (testing "and it is not an elided snippet"
      (is (false? (defin/body-elided? src))))))

(deftest carto-source-is-nil-not-a-throw-when-the-form-is-absent
  (let [path (temp-file ladder-source)]
    (is (nil? (defin/carto-source {:qn "fixture.routing/nope" :file path})))))

;; =============================================================================
;; The regression this defends: an elided snippet defeats the detector SILENTLY
;; =============================================================================

(deftest parse-ladder-needs-verbatim-source
  (testing "verbatim source yields the full smell"
    (let [ladder (ladder/parse-ladder ladder-source)]
      (is (some? ladder))
      (is (= :order/kind (:dispatch-key ladder)))
      (is (= [:digital :physical :service :gift] (:variant-keys ladder)))
      (is (= 4 (:branch-count ladder)))))
  (testing "the elided rendering yields nil — no case is visible, so the
            detector reports nothing and a caller reads that as a clean scope.
            This is why case-ladder returned zero on every scope for months."
    (is (nil? (ladder/parse-ladder elided-rendering)))))

;; =============================================================================
;; The library rule that keeps the mistake from coming back
;; =============================================================================

(def ^:private elided-read-patterns
  ['(-> (cq/carto-definition ?opts) ?&mid :content)
   '(some-> (rescue ?fallback (cq/carto-definition ?opts)) ?&mid :content)])

(defn- rule-hits
  [source]
  (let [path (temp-file source)]
    (count (mapcat #(ss/search-file {:file path :pattern %}) elided-read-patterns))))

(deftest elided-content-read-rule-catches-the-old-shapes
  (testing "the threaded read that made case-ladder dead"
    (is (= 1 (rule-hits (str "(ns o1)\n"
                             "(defn- definition-content [qn scope]\n"
                             "  (rescue nil\n"
                             "    (-> (cq/carto-definition {:qn qn :scope scope}) first :content)))\n")))))
  (testing "the some-> variant schema-drift used"
    (is (= 1 (rule-hits (str "(ns o2)\n"
                             "(defn f [q s]\n"
                             "  (when-let [content (some-> (rescue nil (cq/carto-definition {:qn q :scope s}))\n"
                             "                             first :content)]\n"
                             "    (parse content)))\n")))))
  (testing "the corrected shape is silent — a rule that fires on the fix is noise"
    (is (zero? (rule-hits (str "(ns n1)\n"
                               "(defn- definition-content [qn scope]\n"
                               "  (rescue nil\n"
                               "    (cq/carto-source {:qn qn :scope scope})))\n"))))))
