;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.rewrite-contract-facets-test
  "Contract-driven facets for the edit-script engine `carto-editing.rewrite`,
   read back from its own `m/=>` contracts through `contract-io`.

   `Source`, `Template` and `GenSpec` pool sources that match, miss and fail
   to parse, and templates that capture, repeat, or carry no capture, so the
   pure rewrite core meets each branch. The existing rewrite-* tests keep the
   file-level plan / apply / skip-qns cases."
  (:require [clojure.test :refer [deftest is]]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :as hst]
            [hive-carto.carto-editing.rewrite :as rw]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: rewrite-source never changes text it made no replacement in, and
;; a source with no ns still answers a result.
(hst/deftrifecta-from-schema rewrite-source-is-identity-without-replacements
  rw/rewrite-source
  {:in  (cio/in #'rw/rewrite-source)
   :out (cio/out #'rw/rewrite-source)
   :rel (fn [[source _spec] {:keys [replacements] :as out}]
          (or (pos? replacements) (= source (:source out))))
   :golden-path "test/golden/carto/rewrite-source.edn"
   :n-cases 8
   :num-tests 200})

;; THEOREM: collect-captures answers the distinct ?captures of a template.
(hst/deftrifecta-from-schema captures-are-the-distinct-capture-syms
  rw/collect-captures
  {:in  (cio/in #'rw/collect-captures)
   :out (cio/out #'rw/collect-captures)
   :rel (fn [[t] out]
          (and (= out (distinct out))
               (every? rw/capture-sym? out)
               (= (set out) (set (filter rw/capture-sym? (tree-seq coll? seq t))))))
   :golden-path "test/golden/carto/rewrite-collect-captures.edn"
   :n-cases 6
   :num-tests 200})

;; THEOREM: a file passes a guard iff its ns is in :ns-in (when given) and not
;; in :ns-not-in.
(hst/deftrifecta-from-schema guard-checks-ns-membership
  rw/file-passes-guard?
  {:in  (cio/in #'rw/file-passes-guard?)
   :out (cio/out #'rw/file-passes-guard?)
   :rel (fn [[source {:keys [ns-in ns-not-in]}] out]
          (let [n (rw/ns-of-source source)]
            (= out (and (or (empty? ns-in) (contains? ns-in n))
                        (or (empty? ns-not-in) (not (contains? ns-not-in n)))))))
   :num-tests 300})

;; THEOREM: the verdict is :skip for a skipped qn, :refuse/self-reference when
;; the template names the form itself, else :rewrite.
(hst/deftrifecta-from-schema guard-verdict-order
  rw/form-guard-verdict
  {:in  [:cat rw/GenSpec [:any {:gen/elements ["a.b/f" 'a.b/g "c/bar" "x/foo" nil]}]]
   :out (cio/out #'rw/form-guard-verdict)
   :rel (fn [[spec qn] out]
          (= out (cond (rw/skipped-qn? spec qn) :skip
                       (rw/self-referencing? qn (:to spec)) :refuse/self-reference
                       :else :rewrite)))
   :num-tests 300})

(deftest small-pure-pins
  (is (= "a.b" (rw/ns-of-source "(ns a.b) (f)")))
  (is (nil? (rw/ns-of-source "(f)")))
  (is (= #{"a/b" "c/d"} (rw/skip-set {:skip-qns ["a/b" 'c/d nil]})))
  (is (true? (rw/self-referencing? "my.ns/f" '(f ?x))))
  (is (false? (rw/self-referencing? "my.ns/f" '(g ?x))))
  (is (= {:forms-written 1 :forms-unchanged 1 :unchanged [{:qn "q" :file "f"}]}
         (rw/write-outcome {:results [{:qn "w"} [{:qn "q" :file "f" :unchanged? true}]]})))
  (is (= {:scope "s" :skip-verify? true} (rw/patch-apply-opts "s" {:skip-verify? true :other 1 :verify-load? nil})))
  (is (= [{:reason :r :file "f"}] (rw/refused-forms {:file-results [{:file "f" :refused [{:reason :r}]}]})))
  (is (nil? (rw/strategy-refusal (rw/->TemplateReplacement '(a) "(a)"))))
  (is (= "(bar 1)" (rw/substitute-template '(bar ?x) {:x "1"}))))

(deftest-contract-coverage every-rewrite-fn-is-contracted
  {:paths  ["src/hive_carto/carto_editing/rewrite.clj"]
   :exempt {}})
