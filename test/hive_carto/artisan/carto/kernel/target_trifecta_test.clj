;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.kernel.target-trifecta-test
  "Schema-derived facets for first-class edit targets, driven by the
   contracts registered in kernel.target."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-schemas.test :as hst]
            [hive-carto.artisan.carto.kernel.target :as target]
            [hive-carto.test-support.contract-io :as cio]))

(def ^:private Qn
  [:string {:gen/elements ["a.b/f" "a.b/f::k" "a.b/f::cmd/create" "x/y" "bare"]}])

;; THEOREM: dispatch is appended once, never to a qn that already carries
;; one, and a blank qn yields nil.
(hst/deftrifecta-from-schema dispatch-qn-appends-once
  target/dispatch-qn
  {:in  [:cat [:maybe [:or Qn [:= ""]]] [:maybe [:enum :k "v" 1]]]
   :out (cio/out #'target/dispatch-qn)
   :rel (fn [[qn d] out]
          (cond
            (str/blank? qn)          (nil? out)
            (nil? d)                 (= qn out)
            (str/includes? qn "::")  (= qn out)
            :else                    (= out (str qn "::" d))))
   :golden-path "test/golden/artisan/carto/kernel/dispatch-qn.edn"
   :num-tests 200})

;; THEOREM: the local name drops the namespace and keeps the dispatch,
;; even when the dispatch value itself contains a slash.
(hst/deftrifecta-from-schema qn->name-keeps-dispatch
  target/qn->name
  {:in  [:maybe Qn]
   :out (cio/out #'target/qn->name)
   :rel (fn [qn out]
          (case qn
            nil                 (nil? out)
            "a.b/f"             (= "f" out)
            "a.b/f::k"          (= "f::k" out)
            "a.b/f::cmd/create" (= "f::cmd/create" out)
            "x/y"               (= "y" out)
            "bare"              (= "bare" out)))
   :golden-path "test/golden/artisan/carto/kernel/qn-name.edn"
   :num-tests 100})

;; THEOREM: coerce picks the richest variant the spec supports, in the
;; documented priority order, and is idempotent on its own output.
(hst/deftrifecta-from-schema coerce-target-priority
  target/coerce-target
  {:in  [:or Qn
         [:map [:qn {:optional true} Qn]
          [:file {:optional true} [:enum "src/a.clj"]]
          [:line {:optional true} [:int {:min 1 :max 9}]]
          [:entry-id {:optional true} [:enum "e1"]]
          [:dispatch {:optional true} [:enum :k]]
          [:ns-form? {:optional true} :boolean]]]
   :out (cio/out #'target/coerce-target)
   :rel (fn [x out]
          (let [v (:adt/variant out)]
            (cond
              (string? x)                         (= [:target/qn x] [v (:qn out)])
              (:entry-id x)                       (= :target/form-id v)
              (and (:file x) (:line x))           (= :target/file-position v)
              (:dispatch x)                       (= :target/dispatch v)
              (:qn x)                             (= :target/qn v)
              (and (:file x) (:ns-form? x))       (= :target/ns-form v)
              :else                               (nil? out))))
   :idempotent? true
   :num-tests 300})

(deftest constructors-build-their-own-variant
  (is (= :target/qn (:adt/variant (target/qn-target "a/b"))))
  (is (= :target/file-position (:adt/variant (target/file-position-target {:file "f" :line 1 :col 2}))))
  (is (= :target/form-id (:adt/variant (target/form-id-target {:entry-id "e"}))))
  (is (= :target/dispatch (:adt/variant (target/dispatch-target {:qn "a/b" :dispatch :k}))))
  (is (= :target/ns-form (:adt/variant (target/ns-form-target {:file "f"}))))
  (testing "attach keeps legacy fields and adds :target only when coercible"
    (is (= {:qn "a/b" :target (target/qn-target "a/b")} (target/attach-target {:qn "a/b"})))
    (is (= {:x 1} (target/attach-target {:x 1})))
    (is (true? (target/code-target? (target/qn-target "a/b"))))
    (is (false? (target/code-target? {:qn "a/b"})))))
