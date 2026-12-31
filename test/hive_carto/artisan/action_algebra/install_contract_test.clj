;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.install-contract-test
  "`:action/install-contract` — the verb that widens what the algebra can prove.

   Covers the law gate, the pure lowering, the refusals, and the byte-exact
   inverse round trip against a real file on disk."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.action-algebra.action :as action]
            [hive-carto.artisan.action-algebra.contract :as contract]
            [hive-carto.artisan.action-algebra.core :as aa]
            [hive-carto.artisan.action-algebra.verify :as verify]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as pa]
            [hive-dsl.result :as r]
            [hive-carto.candidate.observe :as observe]
            [malli.core :as m]
            [hive-carto.artisan.action-algebra.contract-registry :as creg]))

(def qn "demo.contract/tally")
(def fn-schema [:=> [:cat [:vector :int]] :int])

(defn- install-action
  ([] (install-action (contract/inferred-runtime 12 "w-test")))
  ([provenance]
   (action/action :action/install-contract
                  {:qn qn :schema fn-schema :provenance provenance})))

(defn- ready-ctx [file]
  {:contract/target {:status :ready :file file :require {:ns "malli.core"}}
   :file-of {qn file}})

(defn- temp-source
  "Write `content` into a fresh temp dir and return its path."
  [content]
  (let [dir  (str (java.nio.file.Files/createTempDirectory
                   "install-contract" (make-array java.nio.file.attribute.FileAttribute 0)))
        file (str dir "/subject.clj")]
    (io/make-parents file)
    (spit file content)
    file))

(deftest the-verb-is-in-the-closed-algebra
  (testing "the ADT accepts it and the law table obligates behaviour preservation"
    (is (action/action? (install-action)))
    (is (= [:law/behavior-preserved]
           (action/laws-for (install-action))))
    (is (verify/requires-behavior-preserved? (install-action))
        "adding a contract beside an untouched subject must not change what it computes")))

(deftest lowering-emits-a-satellite-and-nothing-else
  (let [{:keys [ok]} (aa/plan (install-action) (ready-ctx "/tmp/x/subject.clj"))
        ops (patch/flatten-patch (:patch ok))
        by-variant (group-by :adt/variant ops)]
    (is (true? (get-in ok [:law :ok?])))
    (is (= :compiled (:patch-status ok)))
    (is (= 1 (count (:patch/insert-form by-variant))))
    (is (= 1 (count (:patch/add-require by-variant))))
    (is (empty? (:patch/replace-form by-variant))
        "the subject form is never rewritten")
    (is (empty? (:patch/delete-form by-variant)))))

(deftest the-inserted-op-anchors-the-subject
  (let [{:keys [ok]} (aa/plan (install-action) (ready-ctx "/tmp/x/subject.clj"))
        insert (first (filter #(= :patch/insert-form (:adt/variant %))
                              (patch/flatten-patch (:patch ok))))]
    (is (= qn (patch/op-qn insert))
        "without a qn anchor the behavioural oracle has nothing to sample")))

(deftest an-existing-require-is-not-added-twice
  (let [{:keys [ok]} (aa/plan (install-action)
                              {:contract/target {:status :ready
                                                 :file "/tmp/x/subject.clj"
                                                 :require nil}
                               :file-of {qn "/tmp/x/subject.clj"}})
        ops (patch/flatten-patch (:patch ok))]
    (is (empty? (filter #(= :patch/add-require (:adt/variant %)) ops)))))

(deftest provenance-rides-in-the-emitted-schema
  (let [{:keys [ok]} (aa/plan (install-action) (ready-ctx "/tmp/x/subject.clj"))
        body (:body (first (filter #(= :patch/insert-form (:adt/variant %))
                                   (patch/flatten-patch (:patch ok)))))
        [_ subject schema] (read-string body)]
    (is (= 'tally subject))
    (is (= {:provenance/kind :inferred-runtime
            :provenance/samples 12
            :provenance/world-hash "w-test"}
           (second schema))
        "the emitted text reads back as a schema whose properties are the provenance")
    (is (= [:=> {:provenance/kind :inferred-runtime
                 :provenance/samples 12
                 :provenance/world-hash "w-test"}
            [:cat [:vector :int]] :int]
           schema))))

(deftest a-declared-contract-emits-no-provenance-noise
  (let [{:keys [ok]} (aa/plan (install-action (contract/declared))
                              (ready-ctx "/tmp/x/subject.clj"))
        body (:body (first (filter #(= :patch/insert-form (:adt/variant %))
                                   (patch/flatten-patch (:patch ok)))))]
    (is (= "(malli.core/=> tally [:=> [:cat [:vector :int]] :int])" body))))

(deftest refusals-are-typed-and-loud
  (testing "an unresolved target is never guessed at"
    (let [{:keys [ok]} (aa/plan (install-action) {:file-of {qn "/tmp/x/s.clj"}})]
      (is (nil? (:patch ok)))
      (is (= :needs-target (:error (:patch-status ok))))
      (is (= :contract-target (:need (:patch-status ok))))))

  (testing "a subject that already declares a contract is REFUSED, not overwritten"
    (let [{:keys [ok]} (aa/plan (install-action)
                                {:contract/target {:status :already-declared
                                                   :file "/tmp/x/s.clj"
                                                   :existing [{:subject "tally"}]}})]
      (is (nil? (:patch ok)))
      (is (= :absent-contract (:need (:patch-status ok))))))

  (testing "a subject with no owning file cannot receive a satellite"
    (let [{:keys [ok]} (aa/plan (install-action)
                                {:contract/target {:status :missing-file}})]
      (is (nil? (:patch ok)))
      (is (= :existing-owning-file (:need (:patch-status ok))))))

  (testing "a non-function schema renders nothing rather than a fabricated contract"
    (let [act (action/action :action/install-contract
                             {:qn qn :schema [:map [:a :int]]
                              :provenance (contract/declared)})
          {:keys [ok]} (aa/plan act (ready-ctx "/tmp/x/s.clj"))]
      (is (nil? (:patch ok)))
      (is (= :function-schema (:need (:patch-status ok)))))))

(deftest install-round-trips-byte-identically
  (testing "add the contract, then undo it, and the file is unchanged"
    (doseq [[label orig required-libspec]
            [["file already requires malli.core"
              "(ns demo.contract\n  (:require [malli.core :as m]))\n\n(defn tally [xs] (reduce + 0 xs))\n"
              nil]
             ["file must gain the require"
              "(ns demo.contract)\n\n(defn tally [xs] (reduce + 0 xs))\n"
              {:ns "malli.core"}]]]
      (let [file (temp-source orig)
            ctx  {:contract/target {:status :ready :file file
                                    :require required-libspec}
                  :file-of {qn file}}
            {:keys [ok]} (aa/plan (install-action) ctx)
            fwd  (doall (map pa/execute-op! (patch/flatten-patch (:patch ok))))
            after (slurp file)
            inv  (doall (map pa/execute-op! (patch/flatten-patch (:inverse ok))))
            restored (slurp file)]
        (testing label
          (is (true? (:reversible? ok))
              "a contract install is trivially invertible — strip the satellite")
          (is (empty? (filter :error fwd)) (pr-str fwd))
          (is (re-find #"malli\.core/=> tally" after))
          (is (re-find #"\(defn tally \[xs\] \(reduce \+ 0 xs\)\)" after)
              "the subject survives untouched")
          (is (empty? (filter :error inv)) (pr-str inv))
          (is (= orig restored)
              "the inverse restores the file to the byte"))))))

(deftest the-inverse-strips-only-the-satellite
  (let [file (temp-source "(ns demo.contract\n  (:require [malli.core :as m]))\n\n(defn tally [xs] (reduce + 0 xs))\n\n(defn other [x] x)\n")
        ctx  {:contract/target {:status :ready :file file :require nil}
              :file-of {qn file}}
        {:keys [ok]} (aa/plan (install-action) ctx)]
    (doall (map pa/execute-op! (patch/flatten-patch (:patch ok))))
    (doall (map pa/execute-op! (patch/flatten-patch (:inverse ok))))
    (let [restored (slurp file)]
      (is (re-find #"\(defn tally" restored))
      (is (re-find #"\(defn other" restored))
      (is (not (re-find #"=>" restored))))))

(deftest planning-is-pure-and-total-over-a-literal-ctx
  (testing "no filesystem read is needed to plan"
    (let [res (aa/plan (install-action) (ready-ctx "/nonexistent/path.clj"))]
      (is (r/ok? res))
      (is (= :compiled (:patch-status (:ok res)))))))

(def ^:private e2e-ns 'hive-carto.install-contract-e2e-subject)

(defn- forget-e2e-contracts!
  "Drop `e2e-ns`'s subject from malli's live function-schema registry, so the
   test's precondition cannot be satisfied by a previous run's registration."
  []
  (creg/deregister! (str e2e-ns "/add-up")))

(deftest installing-a-contract-makes-a-previously-abstaining-qn-samplable
  (testing "end to end: the oracle can sample exactly what it could not before"
    (let [file    (temp-source (str "(ns " e2e-ns ")\n\n"
                                    "(defn add-up [xs] (reduce + 0 xs))\n"))
          subject (str e2e-ns "/add-up")
          act     (action/action :action/install-contract
                                 {:qn subject
                                  :schema [:=> [:cat [:vector :int]] :int]
                                  :provenance (contract/inferred-runtime 9 "w-e2e")})
          ctx     {:contract/target {:status :ready :file file
                                     :require {:ns "malli.core"}}
                   :file-of {subject file}}]
      (try
        (forget-e2e-contracts!)
        (load-file file)
        (is (empty? (observe/malli-samples [subject] 3))
            "precondition: with no contract the oracle has nothing to sample")

        (let [{:keys [ok]} (aa/plan act ctx)]
          (is (some? (:patch ok)) (pr-str (:patch-status ok)))
          (is (empty? (filter :error
                              (doall (map pa/execute-op!
                                          (patch/flatten-patch (:patch ok)))))))
          (load-file file)

          (let [samples (observe/malli-samples [subject] 3)]
            (is (= 3 (count (get samples subject)))
                "the transition that abstained a moment ago is now samplable")
            (is (every? vector? (get samples subject))
                "and the samples are argument vectors the oracle can invoke with"))

          (is (= :inferred-runtime
                 (:provenance/kind
                  (contract/provenance-of
                   (get-in (m/function-schemas) [e2e-ns 'add-up :schema]))))
              "the evidence kind survives into the live registry, so it can cap")

          (doall (map pa/execute-op! (patch/flatten-patch (:inverse ok))))
          (load-file file)
          (is (empty? (observe/malli-samples [subject] 3))
              "and undoing the install takes the capability away again"))
        (finally
          (forget-e2e-contracts!))))))
