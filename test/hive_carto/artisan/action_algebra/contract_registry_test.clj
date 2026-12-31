;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.contract-registry-test
  "The deregistration seam for an undone `:action/install-contract`.

   Pins that applying the inverse removes the contract from malli's LIVE
   registry as well as from the file, that a sibling subject installed
   separately in the same namespace survives it, that deregistering an
   unknown subject is a no-op, and that a rolled-back transaction restores
   the registry alongside the files."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.action-algebra.action :as action]
            [hive-carto.artisan.action-algebra.contract :as contract]
            [hive-carto.artisan.action-algebra.contract-registry :as creg]
            [hive-carto.artisan.action-algebra.core :as aa]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.candidate.observe :as observe]
            [hive-carto.carto-editing.behavior-iso :as biso]
            [hive-carto.carto-editing.patch-apply :as pa]
            [malli.core :as m]))

(def ^:private subject-ns 'hive-carto.contract-registry-e2e-subject)
(def ^:private tally-qn (str subject-ns "/tally"))
(def ^:private other-qn (str subject-ns "/other"))
(def ^:private fn-schema [:=> [:cat [:vector :int]] :int])

(def ^:private subject-source
  (str "(ns " subject-ns "\n  (:require [malli.core :as m]))\n\n"
       "(defn tally [xs] (reduce + 0 xs))\n\n"
       "(defn other [xs] (count xs))\n"))

(defn- temp-source
  "Write `content` into a fresh temp dir and return its path."
  [content]
  (let [dir  (str (java.nio.file.Files/createTempDirectory
                   "contract-registry" (make-array java.nio.file.attribute.FileAttribute 0)))
        file (str dir "/subject.clj")]
    (io/make-parents file)
    (spit file content)
    file))

(defn- install!
  "Plan and apply an install-contract for `qn` into `file`; return the plan."
  [file qn]
  (let [act (action/action :action/install-contract
                           {:qn qn
                            :schema fn-schema
                            :provenance (contract/inferred-runtime 9 "w-dereg")})
        ctx {:contract/target {:status :ready :file file :require nil}
             :file-of {qn file}}
        {:keys [ok]} (aa/plan act ctx)]
    (doall (map pa/execute-op! (patch/flatten-patch (:patch ok))))
    ok))

(defn- forget-all! []
  (creg/deregister! tally-qn)
  (creg/deregister! other-qn))

(deftest deregistering-an-unknown-subject-is-a-no-op
  (testing "an absent subject, an unqualified name and nil are false, never a throw"
    (is (false? (creg/deregister! "no.such.ns/nowhere")))
    (is (false? (creg/deregister! "bare-name")))
    (is (false? (creg/deregister! nil))))
  (testing "the registry is left exactly as it was"
    (let [before (m/function-schemas)]
      (creg/deregister! "no.such.ns/nowhere")
      (is (= before (m/function-schemas))))))

(deftest forget-is-total-over-the-registry
  (testing "an absent subject returns the registry identically"
    (let [reg {:clj {'a {'b 1}}}]
      (is (identical? reg (creg/forget reg :clj 'a 'z)))
      (is (identical? reg (creg/forget reg :clj 'zz 'b)))
      (is (identical? reg (creg/forget reg :cljs 'a 'b)))))
  (testing "a sibling entry survives, and an emptied namespace is dropped"
    (is (= {:clj {'a {'c 2}}} (creg/forget {:clj {'a {'b 1 'c 2}}} :clj 'a 'b)))
    (is (= {:clj {}} (creg/forget {:clj {'a {'b 1}}} :clj 'a 'b)))))

(deftest an-undone-install-leaves-the-live-registry-consistent
  (let [file (temp-source subject-source)]
    (try
      (forget-all!)
      (let [tally-plan (install! file tally-qn)]
        (install! file other-qn)
        (load-file file)

        (testing "precondition: both contracts are live and samplable"
          (is (creg/registered? tally-qn))
          (is (creg/registered? other-qn))
          (is (some? (get-in (m/function-schemas) [subject-ns 'tally])))
          (is (= 3 (count (get (observe/malli-samples [tally-qn] 3) tally-qn)))))

        (doall (map pa/execute-op! (patch/flatten-patch (:inverse tally-plan))))

        (testing "the undone subject is gone from the file AND from the registry"
          (is (not (re-find #"=> tally" (slurp file))))
          (is (nil? (get-in (m/function-schemas) [subject-ns 'tally])))
          (is (not (creg/registered? tally-qn)))
          (is (empty? (observe/malli-samples [tally-qn] 3))
              "the oracle abstains again on the subject whose source is gone"))

        (testing "the sibling in the same namespace, installed separately, survives"
          (is (re-find #"=> other" (slurp file)))
          (is (some? (get-in (m/function-schemas) [subject-ns 'other])))
          (is (creg/registered? other-qn))
          (is (= 3 (count (get (observe/malli-samples [other-qn] 3) other-qn))))))
      (finally
        (forget-all!)))))

(deftest a-normal-schema-aware-delete-clears-only-its-subject
  (let [file (temp-source subject-source)]
    (try
      (forget-all!)
      (install! file tally-qn)
      (install! file other-qn)
      (load-file file)
      (let [op  (patch/carto-patch :patch/delete-form
                                   {:qn tally-qn
                                    :file file
                                    :with-schemas? true})
            res (pa/execute-op! op)
            src (slurp file)]
        (is (:ok res) (pr-str res))
        (is (true? (get-in res [:ok :deregistered?])))
        (testing "the normal delete removes subject, satellite and live entry"
          (is (not (re-find #"defn tally" src)))
          (is (not (re-find #"=> tally" src)))
          (is (not (creg/registered? tally-qn)))
          (is (empty? (observe/malli-samples [tally-qn] 3))))
        (testing "an unrelated sibling schema survives in source and image"
          (is (re-find #"defn other" src))
          (is (re-find #"=> other" src))
          (is (creg/registered? other-qn))
          (is (= 3 (count (get (observe/malli-samples [other-qn] 3) other-qn))))))
      (finally
        (forget-all!)))))

(deftest restoring-the-var-image-removes-preview-only-contracts
  (let [file (temp-source subject-source)]
    (try
      (forget-all!)
      (install! file other-qn)
      (load-file file)
      (let [restored-source (slurp file)]
        ;; Simulate the materialized preview: tally gains a contract and the
        ;; additive live registry sees it. Then put baseline bytes back.
        (install! file tally-qn)
        (load-file file)
        (is (creg/registered? tally-qn))
        (is (creg/registered? other-qn))
        (spit file restored-source)

        (let [reloaded? (with-redefs
                          [biso/reload-changed-namespaces!
                           (fn [files]
                             (doseq [path files] (load-file path))
                             true)]
                          (observe/restore-var-image! [file] [tally-qn]))]
          (is (true? reloaded?))
          (testing "preview-only subject is absent after restored source reload"
            (is (not (re-find #"=> tally" (slurp file))))
            (is (not (creg/registered? tally-qn)))
            (is (empty? (observe/malli-samples [tally-qn] 3))))
          (testing "untouched sibling remains registered and samplable"
            (is (re-find #"=> other" (slurp file)))
            (is (creg/registered? other-qn))
            (is (= 3 (count (get (observe/malli-samples [other-qn] 3) other-qn)))))))
      (finally
        (forget-all!)))))

(deftest a-failed-normal-delete-restores-the-registry-with-the-file
  (let [file (temp-source subject-source)]
    (try
      (forget-all!)
      (install! file tally-qn)
      (install! file other-qn)
      (load-file file)
      (let [doomed (patch/concat-patch
                    (patch/carto-patch :patch/delete-form
                                       {:qn tally-qn
                                        :file file
                                        :with-schemas? true})
                    (patch/carto-patch :patch/delete-form
                                       {:qn "no.such.ns/nothing"
                                        :file "/nonexistent/none.clj"}))
            res (pa/apply-patch! doomed {})]
        (is (= :rollback (:error res)) (pr-str res))
        (is (re-find #"defn tally" (slurp file)))
        (is (re-find #"=> tally" (slurp file)))
        (is (creg/registered? tally-qn))
        (is (creg/registered? other-qn)))
      (finally
        (forget-all!)))))

(deftest the-inverse-reports-what-it-deregistered
  (let [file (temp-source subject-source)]
    (try
      (forget-all!)
      (let [plan (install! file tally-qn)
            _    (load-file file)
            ops  (patch/flatten-patch (:inverse plan))
            res  (doall (map pa/execute-op! ops))]
        (is (true? (some (comp :deregistered? :ok) res))
            "the applied inverse reports the live entry it removed")
        (is (not (creg/registered? tally-qn)))
        (testing "applying the same inverse again is idempotent"
          (let [again (doall (map pa/execute-op! ops))]
            (is (every? (comp not :deregistered? :ok) again))
            (is (not (creg/registered? tally-qn))))))
      (finally
        (forget-all!)))))

(deftest a-rolled-back-transaction-restores-the-registry-with-the-file
  (let [file (temp-source subject-source)]
    (try
      (forget-all!)
      (let [plan   (install! file tally-qn)
            _      (load-file file)
            doomed (patch/concat-patch
                    (:inverse plan)
                    (patch/carto-patch :patch/delete-form
                                       {:qn "no.such.ns/nothing"
                                        :file "/nonexistent/none.clj"}))
            res    (pa/apply-patch! doomed {})]
        (is (= :rollback (:error res)) (pr-str res))
        (testing "the rollback put the satellite back, so the registry holds it too"
          (is (re-find #"=> tally" (slurp file)))
          (is (some? (get-in (m/function-schemas) [subject-ns 'tally])))
          (is (creg/registered? tally-qn))
          (is (= 3 (count (get (observe/malli-samples [tally-qn] 3) tally-qn)))
              "the oracle does not abstain on a contract the rollback restored")))
      (finally
        (forget-all!)))))
