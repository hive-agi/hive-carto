;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.production-test
  "Cold proof for the concrete lifecycle adapters.

   Nothing here injects a double for the subsystem under test: the ladder is the
   registered verifier ladder, the source observation is a real git repository
   built in a temp dir, and the Action Algebra head is a real Datahike store.
   The one stage that cannot be proven inside this library is the Carto index
   write, which goes through a host-supplied hive-contracts provider; the test
   asserts that its absence is REFUSED rather than papered over."
  (:require [clojure.java.shell :as shell]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.artisan.action-algebra.log :as alog]
            [hive-carto.artisan.action-algebra.store :as store]
            [hive-carto.candidate.fixtures :as fixtures]
            [hive-carto.candidate.production :as prod]
            [hive-carto.cartography.verify.rungs :as rungs]
            [hive-contracts.candidate.lifecycle :as cl]
            [hive-contracts.candidate.world :as world]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.slots :as slots]))

(use-fixtures :each
  (fn [t]
    (store/reset-for-test!)
    (store/set-db-path!
     (store/make-mem-config (str (java.util.UUID/randomUUID))))
    (store/ensure-conn!)
    (try (t) (finally (store/reset-for-test!)))))

(defn- tmp-dir []
  (let [d (str (System/getProperty "java.io.tmpdir")
               "/prod-adapter-" (java.util.UUID/randomUUID))]
    (.mkdirs (java.io.File. d))
    d))

(defn- git-repo!
  "A real single-commit git repository. Returns its directory."
  [dir]
  (spit (str dir "/probe.clj") "(ns probe)\n\n(defn g [] 1)\n")
  (doseq [args [["git" "init" "-q"]
                ["git" "config" "user.email" "t@t.local"]
                ["git" "config" "user.name" "t"]
                ["git" "add" "."]
                ["git" "commit" "-q" "-m" "probe"]]]
    (apply shell/sh (concat args [:dir dir])))
  dir)

(defn- head! []
  (store/append-commit!
   (alog/make-commit {:id "prod-head" :parent-id nil
                      :timestamp #inst "2026-07-26"}))
  (store/set-head! "prod-head"))

;;; ---------------------------------------------------------------------------
;;; The real ladder drives the rung projection
;;; ---------------------------------------------------------------------------

(deftest ladder-projection-is-honest-about-what-ran
  (testing "a real run-ladder report projects to rungs where only a discharged
            rung reads as verified and every other rung carries a reason"
    (let [report (rungs/run-ladder
                  {:paths ["src/hive_carto/candidate/seal.clj"]})
          rungs* (prod/ladder->rungs report)]
      (is (seq rungs*) "the registered ladder produced rungs")
      (is (every? #(m/validate cl/VerificationRung %) (vals rungs*))
          "every projected rung conforms to the port schema")
      (doseq [[k rung] rungs*]
        (if (= :verified (:rung/status rung))
          (is (nil? (:rung/reason rung))
              (str k " discharged, so it carries no reason"))
          (is (some? (:rung/reason rung))
              (str k " did not discharge, so it must say why"))))
      (is (every? #(re-matches #"[0-9a-f]{64}" (:rung/evidence-hash %))
                  (vals rungs*))
          "each rung binds its verdict to a hash of the producing report"))))

(deftest skipped-ladder-never-reads-as-verified
  (testing "abstention is not verification: an all-skip projection yields an
            unknown transition, matching the ladder's own honest-clean rule"
    (is (= :unknown
           (prod/rungs->transition
            {:malli {:rung/status :abstain :rung/reason :rung/not-run}
             :typed {:rung/status :abstain :rung/reason :rung/not-run}})))
    (is (= :refuted
           (prod/rungs->transition
            {:structural {:rung/status :verified}
             :malli {:rung/status :refuted :rung/reason :rung/failed}}))
        "one refutation outranks any number of passes")))

(deftest assurance-dimensions-stay-independent
  (testing "only transition is evidenced by the ladder and only path by the
            witness; goal and optimality remain unknown"
    (let [a (prod/assurance-for {:structural {:rung/status :verified}} :verified)]
      (is (= :verified (:transition a)))
      (is (= :verified (:path a)))
      (is (= :unknown (:goal a)))
      (is (= :unknown (:optimality a))
          "a heuristic search is neither bounded nor global")
      (is (m/validate world/Assurance a)))
    (testing "a refuted transition cannot leave the path looking verified"
      (let [a (prod/assurance-for
               {:structural {:rung/status :refuted :rung/reason :rung/failed}}
               :verified)]
        (is (= :refuted (:transition a)))
        (is (= :unknown (:path a)))))))

;;; ---------------------------------------------------------------------------
;;; The verifier adapter binds real evidence to the exact world
;;; ---------------------------------------------------------------------------

(deftest verifier-binds-real-ladder-evidence-to-the-candidate-world
  (let [world-ref (fixtures/sealed-world "a")
        verifier  (prod/->LadderVerifier "hive-carto"
                                        ["src/hive_carto/candidate/seal.clj"])
        res (cl/verify-candidate!
             verifier
             {:candidate/world world-ref
              :candidate/path-hash (apply str (repeat 64 "b"))
              :candidate/path {:path/status :verified}})]
    (is (r/ok? res))
    (let [v (:ok res)]
      (is (m/validate cl/VerificationEvidence v)
          "the adapter's output conforms to the port contract")
      (is (= (:world/hash world-ref) (:verification/world-hash v))
          "evidence is bound to the exact candidate world")
      (is (= (apply str (repeat 64 "b")) (:verification/path-hash v))
          "and to the exact path")
      (is (seq (:verification/rungs v)) "real rungs, not an empty ladder")
      (is (contains? (:verification/assurance-evidence v) :transition)
          "the transition dimension carries its own evidence ref"))))

(deftest verifier-is-deterministic-for-one-observation
  (testing "the same target verified twice yields the same rung verdicts —
            the property a sealed world's evidence depends on"
    (let [world-ref (fixtures/sealed-world "a")
          verifier  (prod/->LadderVerifier "hive-carto"
                                          ["src/hive_carto/candidate/seal.clj"])
          ctx {:candidate/world world-ref
               :candidate/path-hash (apply str (repeat 64 "b"))
               :candidate/path {:path/status :verified}}
          one (cl/verify-candidate! verifier ctx)
          two (cl/verify-candidate! verifier ctx)]
      (is (= (into {} (map (fn [[k v]] [k (:rung/status v)]))
                   (:verification/rungs (:ok one)))
             (into {} (map (fn [[k v]] [k (:rung/status v)]))
                   (:verification/rungs (:ok two))))))))

;;; ---------------------------------------------------------------------------
;;; The reprojector observes real state and refuses what it cannot observe
;;; ---------------------------------------------------------------------------

(deftest source-observation-reads-a-real-repository
  (let [dir (git-repo! (tmp-dir))
        obs (prod/observe-source dir)]
    (is (some? obs) "a real repository is observable")
    (is (re-matches #"[0-9a-f]{40}" (:rev obs)) "exact commit")
    (is (re-matches #"[0-9a-f]{40}" (:tree obs))
        "tree hash, so uncommitted work cannot pass as the commit")
    (is (false? (:dirty? obs)) "a fresh commit is clean")
    (testing "an uncommitted edit is observed as dirty"
      (spit (str dir "/probe.clj") "(ns probe)\n\n(defn g [] 2)\n")
      (is (true? (:dirty? (prod/observe-source dir)))))))

(deftest source-observation-absent-outside-a-repository
  (is (nil? (prod/observe-source (tmp-dir)))
      "a non-repository is an explicit absence, never a fabricated ref"))

(deftest action-algebra-head-observation-reads-the-real-store
  (is (nil? (prod/observe-aa-head)) "an unborn log observes as nil")
  (head!)
  (let [obs (prod/observe-aa-head)]
    (is (= "prod-head" (:id obs)) "the real HEAD commit id is observed")))

(deftest reprojector-refuses-an-unobservable-source
  (let [res (cl/reproject-world!
             (prod/->CartoReprojector "hive-carto" (tmp-dir))
             {:candidate/base-world (fixtures/sealed-world "a")
              :candidate/path-hash (apply str (repeat 64 "b"))
              :candidate/overlay-receipt {:receipt/files ["probe.clj"]}})]
    (is (r/err? res))
    (is (= :reproject/source-unobservable (:error res)))))

(deftest reprojector-refuses-an-empty-changeset
  (let [dir (git-repo! (tmp-dir))
        res (cl/reproject-world!
             (prod/->CartoReprojector "hive-carto" dir)
             {:candidate/base-world (fixtures/sealed-world "a")
              :candidate/path-hash (apply str (repeat 64 "b"))
              :candidate/overlay-receipt {:receipt/files []}})]
    (is (r/err? res))
    (is (= :reproject/no-touched-files (:error res))
        "nothing to reproject is refused, not sealed as a no-op success")))

(deftest reprojector-refuses-when-the-carto-provider-is-absent
  (testing "the Carto index write goes through a host-supplied provider. With
            no host, the stage REFUSES and names the provider failure instead of
            emitting a ref for a projection that was never rebuilt."
    (let [dir (git-repo! (tmp-dir))
          _   (head!)
          res (cl/reproject-world!
               (prod/->CartoReprojector
                (str "prod-adapter-" (java.util.UUID/randomUUID)) dir)
               {:candidate/base-world (fixtures/sealed-world "a")
                :candidate/path-hash (apply str (repeat 64 "b"))
                :candidate/overlay-receipt
                {:receipt/files [(str dir "/probe.clj")]}})]
      (is (r/err? res) "no provider means no reprojection")
      (is (= :reproject/carto-failed (:error res)))
      (is (some? (:errors res)) "the underlying scan failure is named"))))

(deftest observe-carto-carries-and-hashes-scan-warnings
  (testing "a degraded scan's :warnings are carried (not dropped) AND folded
            into the digest, so a degraded projection cannot share a hash with
            an otherwise-identical healthy one"
    (with-redefs [slots/missing (fn [_] [])]
      (let [clean {:snippets 3 :edges 5 :updated-files 1 :warnings [] :errors []}
            degr  {:snippets 3 :edges 5 :updated-files 1 :errors []
                   :warnings ["Silent rescan edge gap: 3 forms indexed but 0 edges."]}
            oc-clean (with-redefs [scan/scan-files! (fn [_] clean)]
                       (prod/observe-carto "hive-carto" ["a.clj"]))
            oc-degr  (with-redefs [scan/scan-files! (fn [_] degr)]
                       (prod/observe-carto "hive-carto" ["a.clj"]))]
        (is (= [] (:warnings oc-clean)) "a clean scan carries no warnings")
        (is (= (:warnings degr) (:warnings oc-degr))
            "the degradation is carried through, not silently dropped")
        (is (not= (:digest oc-clean) (:digest oc-degr))
            "same snippets/edges but a warning must change the digest")))))

(deftest reprojector-refuses-a-degraded-scan
  (testing "a scan that indexed forms but reported a degradation (warnings) is
            NOT sealed as a healthy reprojection — it is refused, symmetric with
            the carto-failed and no-provider abstentions"
    (let [dir (git-repo! (tmp-dir))
          _   (head!)
          degraded {:outcome {} :digest (apply str (repeat 64 "a")) :errors []
                    :warnings ["Silent rescan edge gap: 3 forms indexed but 0 edges."]}
          res (with-redefs [prod/observe-carto (fn [_ _] degraded)]
                (cl/reproject-world!
                 (prod/->CartoReprojector "hive-carto" dir)
                 {:candidate/base-world (fixtures/sealed-world "a")
                  :candidate/path-hash (apply str (repeat 64 "b"))
                  :candidate/overlay-receipt
                  {:receipt/files [(str dir "/probe.clj")]}}))]
      (is (r/err? res) "a degraded index is not a valid reproduction basis")
      (is (= :reproject/carto-degraded (:error res)))
      (is (= (:warnings degraded) (:warnings res))
          "the abstention names the degradation it refused on"))))

;;; ---------------------------------------------------------------------------
;;; Composition
;;; ---------------------------------------------------------------------------

(deftest production-ports-satisfy-every-lifecycle-port
  (let [ports (prod/production-ports
               {:scope "hive-carto"
                :dir "."
                :paths ["src/hive_carto/candidate/seal.clj"]
                :graph {} :assignment {} :config {} :evidence {}})]
    (is (satisfies? cl/IWorldReprojector (:reprojector ports)))
    (is (satisfies? cl/ICandidateVerifier (:verifier ports)))
    (is (satisfies? cl/IObjectiveEvaluator (:objective-evaluator ports)))
    (is (map? (:projection-builders ports))
        "an absent optional projection is an empty map, never a nil port")))
