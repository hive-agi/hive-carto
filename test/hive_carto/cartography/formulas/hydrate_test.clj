;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.hydrate-test
  "The source-facts hydration port.

   Only `case-ladder` carries the target's :source/:args; every other detector
   emits coordinates. That — not the smell vocabulary — is what keeps ~20
   detectors out of the rewrite-shaped formulas. `hydrate` closes it with an
   injected fetcher, so the rule-chain stays pure.

   Contracts pinned here:
   - hydration is ADDITIVE ONLY: detector-supplied keys always win
   - no fetcher / no :qn / already-hydrated -> identity
   - a fetcher that returns junk or THROWS is absorbed, never propagated
   - a coordinate-only smell + a fetcher binds all the way through the
     rule-chain to plan inputs it could not reach before"
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.formulas.all]
            [hive-carto.cartography.formulas.binds :as binds]
            [hive-carto.cartography.formulas.hydrate :as hydrate]
            [hive-carto.cartography.formulas.rules :as rules]))

;; =============================================================================
;; Fixtures — the injected collaborator
;; =============================================================================

(def ladder-source
  (str "(defn handle-event\n"
       "  [event]\n"
       "  (case (:event/kind event)\n"
       "    :created {:ok true}\n"
       "    :deleted {:ok true}))"))

(def ^:private fetched
  {:file   "src/acme/events/legacy.clj"
   :source ladder-source
   :args   '[event]})

(defn- stub-fetcher
  "Answers for one qn only — a fetcher must not invent facts for a qn it does
   not know."
  [qn]
  (fn [asked] (when (= qn asked) fetched)))

(def ^:private coordinate-only-smell
  "What every detector except case-ladder actually emits."
  {:kind         :case-ladder
   :qn           "acme.events.legacy/handle-event"
   :file         "src/acme/events/legacy.clj"
   :line         1
   :dispatch-key :event/kind
   :subject      'event
   :variant-keys [:created :deleted]
   :branch-count 2})

(use-fixtures :each
  (fn [t] (try (t) (finally (hydrate/unregister-fetcher!)))))

;; =============================================================================
;; h1 — identity cases
;; =============================================================================

(deftest identity-without-a-fetcher
  (is (= coordinate-only-smell (hydrate/hydrate coordinate-only-smell nil)))
  (testing "and the registered port defaults to absent"
    (hydrate/unregister-fetcher!)
    (is (nil? (hydrate/fetcher)))
    (is (= coordinate-only-smell (hydrate/hydrate coordinate-only-smell)))))

(deftest identity-when-already-hydrated
  (let [full (merge coordinate-only-smell fetched)
        boom (fn [_] (throw (ex-info "fetcher must not be called" {})))]
    (is (hydrate/hydrated? full))
    (is (= full (hydrate/hydrate full boom)))))

(deftest identity-without-a-qn
  (let [smell (dissoc coordinate-only-smell :qn)]
    (is (= smell (hydrate/hydrate smell (constantly fetched))))))

;; =============================================================================
;; h2 — the fill, and what it refuses to overwrite
;; =============================================================================

(deftest missing-keys-are-filled
  (let [out (hydrate/hydrate coordinate-only-smell
                             (stub-fetcher "acme.events.legacy/handle-event"))]
    (is (= ladder-source (:source out)))
    (is (= '[event] (:args out)))
    (testing "everything the detector already said survives"
      (is (= (select-keys coordinate-only-smell [:kind :qn :dispatch-key
                                                 :variant-keys :branch-count])
             (select-keys out [:kind :qn :dispatch-key
                               :variant-keys :branch-count]))))))

(deftest the-detector-always-wins
  (testing ":file came from the detector — a fetcher may not move it"
    (let [out (hydrate/hydrate coordinate-only-smell
                               (constantly (assoc fetched :file "WRONG.clj")))]
      (is (= "src/acme/events/legacy.clj" (:file out))))))

(deftest a-fetcher-that-misses-changes-nothing
  (is (= coordinate-only-smell
         (hydrate/hydrate coordinate-only-smell (stub-fetcher "some.other/qn")))))

(deftest junk-and-throwing-fetchers-are-absorbed
  (doseq [[label f] [["nil"     (constantly nil)]
                     ["a string" (constantly "not a map")]
                     ["throws"  (fn [_] (throw (ex-info "boom" {})))]]]
    (is (= coordinate-only-smell (hydrate/hydrate coordinate-only-smell f))
        label)))

;; =============================================================================
;; h3 — the end-to-end claim
;; =============================================================================

(deftest a-coordinate-only-smell-cannot-bind-but-a-hydrated-one-can
  (testing "before: the bind-fn has no source to cut facts from"
    (let [sel (rules/select coordinate-only-smell)]
      (is (= :needs-review (:status sel)))
      (is (= :formula/insufficient-smell (:reason sel)))))

  (testing "after: the same row, hydrated, reaches auto-select with real facts"
    (hydrate/register-fetcher!
     (stub-fetcher "acme.events.legacy/handle-event"))
    (let [sel (rules/select (hydrate/hydrate coordinate-only-smell))]
      (is (= :auto-select (:status sel)))
      (is (= :multi-dispatch (:formula sel)))
      (is (= :brownfield (:mode sel)))
      (is (= ladder-source
             (get-in sel [:facts :forms "acme.events.legacy/handle-event" :source]))))))

(deftest binds-refusal-is-what-hydration-removes
  (testing "the refusal hydration answers is the bind-fn's, not the chain's"
    (is (r/err? (binds/ladder->bindings coordinate-only-smell)))
    (is (r/ok? (binds/ladder->bindings (merge coordinate-only-smell fetched))))))

(deftest related-qns-fan-out-to-a-second-form
  (let [f (fn [qn] (case qn
                     "a/callee" {:source "(defn- callee [x] (inc x))"
                                 :args '[x] :file "src/a.clj"}
                     "a/caller" {:source "(defn caller [y] (callee y))"
                                 :args '[y] :file "src/a.clj"}
                     nil))
        base {:kind :inline-cand :qn "a/callee" :file "src/a.clj"
              :related-qns ["a/caller"]}
        out  (hydrate/hydrate base f)]
    (testing "the smell's OWN facts land at the top level, as before"
      (is (= "(defn- callee [x] (inc x))" (:source out)))
      (is (= '[x] (:args out))))
    (testing "each related qn's facts land under :related, keyed by qn"
      (is (= {:file "src/a.clj" :source "(defn caller [y] (callee y))" :args '[y]}
             (get-in out [:related "a/caller"]))))
    (testing "a smell owing a related source is not yet hydrated"
      (is (not (hydrate/hydrated? base)))
      (is (hydrate/hydrated? out)))
    (testing "hydration is idempotent"
      (is (= out (hydrate/hydrate out f))))))

(deftest a-related-qn-the-fetcher-misses-leaves-the-smell-alone
  (let [f    (fn [_] nil)
        base {:qn "a/callee" :source "(defn- callee [x] x)" :args '[x]
              :related-qns ["a/gone"]}]
    (is (= base (hydrate/hydrate base f)))
    (is (not (hydrate/related-hydrated? base))))
  (testing "and a smell declaring none is vacuously related-hydrated"
    (is (hydrate/related-hydrated? {:qn "a/x"}))))
