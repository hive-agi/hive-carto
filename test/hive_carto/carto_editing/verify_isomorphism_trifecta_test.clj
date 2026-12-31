;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.verify-isomorphism-trifecta-test
  "Trifecta tests for `verify-isomorphism` (post-refactor call-graph integrity):

   - Unit:     deterministic mock KG — identity refactor (pre == post) is
               isomorphic; moved-without-update produces broken-edge fault;
               missing-require / orphaned-re-export / new-edge each
               surface their distinct fault variant; a branch-mode run whose
               pre-tx baseline is EMPTY reports :iso/pre-graph-unavailable
               rather than a clean compare.
   - Property: the identity refactor is ALWAYS isomorphic (pre == post
               graph => :ok, no faults) regardless of input edge topology.
   - Golden:   pinned fault shape for a `daemon_selection` split where
               the refactor moves three scoring helpers into a new ns
               without updating callers (the classic broken-refactor).

   All tests bypass the budget gate + rescan side-effect via `with-redefs`
   of `run-budgeted` and `skip-rescan?`, so reads stay synchronous and
   free of `hive-weave.gate` / `cartography.scan` interaction."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.artisan.carto.read.verify-iso :as verify-iso]
            [hive-carto.carto-editing.queries :as q]
            [clojure.string :as str]))

;; =============================================================================
;; Private symbol reach (clj-kondo-clean)
;; =============================================================================

(def ^:private verify-isomorphism q/verify-isomorphism)
(def ^:private iso-fault          q/iso-fault)

;; =============================================================================
;; Mock fixtures
;; =============================================================================

(defn- depends-on-edge
  [from-id to-id]
  {:kg-edge/from       from-id
   :kg-edge/to         to-id
   :kg-edge/relation   :depends-on
   :kg-edge/confidence 0.9})

;; Universe: three forms in shop.orders/{a,b,c}, three outsiders.
(def ^:private mock-qn->id
  {"shop.orders/a"          "id-a"
   "shop.orders/b"          "id-b"
   "shop.orders/c"          "id-c"
   "shop.api/post"          "id-api"
   "shop.checkout/finalize" "id-checkout"
   "shop.util/log"          "id-util"})

;; =============================================================================
;; Mock harness
;; =============================================================================

(defmacro ^:private with-verify-mocks
  "Bind verify-isomorphism's cold-query dependencies to deterministic fakes.

   `post-edges-sym` — seq of {:kg-edge/from :kg-edge/to :kg-edge/relation}
                      values representing the CURRENT (post-refactor) KG.
   `qn->id-sym`     — map qn -> entry-id for the post-refactor universe.
                      A qn missing from this map signals `resolve-qn-raw`
                      returning nil, which models a form dropped from the
                      KG (undefined var)."
  [qn->id-sym post-edges-sym requires-sym & body]
  `(let [qn->id#      ~qn->id-sym
         post-edges#  ~post-edges-sym
         requires#    ~requires-sym
         entries#     (into {} (map (fn [[qn# id#]]
                                      [id# {:id   id#
                                            :tags ["carto" (str "qn:" qn#)]}]))
                            qn->id#)
         out-by-id#   (group-by :kg-edge/from post-edges#)
         in-by-id#    (group-by :kg-edge/to   post-edges#)]
     (with-redefs
       [hive-carto.artisan.carto.read.resolve/run-budgeted
        (fn [_stage# thunk# _to#] (thunk#))

        hive-carto.artisan.carto.read.resolve/resolve-qn-raw
        (fn [qn# _proj#]
          (when-let [eid# (get qn->id# qn#)]
            {:qn qn# :entry-id eid#}))

        hive-carto.artisan.carto.read.edge-helpers/batch-get-edges-from
        (fn [ids# & _#]
          (let [s# (set ids#)]
            (into {} (filter (fn [[k# _v#]] (contains? s# k#))) out-by-id#)))

        hive-carto.artisan.carto.read.edge-helpers/batch-get-edges-to
        (fn [ids# & _#]
          (let [s# (set ids#)]
            (into {} (filter (fn [[k# _v#]] (contains? s# k#))) in-by-id#)))

        hive-carto.artisan.carto.read.resolve/get-entry
        (fn [id#] (get entries# id#))

        hive-carto.artisan.carto.read.cut-edges/entry-id->qn
        (fn [id#]
          (some (fn [[qn# eid#]] (when (= eid# id#) qn#)) qn->id#))

        hive-carto.artisan.carto.read.verify-iso/read-file-requires
        (fn [ns# _proj#] (get requires# ns#))]
       ~@body)))

;; =============================================================================
;; Unit tests
;; =============================================================================

(def ^:private identity-pre-graph
  [{:from "shop.orders/a" :to "shop.orders/b"}
   {:from "shop.orders/b" :to "shop.orders/c"}
   {:from "shop.orders/a" :to "shop.util/log"}
   {:from "shop.api/post" :to "shop.orders/a"}])

(def ^:private identity-post-edges
  [(depends-on-edge "id-a"   "id-b")
   (depends-on-edge "id-b"   "id-c")
   (depends-on-edge "id-a"   "id-util")
   (depends-on-edge "id-api" "id-a")])

;; Full require coverage — every caller-ns requires its callee-ns.
(def ^:private identity-requires
  {"shop.orders" #{"shop.util"}
   "shop.api"    #{"shop.orders"}
   "shop.util"   #{}
   "shop.checkout" #{}})

(deftest verify-isomorphism-identity
  (testing "identity refactor (pre == post, all requires in place) is isomorphic"
    (with-verify-mocks mock-qn->id identity-post-edges identity-requires
      (let [r (verify-isomorphism
               {:pre-graph     identity-pre-graph
                :changed-files []
                :scope         "test"
                :skip-rescan?  true})]
        (is (contains? r :ok) "identity refactor returns :ok")
        (is (true? (get-in r [:ok :isomorphic?])))
        (is (= 5 (get-in r [:ok :forms-verified]))
            "forms-verified counts every distinct qn in the pre-graph")
        (is (= 4 (get-in r [:ok :edges-checked]))
            "edges-checked counts unique pre-graph edges")
        (is (not (some? (:error r))) "no :err payload on success")))))

(deftest verify-isomorphism-broken-edge
  (testing "form moved without updating callers: broken-edge with :undefined-var"
    ;; post-refactor: shop.orders/c has been deleted from the KG
    ;; (moved out, callers not updated) — edge b->c becomes broken.
    (let [post-qn->id (dissoc mock-qn->id "shop.orders/c")
          ;; No edge from b->c anymore (c id missing), no edge checkout->c
          post-edges  [(depends-on-edge "id-a"   "id-b")
                       (depends-on-edge "id-a"   "id-util")
                       (depends-on-edge "id-api" "id-a")]]
      (with-verify-mocks post-qn->id post-edges identity-requires
        (let [r (verify-isomorphism
                 {:pre-graph     identity-pre-graph
                  :changed-files []
                  :scope         "test"
                  :skip-rescan?  true})]
          (is (some? (:error r)) "broken edge returns :err")
          (is (false? (:isomorphic? r)))
          (let [broken (:broken-edges r)]
            (is (pos? (count broken)) "at least one broken edge reported")
            (is (some #(and (= "shop.orders/c" (:callee %))
                            (= :undefined-var (:reason %)))
                      broken)
                "broken edge surfaces the undefined callee qn")))))))

(deftest verify-isomorphism-missing-require
  (testing "post-edge whose caller ns does NOT :require callee ns surfaces fault"
    (let [;; shop.orders ns loses its :require on shop.util
          broken-requires (assoc identity-requires "shop.orders" #{})]
      (with-verify-mocks mock-qn->id identity-post-edges broken-requires
        (let [r (verify-isomorphism
                 {:pre-graph     identity-pre-graph
                  :changed-files []
                  :scope         "test"
                  :skip-rescan?  true})]
          (is (some? (:error r)))
          (let [missing (:missing-requires r)]
            (is (some #(and (= "shop.orders" (:ns %))
                            (= "shop.util"   (:needs %)))
                      missing)
                "missing-require fault captured caller/callee ns pair")))))))

(deftest verify-isomorphism-missing-require-waiver
  (testing "declared {:ns :needs} waiver suppresses exactly that fault"
    (let [broken-requires (assoc identity-requires "shop.orders" #{})]
      (with-verify-mocks mock-qn->id identity-post-edges broken-requires
        (let [r (verify-isomorphism
                 {:pre-graph     identity-pre-graph
                  :changed-files []
                  :scope         "test"
                  :skip-rescan?  true
                  :allowed-missing-requires [{:ns "shop.orders"
                                              :needs "shop.util"}]})]
          (is (contains? r :ok) "waived fault -> isomorphic")
          (is (true? (get-in r [:ok :isomorphic?])))
          (is (= 1 (get-in r [:ok :allowed-missing-requires]))
              "waiver count surfaced in stats")))))
  (testing "a waiver for a DIFFERENT pair does not disarm the gate"
    (let [broken-requires (assoc identity-requires "shop.orders" #{})]
      (with-verify-mocks mock-qn->id identity-post-edges broken-requires
        (let [r (verify-isomorphism
                 {:pre-graph     identity-pre-graph
                  :changed-files []
                  :scope         "test"
                  :skip-rescan?  true
                  :allowed-missing-requires [{:ns "shop.orders"
                                              :needs "wrong.ns"}]})]
          (is (some? (:error r)) "unwaived pair still fails")
          (is (some #(and (= "shop.orders" (:ns %))
                          (= "shop.util"   (:needs %)))
                    (:missing-requires r))
              "the real fault is still reported"))))))

(deftest an-implicitly-referred-callee-is-never-a-missing-require
  (testing "clojure.core needs no libspec, so an edge to it can never fault —
            while a genuine cross-ns callee in the SAME run still does"
    (let [qn->id (assoc mock-qn->id "clojure.core/let" "id-core")
          ;; shop.orders/a gains a call to clojure.core/let and keeps its
          ;; existing call to shop.util/log.
          post   (conj identity-post-edges (depends-on-edge "id-a" "id-core"))
          ;; shop.orders declares NO requires at all: shop.util is genuinely
          ;; missing, clojure.core is not missing — it is implicit.
          reqs   (assoc identity-requires "shop.orders" #{})]
      (with-verify-mocks qn->id post reqs
        (let [r       (verify-isomorphism
                       {:pre-graph     identity-pre-graph
                        :changed-files []
                        :scope         "test"
                        :skip-rescan?  true})
              missing (:missing-requires r)]
          (is (not-any? #(= "clojure.core" (:needs %)) missing)
              "no ns form declares clojure.core, so the fault would be unclearable")
          (is (some #(and (= "shop.orders" (:ns %))
                          (= "shop.util"   (:needs %)))
                    missing)
              "a real missing require in the same run is still reported"))))))

;; =============================================================================
;; Stale stored evidence — the call comes from the index, the require from disk
;; =============================================================================

(defmacro ^:private with-live-source
  "Bind the live re-derivation seam. `pairs` is what clj-kondo would report for
   the caller files right now — nil models an unavailable analysis."
  [pairs & body]
  `(with-redefs [hive-carto.artisan.carto.read.verify-iso/file-of-ns
                 (fn [ns-name# _proj#] (str "/nonexistent/" ns-name# ".clj"))
                 hive-carto.artisan.carto.read.verify-iso/live-call-pairs
                 (fn [_files#] ~pairs)]
     ~@body))

(defn- verify-with-broken-require
  []
  (verify-isomorphism {:pre-graph     identity-pre-graph
                       :changed-files []
                       :scope         "test"
                       :skip-rescan?  true}))

(deftest a-stale-stored-edge-does-not-manufacture-a-missing-require
  (testing "an earlier tx removed the call AND its require: the require is
            correctly absent and only the stored edge still claims the call"
    (let [broken-requires (assoc identity-requires "shop.orders" #{})]
      (with-verify-mocks mock-qn->id identity-post-edges broken-requires
        (with-live-source #{}
          (let [r (verify-with-broken-require)]
            (is (contains? r :ok) "the index is stale, the code is not")
            (is (true? (get-in r [:ok :isomorphic?])))
            (is (= [{:ns "shop.orders" :needs "shop.util"}]
                   (get-in r [:ok :stale-index-edges]))
                "and the dropped edge is REPORTED, never silently swallowed")))))))

(deftest a-call-the-source-still-makes-is-still-a-fault
  (testing "live source exhibits the call and the require is missing: real fault"
    (let [broken-requires (assoc identity-requires "shop.orders" #{})]
      (with-verify-mocks mock-qn->id identity-post-edges broken-requires
        (with-live-source #{["shop.orders" "shop.util"]}
          (let [r (verify-with-broken-require)]
            (is (some? (:error r)))
            (is (some #(and (= "shop.orders" (:ns %)) (= "shop.util" (:needs %)))
                      (:missing-requires r)))
            (is (nil? (:stale-index-edges r)) "nothing was dropped")))))))

(deftest an-unavailable-live-analysis-never-clears-a-fault
  (testing "no evidence is not evidence of absence — the fault stands"
    (let [broken-requires (assoc identity-requires "shop.orders" #{})]
      (with-verify-mocks mock-qn->id identity-post-edges broken-requires
        (with-live-source nil
          (let [r (verify-with-broken-require)]
            (is (some? (:error r)))
            (is (seq (:missing-requires r)))))))))

(deftest every-verdict-names-the-index-it-was-read-from
  (testing "a refusal states its evidence and how to settle a stale index"
    (let [broken-requires (assoc identity-requires "shop.orders" #{})]
      (with-verify-mocks mock-qn->id identity-post-edges broken-requires
        (with-live-source #{["shop.orders" "shop.util"]}
          (let [r (verify-with-broken-require)]
            (is (= :stored-carto-index (:evidence r)))
            (is (string? (:hint r)))
            (is (str/includes? (:hint r) "carto scan"))
            (is (str/includes? (:hint r) ":allowed-missing-requires")))))))
  (testing "and so does a clean verdict"
    (with-verify-mocks mock-qn->id identity-post-edges identity-requires
      (with-live-source #{}
        (let [r (verify-with-broken-require)]
          (is (= :stored-carto-index (get-in r [:ok :evidence]))))))))

(deftest verify-isomorphism-new-edge
  (testing "unexpected new inter-form dependency introduced by refactor"
    ;; Post-refactor adds a new edge: shop.checkout/finalize -> shop.orders/b
    ;; which did NOT exist in the pre-graph snapshot.
    (let [post-edges (conj identity-post-edges
                           (depends-on-edge "id-checkout" "id-b"))]
      (with-verify-mocks mock-qn->id post-edges identity-requires
        (let [r (verify-isomorphism
                 {:pre-graph     identity-pre-graph
                  :changed-files []
                  :scope         "test"
                  :skip-rescan?  true})]
          (is (some? (:error r)))
          (let [news (:new-edges r)]
            (is (some #(and (= "shop.checkout/finalize" (:caller %))
                            (= "shop.orders/b"         (:callee %)))
                      news)
                "new-edge fault surfaces unexpected dependency")))))))

(deftest verify-isomorphism-allows-declared-new-edge
  (let [post-edges (conj identity-post-edges
                         (depends-on-edge "id-checkout" "id-b"))
        requires   (assoc identity-requires "shop.checkout" #{"shop.orders"})
        allowed    [{:caller "shop.checkout/finalize"
                     :callee "shop.orders/b"}]]
    (with-verify-mocks mock-qn->id post-edges requires
      (let [r (verify-isomorphism {:pre-graph identity-pre-graph
                                   :changed-files []
                                   :scope "test"
                                   :skip-rescan? true
                                   :allowed-new-edges allowed})]
        (is (contains? r :ok) (str "declared edge should be accepted: " r))
        (is (true? (get-in r [:ok :isomorphic?])))
        (is (= 1 (get-in r [:ok :allowed-new-edges])))))))

(deftest verify-isomorphism-orphaned-reexport
  (testing "re-export target loses all callers + still forwards to moved form"
    ;; Pre: shop.orders/a had a caller (shop.api/post). Post: shop.api/post
    ;; no longer calls a (edge dropped), BUT shop.orders/a still has an
    ;; outgoing edge to another ns form of same short-name (re-export
    ;; pattern: shop.orders/a -> shop.moved/a).
    (let [ext-qn->id  (-> mock-qn->id
                          (assoc "shop.moved/a" "id-moved-a"))
          ;; Drop the shop.api/post -> a edge; add re-export edge a -> moved/a
          post-edges  [(depends-on-edge "id-a"        "id-b")
                       (depends-on-edge "id-b"        "id-c")
                       (depends-on-edge "id-a"        "id-util")
                       (depends-on-edge "id-a"        "id-moved-a")]
          ;; Pre-graph still has api->a
          pre         identity-pre-graph]
      (with-verify-mocks ext-qn->id post-edges identity-requires
        (let [r (verify-isomorphism
                 {:pre-graph     pre
                  :changed-files []
                  :scope         "test"
                  :skip-rescan?  true})]
          (is (some? (:error r)))
          (let [orphans (:orphaned-re-exports r)]
            (is (some #(= "shop.orders/a" (:qn %)) orphans)
                "orphaned-re-export detected on re-export qn with zero callers")))))))

(deftest verify-isomorphism-empty-pre-graph
  (testing "empty universe (no anchor-qns, empty pre-graph) is a no-op :ok —
            apply-patch! must NOT roll back a legitimate pure addition"
    (let [r (verify-isomorphism
             {:pre-graph     []
              :changed-files []
              :scope         "test"
              :skip-rescan?  true})]
      (is (contains? r :ok) "empty universe returns :ok no-op")
      (is (= :no-op (get-in r [:ok :mode])))
      (is (true? (get-in r [:ok :isomorphic?]))))))

(defn- staged-collect-post-edges
  "Stub for the private `collect-post-edges`: hands back `stages` in call
   order, repeating the last once exhausted. Branch mode calls it twice (once
   before the rescan for the baseline, once after), so a two-stage vector
   models a pre-tx snapshot that differs from the post-tx rebuild."
  [stages]
  (let [calls (atom -1)]
    (fn [_qns _project-id]
      (nth stages (min (swap! calls inc) (dec (count stages)))))))

(deftest branch-mode-absent-baseline-is-unverified-not-isomorphic
  (testing "anchors present but the pre-tx snapshot holds NO edges: the run is
            :unverified against an :unavailable baseline, never a clean compare
            (pre-fix this returned :ok {:isomorphic? true :mode :branch-compare})"
    (with-verify-mocks mock-qn->id [] identity-requires
      (let [r (verify-isomorphism
               {:anchor-qns    #{"shop.orders/a" "shop.orders/b"}
                :changed-files []
                :scope         "test"
                :skip-rescan?  true})]
        (is (contains? r :ok) "a clean tx is NOT blocked by an absent baseline")
        (is (= :unverified (get-in r [:ok :isomorphic?])))
        (is (= :unavailable (get-in r [:ok :pre-graph])))
        (is (= :pre-graph-unavailable (get-in r [:ok :mode])))
        (is (= {:qns    ["shop.orders/a" "shop.orders/b"]
                :reason :empty-pre-snapshot}
               (get-in r [:ok :pre-graph-unavailable]))
            ":iso/pre-graph-unavailable row names the anchors and the reason")
        (is (string? (get-in r [:ok :warning])))))))

(deftest absent-baseline-does-not-blame-post-edges-as-new
  (testing "an edge present only in the post graph is NOT charged as
            :iso/new-edge when the baseline was empty — the diff is unprovable
            (pre-fix this returned :err :iso/not-isomorphic with that edge in
            :new-edges)"
    (with-verify-mocks mock-qn->id identity-post-edges
      (assoc identity-requires "shop.checkout" #{"shop.orders"})
      (with-redefs [verify-iso/collect-post-edges
                    (staged-collect-post-edges
                     [#{} #{["shop.checkout/finalize" "shop.orders/b"]}])]
        (let [r (verify-isomorphism
                 {:anchor-qns    #{"shop.checkout/finalize" "shop.orders/b"}
                  :changed-files []
                  :scope         "test"
                  :skip-rescan?  true})]
          (is (contains? r :ok) (str "undeclared post edge must not fail: " r))
          (is (nil? (:error r)))
          (is (= :unverified (get-in r [:ok :isomorphic?])))
          (is (nil? (get-in r [:ok :new-edges]))
              "new-edge classification is skipped, not reported empty-then-failed")
          (is (= 1 (get-in r [:ok :edges-checked]))
              "edges-checked counts the post edges the fallback checks did see"))))))

(deftest absent-baseline-still-gates-on-missing-require
  (testing "a real missing require in the post graph still fails the apply,
            under the distinct :iso/pre-graph-unavailable category and with
            the phantom :new-edges gone (pre-fix: :iso/not-isomorphic carrying
            both the require fault and the phantom new edge)"
    (with-verify-mocks mock-qn->id identity-post-edges identity-requires
      (with-redefs [verify-iso/collect-post-edges
                    (staged-collect-post-edges
                     [#{} #{["shop.checkout/finalize" "shop.orders/b"]}])]
        (let [r (verify-isomorphism
                 {:anchor-qns    #{"shop.checkout/finalize" "shop.orders/b"}
                  :changed-files []
                  :scope         "test"
                  :skip-rescan?  true})]
          (is (= :iso/pre-graph-unavailable (:error r)))
          (is (false? (:isomorphic? r)))
          (is (= :unavailable (:pre-graph r)))
          (is (some #(and (= "shop.checkout" (:ns %))
                          (= "shop.orders" (:needs %)))
                    (:missing-requires r)))
          (is (empty? (:new-edges r))
              "the undeclared post edge is not blamed on top of the real fault")
          (is (empty? (:orphaned-re-exports r)))))))
  (testing "the waiver still disarms exactly that require fault"
    (with-verify-mocks mock-qn->id identity-post-edges identity-requires
      (with-redefs [verify-iso/collect-post-edges
                    (staged-collect-post-edges
                     [#{} #{["shop.checkout/finalize" "shop.orders/b"]}])]
        (let [r (verify-isomorphism
                 {:anchor-qns    #{"shop.checkout/finalize" "shop.orders/b"}
                  :changed-files []
                  :scope         "test"
                  :skip-rescan?  true
                  :allowed-missing-requires [{:ns    "shop.checkout"
                                              :needs "shop.orders"}]})]
          (is (contains? r :ok))
          (is (= :unverified (get-in r [:ok :isomorphic?]))))))))

(deftest absent-baseline-still-gates-on-broken-edge
  (testing "an unresolvable callee in the post graph fails as
            :iso/pre-graph-unavailable + :broken-edges — the baseline-free
            checks keep the apply gate armed"
    (with-verify-mocks mock-qn->id identity-post-edges
      (assoc identity-requires "shop.orders" #{"shop.util" "shop.gone"})
      (with-redefs [verify-iso/collect-post-edges
                    (staged-collect-post-edges
                     [#{} #{["shop.orders/a" "shop.gone/x"]}])]
        (let [r (verify-isomorphism
                 {:anchor-qns    #{"shop.orders/a"}
                  :changed-files []
                  :scope         "test"
                  :skip-rescan?  true})]
          (is (= :iso/pre-graph-unavailable (:error r)))
          (is (some #(and (= "shop.orders/a" (:caller %))
                          (= "shop.gone/x" (:callee %))
                          (= :undefined-var (:reason %)))
                    (:broken-edges r)))
          (is (= {:qns ["shop.orders/a"] :reason :empty-pre-snapshot}
                 (:pre-graph-unavailable r))))))))

(deftest verify-isomorphism-edge-synonyms
  (testing "accepts {:caller :callee} synonym"
    (with-verify-mocks mock-qn->id identity-post-edges identity-requires
      (let [r (verify-isomorphism
               {:pre-graph [{:caller "shop.orders/a" :callee "shop.orders/b"}
                            {:caller "shop.orders/b" :callee "shop.orders/c"}
                            {:caller "shop.orders/a" :callee "shop.util/log"}
                            {:caller "shop.api/post" :callee "shop.orders/a"}]
                :changed-files []
                :scope "test"
                :skip-rescan? true})]
        (is (contains? r :ok))
        (is (true? (get-in r [:ok :isomorphic?])))))))

;; =============================================================================
;; Property tests
;;
;; Invariant: for ANY pre-graph, if the post-refactor KG is exactly the
;; same set of edges AND every caller-ns requires every callee-ns it
;; references, `verify-isomorphism` returns :ok {:isomorphic? true}.
;; This is the identity-refactor property — the conformal mapping is
;; the identity and structure is preserved vacuously.
;; =============================================================================

(def ^:private id-pool
  ["id-a" "id-b" "id-c" "id-d" "id-e" "id-f"])

(def ^:private id->qn
  {"id-a" "ns.x/a" "id-b" "ns.x/b" "id-c" "ns.x/c"
   "id-d" "ns.y/d" "id-e" "ns.y/e" "id-f" "ns.z/f"})

(def ^:private qn->id (into {} (map (fn [[k v]] [v k])) id->qn))

(defn- random-edge-gen []
  (let [ids (gen/elements id-pool)]
    (gen/fmap (fn [[from to]] (depends-on-edge from to))
              (gen/tuple ids ids))))

(tc/defspec identity-refactor-is-isomorphic 50
  (prop/for-all
   [kg-edges (gen/vector (random-edge-gen) 1 15)]
   (let [;; Derive pre-graph: same edges, keyed by qn.
         pre-graph (mapv (fn [e]
                           {:from (id->qn (:kg-edge/from e))
                            :to   (id->qn (:kg-edge/to   e))})
                         kg-edges)
         ;; Full require coverage: every caller-ns requires every
         ;; inter-ns callee-ns that appears in the edges.
         all-requires (reduce
                       (fn [acc {:keys [from to]}]
                         (let [fns (when (and from (pos? (.indexOf ^String from "/")))
                                     (subs from 0 (.indexOf ^String from "/")))
                               tns (when (and to (pos? (.indexOf ^String to "/")))
                                     (subs to 0 (.indexOf ^String to "/")))]
                           (if (and fns tns (not= fns tns))
                             (update acc fns (fnil conj #{}) tns)
                             acc)))
                       {}
                       pre-graph)]
     (with-verify-mocks qn->id kg-edges all-requires
       (let [r (verify-isomorphism
                {:pre-graph     pre-graph
                 :changed-files []
                 :scope         "test"
                 :skip-rescan?  true})]
         (and (contains? r :ok)
              (true? (get-in r [:ok :isomorphic?]))
              ;; forms-verified matches unique qns in pre-graph
              (= (count (into #{} (mapcat (juxt :from :to)) pre-graph))
                 (get-in r [:ok :forms-verified]))))))))

;; =============================================================================
;; Golden: daemon_selection split WITHOUT caller update
;;
;; Scenario: refactor moves three scoring helpers out of
;; `hive-mcp.emacs.daemon-selection` into `hive-mcp.emacs.daemon-scoring`
;; but the callers (daemon-selection/select-daemon and daemon-store/all-daemons)
;; were NOT updated — they still reference the old daemon-selection qns,
;; which no longer resolve. Expected: broken-edge faults on the
;; dangling calls; new-edges if the moved forms gained new deps.
;; =============================================================================

(def ^:private daemon-pre-graph
  [;; Pre-refactor: rank uses score, best uses rank (internal to daemon-selection)
   {:from "hive-mcp.emacs.daemon-selection/rank-daemons"
    :to   "hive-mcp.emacs.daemon-selection/score-daemon"}
   {:from "hive-mcp.emacs.daemon-selection/best-daemon"
    :to   "hive-mcp.emacs.daemon-selection/rank-daemons"}
   ;; score reaches into client (outbound)
   {:from "hive-mcp.emacs.daemon-selection/score-daemon"
    :to   "hive-mcp.emacs.client/eval-elisp"}
   ;; survivor + store call best (inbound)
   {:from "hive-mcp.emacs.daemon-selection/select-daemon"
    :to   "hive-mcp.emacs.daemon-selection/best-daemon"}
   {:from "hive-mcp.emacs.daemon-store/all-daemons"
    :to   "hive-mcp.emacs.daemon-selection/best-daemon"}])

;; Post-refactor KG: moved forms live under daemon-scoring; daemon-selection
;; callers NOT updated — their edges still reference old qns which are GONE.
(def ^:private daemon-post-qn->id
  {"hive-mcp.emacs.daemon-scoring/score-daemon"     "id-score"
   "hive-mcp.emacs.daemon-scoring/rank-daemons"     "id-rank"
   "hive-mcp.emacs.daemon-scoring/best-daemon"      "id-best"
   "hive-mcp.emacs.daemon-selection/select-daemon"  "id-select"
   "hive-mcp.emacs.client/eval-elisp"               "id-client-eval"
   "hive-mcp.emacs.daemon-store/all-daemons"        "id-store-all"})

;; Post KG edges: rank->score, best->rank, score->client survive under
;; new ns. select->best and store->best DROPPED (callers point at GONE
;; qns — reports as broken-edge). No replacement edges added.
(def ^:private daemon-post-edges
  [(depends-on-edge "id-rank"  "id-score")
   (depends-on-edge "id-best"  "id-rank")
   (depends-on-edge "id-score" "id-client-eval")])

(def ^:private daemon-post-requires
  ;; daemon-scoring requires client, but NOT updated elsewhere
  {"hive-mcp.emacs.daemon-scoring"   #{"hive-mcp.emacs.client"}
   "hive-mcp.emacs.daemon-selection" #{}
   "hive-mcp.emacs.daemon-store"     #{}
   "hive-mcp.emacs.client"           #{}})

(defn- shape-of-rows
  [rows ks]
  (->> rows
       (mapv (fn [r] (mapv r ks)))
       (sort)
       vec))

(deftest-golden daemon-selection-broken-refactor-shape
  "test/golden/carto-editing/verify-iso-daemon-selection.edn"
  (with-verify-mocks daemon-post-qn->id daemon-post-edges daemon-post-requires
    (let [r (verify-isomorphism
             {:pre-graph     daemon-pre-graph
              :changed-files []
              :scope         "hive-mcp"
              :skip-rescan?  true})]
      {:ok?               (contains? r :ok)
       :err-present?      (some? (:error r))
       :isomorphic?       (or (get-in r [:ok  :isomorphic?])
                              (:isomorphic? r))
       :forms-verified    (or (get-in r [:ok  :forms-verified])
                              (:forms-verified r))
       :edges-checked     (or (get-in r [:ok  :edges-checked])
                              (:edges-checked r))
       :broken-edges      (shape-of-rows (:broken-edges r)
                                         [:caller :callee :reason])
       :missing-requires  (shape-of-rows (:missing-requires r)
                                         [:ns :needs])
       :orphaned-re-exports (shape-of-rows (:orphaned-re-exports r)
                                           [:qn])
       :new-edges         (shape-of-rows (:new-edges r)
                                         [:caller :callee])})))

;; =============================================================================
;; IsoFault ADT smoke
;; =============================================================================

(deftest iso-fault-adt-shape
  (testing "constructors produce well-formed ADT values"
    (let [b (iso-fault :iso/broken-edge
                       {:caller "ns/a" :callee "ns/b" :reason :undefined-var})]
      (is (= :IsoFault (:adt/type b)))
      (is (= :iso/broken-edge (:adt/variant b)))
      (is (= "ns/a" (:caller b)))
      (is (= :undefined-var (:reason b))))
    (let [m (iso-fault :iso/missing-require {:ns "a" :needs "b"})]
      (is (= :iso/missing-require (:adt/variant m))))
    (let [o (iso-fault :iso/orphaned-reexport {:qn "ns/x"})]
      (is (= :iso/orphaned-reexport (:adt/variant o))))
    (let [n (iso-fault :iso/new-edge {:caller "ns/a" :callee "ns/b"})]
      (is (= :iso/new-edge (:adt/variant n))))
    (let [p (iso-fault :iso/pre-graph-unavailable
                       {:qns ["ns/a" "ns/b"] :reason :empty-pre-snapshot})]
      (is (= :iso/pre-graph-unavailable (:adt/variant p)))
      (is (= ["ns/a" "ns/b"] (:qns p)))
      (is (= :empty-pre-snapshot (:reason p)))))
  (testing "unknown variant throws (closed sum type)"
    (is (thrown? clojure.lang.ExceptionInfo
                 (iso-fault :iso/bogus {:caller "x" :callee "y"})))))