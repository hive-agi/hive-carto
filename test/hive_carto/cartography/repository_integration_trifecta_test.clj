;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.repository-integration-trifecta-test
  "L2/L3 integration trifecta for the carto SlotRepository round-trip planes.

   Seeds a tiny KNOWN edge graph into a FRESH in-memory :carto datascript slot
   (via the test-support carto-isolation dynamic fixture — scoped, isolated,
   unwinds; safe alongside concurrent agents) and asserts ROUND-TRIP
   COMPLETENESS, not just shape:

     - assert-edge!/seed -> callers/callees return EXACTLY the seeded neighbors
       (count-parity: row-count == neighbor-set size == edge-id-set size).
     - implements-of returns exactly the :implements neighbor.
     - impact bounded-bfs reaches EXACTLY the expected transitive set.
     - definition embeds granular form-content when a granular is injected and
       degrades to the :carto/capability-unsupported marker (identical envelope)
       when nil.
     - analytic-slot separation: centrality routed at the :carto EDGE slot finds
       no :synth/* plane (empty), confirming edge-slot != analytic-slot.

   Facets:
     - golden   : the full round-trip projection over the canonical seed graph,
                  snapshot-pinned (generate-then-pin — values captured by running
                  the real fns in the REPL, never hand-fabricated).
     - property : the subject is total over the case domain (never throws; every
                  plane keyed; sets are sets; counts are nat-ints).
     - mutation : broken round-trips (dropped caller, inflated caller-count,
                  swapped neighbor sets, lost granular content, broken bfs reach)
                  MUST be caught by the completeness assertions.

   GAP: L4 E2E through handle-codebase-map is out of scope here (this cluster is
   L2/L3 protocol-level integration). The cross-backend datascript==datalevin
   value-equality contract lives in repository_contract_test.clj.

   Run from nREPL:
     (clojure.test/run-tests 'hive-carto.cartography.repository-integration-trifecta-test)"
  (:require [clojure.test :refer [is]]
            [clojure.test.check.generators :as gen]
            [hive-dsl.result :as r]
            [hive-test.isolation :as iso]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.locator :as loc]
            [hive-carto.cartography.repository :as repo]
            [hive-carto.cartography.repository.adapter :as adapter]
            [hive-carto.cartography.scope :as scope]
            [hive-carto.cartography.test-support.carto-isolation :as ciso]))

;; =============================================================================
;; Seed graph + test doubles
;; =============================================================================

(def ^:private seed-scope "hive-knowledge")

;; Canonical known graph (scope = seed-scope), node ids ARE entry-ids:
;;   B  --depends-on-->  A    (so A's caller is B)
;;   C  --depends-on-->  A    (so A's caller is C)
;;   A  --depends-on-->  D    (so A's callee  is D)
;;   D  --depends-on-->  E    (transitive depth for impact-from-D)
;;   A  --implements-->  PROTO (so A's :implements callee is PROTO)
(def ^:private seed-edges
  [(ciso/edge "e-BA" "B" "A" :depends-on seed-scope)
   (ciso/edge "e-CA" "C" "A" :depends-on seed-scope)
   (ciso/edge "e-AD" "A" "D" :depends-on seed-scope)
   (ciso/edge "e-DE" "D" "E" :depends-on seed-scope)
   (ciso/edge "e-AP" "A" "PROTO" :implements seed-scope)])

(defn- fixed-locator
  "ILocator resolving ANY qn to a fixed entry-id. SlotRepository structural reads
   resolve the subject qn to `eid` (the graph node) so the round-trip targets a
   known seeded node — the contract is the seeded-graph traversal, not qn->loc
   hydration accuracy."
  [eid]
  (reify loc/ILocator
    (resolve-form-location [_ _qn _scope]
      (r/ok {:file "seed.clj" :line 1 :col 1 :form-text "" :entry-id eid}))))

;; Deterministic granular: form-content embeds a fixed snippet (definition
;; content-embed path); namespace/semantic planes return empty (unused here).
(defrecord StubGranular []
  repo/ISnippetRead
  (locate [_ qn _] (r/ok {:qn qn :entry-id "g-eid"}))
  (namespace-snippets [_ n _] (r/ok [{:entry-id "ns-eid" :ns n :qn (str n "/f")}]))
  (form-content [_ eid] (r/ok {:entry-id eid :content "(defn seeded [])" :qn "seeded/qn"}))
  repo/ISemanticRead
  (search-similar [_ _ _ _] (r/ok []))
  (similar-to-form [_ _ _] (r/ok [])))

;; =============================================================================
;; Subject — full round-trip over the seeded graph -> stable projection
;; =============================================================================

(defn- neighbor-set [res] (when (r/ok? res) (set (map :node (:ok res)))))
(defn- rel-set [res]      (when (r/ok? res) (set (map :relation (:ok res)))))
(defn- edge-id-set [res]  (when (r/ok? res) (set (map :edge-id (:ok res)))))

(defn- real-roundtrip
  "The actual round-trip implementation. Held in a SEPARATE (never-mutated) var
   so the mutation facet — which rebinds `run-repository-roundtrip` — can still
   recover the truthful baseline (`assert-roundtrip-baseline`) without recursing
   into the live mutant."
  [_scenario]
  (let [out    (atom nil)
        runner (iso/emit-isolation :carto)]
    (runner
     (fn []
       (scope/clear-alias-cache!)
       (ciso/seed-edges! seed-edges)
       (let [rp-A    (adapter/make-repository :carto {:locator (fixed-locator "A") :granular nil})
             rp-Ag   (adapter/make-repository :carto {:locator (fixed-locator "A") :granular (->StubGranular)})
             rp-D    (adapter/make-repository :carto {:locator (fixed-locator "D") :granular nil})
             rp-Ac   (repo/->slot-repository :carto {:locator (fixed-locator "A") :analytic-slot :carto})
             callers (repo/callers rp-A "any/A" seed-scope)
             callees (repo/callees rp-A "any/A" seed-scope)
             impls   (repo/implements-of rp-A "any/A" seed-scope)
             imp-A2  (repo/impact rp-A "any/A" seed-scope 2)
             imp-D2  (repo/impact rp-D "any/D" seed-scope 2)
             def-n   (repo/definition rp-A "any/A" seed-scope)
             def-g   (repo/definition rp-Ag "any/A" seed-scope)
             centr   (repo/centrality rp-Ac "any/A" seed-scope :synth/betweenness)]
         (reset! out
           {:callers     {:neighbors (neighbor-set callers)
                          :rels      (rel-set callers)
                          :edge-ids  (edge-id-set callers)
                          :count     (count (:ok callers))}
            :callees     {:neighbors (neighbor-set callees)
                          :rels      (rel-set callees)
                          :edge-ids  (edge-id-set callees)
                          :count     (count (:ok callees))}
            :implements  {:neighbors (neighbor-set impls)
                          :rels      (rel-set impls)
                          :count     (count (:ok impls))}
            :impact-A-d2 {:reached    (set (get-in imp-A2 [:ok :reached]))
                          :depth      (get-in imp-A2 [:ok :depth])
                          :truncated? (get-in imp-A2 [:ok :truncated?])}
            :impact-D-d2 {:reached (set (get-in imp-D2 [:ok :reached]))
                          :depth   (get-in imp-D2 [:ok :depth])}
            :definition  {:caller-count      (-> def-n :ok first :caller-count)
                          :degraded-content? (= :carto/capability-unsupported
                                                (-> def-n :ok first :content :degraded))
                          :granular-content  (-> def-g :ok first :content :content)
                          :envelope-parity?  (= (count (:ok def-n)) (count (:ok def-g)) 1)}
            :analytic    {:slot               (get-in centr [:ok :slot])
                          :empty-on-edge-slot? (empty? (get-in centr [:ok :results]))}}))))
    @out))

(defn run-repository-roundtrip
  "Public trifecta subject — delegates to `real-roundtrip`. This is the var the
   golden/property facets exercise and the mutation facet rebinds.

   `_scenario` is the case/property input key (single canonical graph today) —
   kept so golden+property facets have a clean input domain. Deterministic:
   isolation gives a fresh store each call; no shared mutation."
  [scenario]
  (real-roundtrip scenario))

;; =============================================================================
;; Facet wiring
;; =============================================================================

(def ^:private cases
  {:canonical :canonical})

(def ^:private gen-scenario
  (gen/elements (vals cases)))

(defn- roundtrip-shape-ok?
  "Totality predicate: subject never throws and always emits the full keyed
   projection with set/nat-int shapes. Property facet."
  [out]
  (and (map? out)
       (every? out [:callers :callees :implements :impact-A-d2 :impact-D-d2
                    :definition :analytic])
       (set? (get-in out [:callers :neighbors]))
       (set? (get-in out [:callees :neighbors]))
       (set? (get-in out [:implements :neighbors]))
       (nat-int? (get-in out [:callers :count]))
       (nat-int? (get-in out [:callees :count]))
       (nat-int? (get-in out [:definition :caller-count]))
       (set? (get-in out [:impact-A-d2 :reached]))
       (set? (get-in out [:impact-D-d2 :reached]))
       (boolean? (get-in out [:definition :envelope-parity?]))
       (boolean? (get-in out [:analytic :empty-on-edge-slot?]))))

(defn- assert-roundtrip-baseline
  "The REAL round-trip output, used as the mutants' starting point so each mutant
   differs from the truth by ONLY its single corruption (every other completeness
   assertion still passes under the mutant — the failing assertion is precisely
   the one the mutant targets, proving the assertion's discriminating power)."
  []
  (real-roundtrip :canonical))

(defn- assert-roundtrip-completeness
  "Explicit COMPLETENESS / invariant assertions over the canonical seed graph.
   Calls the subject var so mutation rebinds take effect (mutation facet)."
  []
  (let [out (run-repository-roundtrip :canonical)
        {:keys [callers callees implements impact-A-d2 impact-D-d2
                definition analytic]} out]
    ;; --- callers round-trip: exactly the two seeded :depends-on edges to A ---
    (is (= #{"B" "C"} (:neighbors callers)) "callers = exactly the seeded {B C}")
    (is (= #{"e-BA" "e-CA"} (:edge-ids callers)) "every seeded caller edge round-trips")
    (is (= #{:depends-on} (:rels callers)))
    ;; count-parity: row-count == neighbor-set size == edge-id-set size (no dups/drops)
    (is (= 2 (:count callers)
           (count (:neighbors callers))
           (count (:edge-ids callers)))
        "caller count-parity: rows == neighbors == edge-ids == 2")
    ;; --- callees round-trip: exactly the one seeded :depends-on edge from A ---
    (is (= #{"D"} (:neighbors callees)) "callees = exactly {D}")
    (is (= #{"e-AD"} (:edge-ids callees)))
    (is (= 1 (:count callees) (count (:neighbors callees)) (count (:edge-ids callees)))
        "callee count-parity")
    ;; --- implements-of: exactly the seeded :implements neighbor ---
    (is (= #{"PROTO"} (:neighbors implements)) "implements-of = exactly {PROTO}")
    (is (= #{:implements} (:rels implements)))
    (is (= 1 (:count implements)))
    ;; --- impact bounded-bfs reaches EXACTLY the expected transitive sets ---
    (is (= #{"B" "C"} (:reached impact-A-d2)) "impact(A,2) reaches exactly its callers {B C}")
    (is (false? (:truncated? impact-A-d2)) "small graph never truncates")
    (is (= #{"A" "B" "C"} (:reached impact-D-d2))
        "impact(D,2) reaches A (caller of D) then B,C (callers of A) — full transitive set")
    ;; --- definition: content embed vs degrade, identical envelope ---
    (is (= 2 (:caller-count definition)) "definition caller-count parity with seeded callers")
    (is (true? (:degraded-content? definition))
        "nil granular -> :carto/capability-unsupported content marker")
    (is (= "(defn seeded [])" (:granular-content definition))
        "injected granular -> embedded real form-content")
    (is (true? (:envelope-parity? definition))
        "degraded and embedded definitions share the SAME 1-row envelope shape")
    ;; --- analytic-slot separation ---
    (is (= :carto (:slot analytic)) "centrality query ran on the configured analytic-slot")
    (is (true? (:empty-on-edge-slot? analytic))
        ":carto EDGE slot carries no :synth/* plane — separate from the analytic slot")))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta repository-roundtrip-contract
  hive-carto.cartography.repository-integration-trifecta-test/run-repository-roundtrip
  {:golden-path "test/golden/cartography/repository/integration/roundtrip.edn"
   :cases       cases
   :gen         gen-scenario
   :pred        roundtrip-shape-ok?
   :property-type :pred
   :num-tests   25
   :mutations
   [["drop-a-caller"
     (fn [_]
       (-> (assert-roundtrip-baseline)
           (assoc-in [:callers :neighbors] #{"B"})
           (assoc-in [:callers :edge-ids] #{"e-BA"})
           (assoc-in [:callers :count] 1)))]
    ["inflate-caller-count"
     (fn [_] (assoc-in (assert-roundtrip-baseline) [:definition :caller-count] 99))]
    ["swap-callers-callees"
     (fn [_]
       (let [b (assert-roundtrip-baseline)]
         (assoc b :callers (:callees b) :callees (:callers b))))]
    ["lose-granular-content"
     (fn [_] (assoc-in (assert-roundtrip-baseline) [:definition :granular-content] nil))]
    ["bfs-misses-transitive"
     (fn [_] (assoc-in (assert-roundtrip-baseline) [:impact-D-d2 :reached] #{"A"}))]
    ["analytic-leaks-into-edge-slot"
     (fn [_] (assoc-in (assert-roundtrip-baseline) [:analytic :empty-on-edge-slot?] false))]]
   :assert assert-roundtrip-completeness})

(comment
  (clojure.test/run-tests 'hive-carto.cartography.repository-integration-trifecta-test))
