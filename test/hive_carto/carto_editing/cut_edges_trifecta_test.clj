;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.cut-edges-trifecta-test
  "Trifecta tests for `compute-cut-edges` (conformal-mapping cut analysis):

   - Unit:     deterministic mock KG; verifies internal/outbound/inbound
               partition shape, requires-needed/callers-to-update derivation,
               ROP error on first unresolved qn, and idempotent dedup.
   - Property: for any random partition of an edge population into in/out
               sets, |internal| + |outbound| + |inbound| equals the count
               of unique edges incident to the in-set (the partition is a
               disjoint cover, no edge double-counted, no edge dropped).
   - Golden:   pinned shape for a `daemon_selection`-style split — the
               extraction set takes scoring helpers out of a daemon module,
               leaving caller updates in the surviving namespace.

   All tests bypass the budget gate via `with-redefs` of `run-budgeted` so
   reads stay synchronous and free of `hive-weave.gate` interaction."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.carto-editing.queries :as q]))

;; =============================================================================
;; Private symbol reach (clj-kondo-clean)
;; =============================================================================

(def ^:private compute-cut-edges
  q/compute-cut-edges)

(def ^:private partition-edges*
  (deref (resolve 'hive-carto.artisan.carto.read.cut-edges/partition-edges)))

(def ^:private cut-edge q/cut-edge)

;; =============================================================================
;; Mock fixtures (deterministic)
;; =============================================================================

(defn- snippet
  "Build a fake carto snippet entry for a qn."
  [entry-id qn]
  {:id    entry-id
   :tags  ["carto" (str "qn:" qn)
           (str "ns:" (subs qn 0 (.lastIndexOf ^String qn "/")))]})

(defn- depends-on-edge
  "Build a fake KG :depends-on edge."
  [from-id to-id]
  {:kg-edge/from       from-id
   :kg-edge/to         to-id
   :kg-edge/relation   :depends-on
   :kg-edge/confidence 0.9})

;; Three forms in the extraction set (shop.orders/{a,b,c}) and three
;; outsiders (shop.api/post, shop.checkout/finalize, shop.util/log).
(def ^:private mock-qn->id
  {"shop.orders/a"          "id-a"
   "shop.orders/b"          "id-b"
   "shop.orders/c"          "id-c"
   "shop.api/post"          "id-api"
   "shop.checkout/finalize" "id-checkout"
   "shop.util/log"          "id-util"})

(def ^:private mock-entries
  (into {} (map (fn [[qn id]] [id (snippet id qn)])) mock-qn->id))

;; Edge population (canonical: each edge appears once in this seq).
;;   in-set internal: a -> b, b -> c
;;   outbound       : a -> shop.util/log
;;   inbound        : shop.api/post -> a, shop.checkout/finalize -> c
(def ^:private mock-edges
  [(depends-on-edge "id-a" "id-b")
   (depends-on-edge "id-b" "id-c")
   (depends-on-edge "id-a" "id-util")
   (depends-on-edge "id-api" "id-a")
   (depends-on-edge "id-checkout" "id-c")])

(defn- edges-from
  "Group edges by :kg-edge/from for batch-get-edges-from mock shape
   ({entry-id -> [edge ...]})."
  [edges]
  (group-by :kg-edge/from edges))

(defn- edges-to
  "Group edges by :kg-edge/to for batch-get-edges-to mock shape."
  [edges]
  (group-by :kg-edge/to edges))

;; =============================================================================
;; Mock harness
;; =============================================================================

(defmacro ^:private with-cut-edges-mocks
  "Bind `compute-cut-edges` cold-query dependencies to deterministic fakes.
   - resolve-qn-raw: qn -> {:entry-id (mock-qn->id qn)}
   - batch-get-edges-from / batch-get-edges-to: filter on requested ids
   - query-memory: carto entry scan -> every entry in mock-entries
   - run-budgeted: bypass gate + budget — call thunk synchronously."
  [edges-sym & body]
  `(let [edges#       ~edges-sym
         out-by-id#   (edges-from edges#)
         in-by-id#    (edges-to   edges#)]
     (with-redefs
       [hive-carto.artisan.carto.read.resolve/run-budgeted
        (fn [_stage# thunk# _to#] (thunk#))

        hive-carto.artisan.carto.read.resolve/resolve-qn-raw
        (fn [qn# _proj#]
          (when-let [eid# (get mock-qn->id qn#)]
            {:qn qn# :entry-id eid#}))

        hive-carto.artisan.carto.read.edge-helpers/batch-get-edges-from
        (fn [ids#]
          (let [s# (set ids#)]
            (into {}
                  (filter (fn [[k# _v#]] (contains? s# k#)))
                  out-by-id#)))

        hive-carto.artisan.carto.read.edge-helpers/batch-get-edges-to
        (fn [ids#]
          (let [s# (set ids#)]
            (into {}
                  (filter (fn [[k# _v#]] (contains? s# k#)))
                  in-by-id#)))

        hive-carto.artisan.carto.read.resolve/query-memory
        (fn [_tags# _proj# & _opts#] (vec (vals mock-entries)))]
       ~@body)))

;; =============================================================================
;; Unit tests
;; =============================================================================

(deftest compute-cut-edges-unit
  (testing "happy path: 3-form set, partitions :internal/:outbound/:inbound"
    (with-cut-edges-mocks mock-edges
      (let [r (compute-cut-edges
               {:qns ["shop.orders/a" "shop.orders/b" "shop.orders/c"]
                :scope "test-project"})]
        (is (contains? r :ok) "ROP shape: success returns :ok")
        (let [{:keys [internal outbound inbound
                      requires-needed callers-to-update]} (:ok r)
              edge-set (fn [rows] (set (map (juxt :from :to) rows)))]
          (is (= #{["shop.orders/a" "shop.orders/b"]
                   ["shop.orders/b" "shop.orders/c"]}
                 (edge-set internal))
              "internal: edges with both endpoints in set")
          (is (= #{["shop.orders/a" "shop.util/log"]}
                 (edge-set outbound))
              "outbound: from in-set, to outside")
          (is (= #{["shop.api/post"          "shop.orders/a"]
                   ["shop.checkout/finalize" "shop.orders/c"]}
                 (edge-set inbound))
              "inbound: from outside, to in-set")
          (is (= #{"shop.util"} requires-needed)
              "requires-needed: namespaces of outbound :to qns")
          (is (= #{"shop.api" "shop.checkout"} callers-to-update)
              "callers-to-update: namespaces of inbound :from qns")))))

  (testing "internal edges counted ONCE (not duplicated across passes)"
    (with-cut-edges-mocks mock-edges
      (let [{:keys [ok]} (compute-cut-edges
                          {:qns ["shop.orders/a" "shop.orders/b" "shop.orders/c"]
                           :scope "test"})
            edges (concat (:internal ok) (:outbound ok) (:inbound ok))
            pairs (map (juxt :from :to) edges)]
        (is (= (count pairs) (count (set pairs)))
            "no duplicate edges across the three partitions"))))

  (testing "single-form set: all dependencies are outbound; all callers inbound"
    (with-cut-edges-mocks mock-edges
      (let [{:keys [ok]} (compute-cut-edges
                          {:qns ["shop.orders/a"] :scope "test"})]
        ;; a -> b, a -> util  : both outbound (b not in set)
        ;; api -> a           : inbound
        (is (empty? (:internal ok)) "lone form -> no internal edges")
        (is (= #{["shop.orders/a" "shop.orders/b"]
                 ["shop.orders/a" "shop.util/log"]}
               (set (map (juxt :from :to) (:outbound ok)))))
        (is (= #{["shop.api/post" "shop.orders/a"]}
               (set (map (juxt :from :to) (:inbound ok))))))))

  (testing "qn not in KG: ROP :error :form-not-in-kg with offending qn"
    (with-cut-edges-mocks mock-edges
      (let [r (compute-cut-edges
               {:qns ["shop.orders/a" "shop.ghost/missing"]
                :scope "test"})]
        (is (= :form-not-in-kg (:error r)))
        (is (= "shop.ghost/missing" (:qn r)))
        (is (not (contains? r :ok)) "no :ok payload on error"))))

  (testing "empty qns: ROP :error :empty-qns (defensive guard)"
    (let [r (compute-cut-edges {:qns [] :scope "test"})]
      (is (= :empty-qns (:error r))))))

;; =============================================================================
;; Property tests
;; =============================================================================

(defn- random-edges
  "Generator for KG edges over node ids drawn from `id-pool`."
  [id-pool]
  (let [ids (gen/elements id-pool)]
    (gen/fmap (fn [[from to]] (depends-on-edge from to))
              (gen/tuple ids ids))))

(def ^:private id-pool
  ["id-a" "id-b" "id-c" "id-d" "id-e" "id-f"])

(def ^:private id->qn
  {"id-a" "ns.x/a" "id-b" "ns.x/b" "id-c" "ns.x/c"
   "id-d" "ns.y/d" "id-e" "ns.y/e" "id-f" "ns.z/f"})

(def ^:private qn->id (into {} (map (fn [[k v]] [v k])) id->qn))

(tc/defspec partition-is-disjoint-cover 50
  (prop/for-all
   [edges      (gen/vector (random-edges id-pool) 0 30)
    in-set-qns (gen/such-that seq
                              (gen/vector-distinct (gen/elements (vals id->qn))
                                                   {:max-elements 4})
                              25)]
   (let [in-set-ids (set (map qn->id in-set-qns))
         id->qn-in  (select-keys id->qn in-set-ids)
         resolve-fn (fn [id] (get id->qn id))
         outgoing   (filter #(contains? in-set-ids (:kg-edge/from %)) edges)
         incoming   (filter #(contains? in-set-ids (:kg-edge/to   %)) edges)
         {:keys [internal outbound inbound]}
         (partition-edges* outgoing incoming in-set-ids id->qn-in resolve-fn)
         ;; Pull plain {:from :to} from ADT values for comparison
         strip      (fn [s] (set (map (fn [e] [(:from e) (:to e)]) s)))
         total      (set/union (strip internal) (strip outbound) (strip inbound))
         ;; Build the unique-edge baseline manually
         in-or-out  (filter (fn [e]
                              (or (contains? in-set-ids (:kg-edge/from e))
                                  (contains? in-set-ids (:kg-edge/to   e))))
                            edges)
         expected   (set (map (fn [e]
                                [(get id->qn (:kg-edge/from e))
                                 (get id->qn (:kg-edge/to   e))])
                              in-or-out))]
     (and
      ;; (1) Disjoint: no edge appears in two partitions.
      (empty? (set/intersection (strip internal) (strip outbound)))
      (empty? (set/intersection (strip internal) (strip inbound)))
      (empty? (set/intersection (strip outbound) (strip inbound)))
      ;; (2) Cover: every edge incident to the in-set lands in exactly one
      ;; partition (modulo ADT dedup of duplicate raw edges).
      (= total expected)))))

(tc/defspec internal-symmetry 50
  ;; Symmetry property: an edge classified :internal must have BOTH endpoints
  ;; in the in-set; :outbound :from is in, :to is out; :inbound vice-versa.
  (prop/for-all
   [edges      (gen/vector (random-edges id-pool) 1 20)
    in-set-qns (gen/such-that seq
                              (gen/vector-distinct (gen/elements (vals id->qn))
                                                   {:max-elements 3})
                              25)]
   (let [in-set-ids (set (map qn->id in-set-qns))
         in-set-qn-set (set (map id->qn in-set-ids))
         id->qn-in  (select-keys id->qn in-set-ids)
         resolve-fn (fn [id] (get id->qn id))
         outgoing   (filter #(contains? in-set-ids (:kg-edge/from %)) edges)
         incoming   (filter #(contains? in-set-ids (:kg-edge/to   %)) edges)
         {:keys [internal outbound inbound]}
         (partition-edges* outgoing incoming in-set-ids id->qn-in resolve-fn)]
     (and
      (every? #(and (in-set-qn-set (:from %))
                    (in-set-qn-set (:to   %))) internal)
      (every? #(and (in-set-qn-set (:from %))
                    (not (in-set-qn-set (:to %)))) outbound)
      (every? #(and (not (in-set-qn-set (:from %)))
                    (in-set-qn-set (:to %))) inbound)))))

;; =============================================================================
;; Golden: daemon_selection split
;;
;; Scenario: extract scoring helpers out of `hive-mcp.emacs.daemon-selection`
;; into a new `hive-mcp.emacs.daemon-scoring` ns. Three scoring forms move;
;; the daemon-selection survivors call into the moved set; the moved set
;; calls into emacs.client (outbound) and is called by emacs.daemon-store
;; (inbound) — characteristic split-shape that pins the response schema.
;; =============================================================================

(def ^:private daemon-qn->id
  {"hive-mcp.emacs.daemon-selection/score-daemon"  "id-score"
   "hive-mcp.emacs.daemon-selection/rank-daemons"  "id-rank"
   "hive-mcp.emacs.daemon-selection/best-daemon"   "id-best"
   ;; outsiders
   "hive-mcp.emacs.daemon-selection/select-daemon" "id-select"
   "hive-mcp.emacs.client/eval-elisp"              "id-client-eval"
   "hive-mcp.emacs.daemon-store/all-daemons"       "id-store-all"})

(def ^:private daemon-entries
  (into {} (map (fn [[qn id]] [id (snippet id qn)])) daemon-qn->id))

(def ^:private daemon-edges
  [;; internal: rank uses score, best uses rank
   (depends-on-edge "id-rank"  "id-score")
   (depends-on-edge "id-best"  "id-rank")
   ;; outbound: score reaches into client
   (depends-on-edge "id-score" "id-client-eval")
   ;; inbound: select-daemon (survivor) calls best; store calls best too
   (depends-on-edge "id-select"    "id-best")
   (depends-on-edge "id-store-all" "id-best")])

(defmacro ^:private with-daemon-mocks [& body]
  `(with-redefs
     [hive-carto.artisan.carto.read.resolve/run-budgeted
      (fn [_stage# thunk# _to#] (thunk#))

      hive-carto.artisan.carto.read.resolve/resolve-qn-raw
      (fn [qn# _proj#]
        (when-let [eid# (get daemon-qn->id qn#)]
          {:qn qn# :entry-id eid#}))

      hive-carto.artisan.carto.read.edge-helpers/batch-get-edges-from
      (fn [ids#]
        (let [s# (set ids#)
              by# (group-by :kg-edge/from daemon-edges)]
          (into {} (filter (fn [[k# _v#]] (contains? s# k#))) by#)))

      hive-carto.artisan.carto.read.edge-helpers/batch-get-edges-to
      (fn [ids#]
        (let [s# (set ids#)
              by# (group-by :kg-edge/to daemon-edges)]
          (into {} (filter (fn [[k# _v#]] (contains? s# k#))) by#)))

      hive-carto.artisan.carto.read.resolve/query-memory
      (fn [_tags# _proj# & _opts#] (vec (vals daemon-entries)))]
     ~@body))

(defn- shape-of-rows
  [rows]
  (->> rows
       (mapv (fn [r] [(:from r) (:to r)]))
       (sort)
       vec))

(deftest-golden daemon-selection-cut-shape
  "test/golden/carto-editing/daemon-selection-cut-shape.edn"
  (with-daemon-mocks
    (let [r (compute-cut-edges
             {:qns ["hive-mcp.emacs.daemon-selection/score-daemon"
                    "hive-mcp.emacs.daemon-selection/rank-daemons"
                    "hive-mcp.emacs.daemon-selection/best-daemon"]
              :scope "hive-mcp"})
          {:keys [internal outbound inbound
                  requires-needed callers-to-update]} (:ok r)]
      ;; Pin the partition shape, the requires-needed/callers-to-update sets,
      ;; and the ROP envelope (success ⇒ no :error key).
      {:ok?               (contains? r :ok)
       :error-present?    (contains? r :error)
       :internal-edges    (shape-of-rows internal)
       :outbound-edges    (shape-of-rows outbound)
       :inbound-edges     (shape-of-rows inbound)
       :requires-needed   (vec (sort requires-needed))
       :callers-to-update (vec (sort callers-to-update))})))

;; =============================================================================
;; CutEdge ADT smoke
;; =============================================================================

(deftest cut-edge-adt-shape
  (testing "constructor produces well-formed ADT values"
    (let [e (cut-edge :cut-edge/internal {:from "ns/a" :to "ns/b"})]
      (is (= :CutEdge (:adt/type e)))
      (is (= :cut-edge/internal (:adt/variant e)))
      (is (= "ns/a" (:from e)))
      (is (= "ns/b" (:to e)))))
  (testing "unknown variant throws (closed sum type)"
    (is (thrown? clojure.lang.ExceptionInfo
                 (cut-edge :cut-edge/bogus {:from "x" :to "y"})))))
