;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.repository-test
  "Contract tests for the carto Repository layer (CARTO-REPO P1/P2).

   Deterministic facets (no live store):
     - schema-adapter : ISchemaAdapter projects the canonical attr-spec into
                        datascript / datalevin / datahike shapes consistently.
     - registry       : pure value-shaping (composite-score, edge-rows,
                        bounded-bfs caps, *->tx, build-spec portability).
     - capability gate : DefaultCartoAdapter delegates mandatory planes to a
                        stub inner and turns deferred planes into
                        :carto/capability-unsupported (LSP / DefaultAdapter).
     - write guard    : SlotRepository/retract-edge! refuses without :i-mean-it.

   Integration facet (^:integration — needs a populated :carto slot):
     - SlotRepository structural reads resolve + hydrate against the live KG.

   Run from nREPL:
     (clojure.test/run-tests 'hive-carto.cartography.repository-test)"
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-dsl.result :as r]
            [hive-carto.cartography.locator :as loc]
            [hive-carto.cartography.repository :as repo]
            [hive-carto.cartography.repository.adapter :as adapter]
            [hive-carto.cartography.repository.granular :as gran]
            [hive-carto.cartography.repository.registry :as reg]
            [hive-carto.cartography.repository.schema-adapter :as sa]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.handlers.datalog :as dl]
            [hive-carto.cartography.slots :as slots]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.ports :as mem]
            [hive-carto.cartography.test-support.carto-isolation :as cis]
            [hive-carto.cartography.test-support.mem-slot :as mem-slot]))

;; =============================================================================
;; schema-adapter — per-backend projection of the canonical attr-spec
;; =============================================================================

(def ^:private adapter* (sa/make-schema-adapter))
(def ^:private ds-schema (sa/datascript-schema adapter*))
(def ^:private dl-schema (sa/datalevin-schema adapter*))
(def ^:private dh-schema (sa/datahike-schema adapter*))
(def ^:private dh-by-ident (into {} (map (juxt :db/ident identity)) dh-schema))

(deftest ^:contract schema-adapter-covers-every-attr
  (testing "every canonical attr appears in all three backend schemas"
    (doseq [attr (keys sa/attr-spec)]
      (testing (str attr)
        (is (contains? ds-schema attr) "present in datascript schema")
        (is (contains? dl-schema attr) "present in datalevin schema")
        (is (contains? dh-by-ident attr) "present in datahike schema")))))

(deftest ^:contract schema-adapter-backend-shapes
  (testing "datascript omits :db/valueType; datalevin + datahike carry it"
    (doseq [[attr {:keys [type card]}] sa/attr-spec
            :let [expect-card (if (= card :many)
                                :db.cardinality/many
                                :db.cardinality/one)]]
      (testing (str attr)
        ;; datascript: no value type, cardinality preserved
        (is (not (contains? (get ds-schema attr) :db/valueType))
            "datascript must NOT carry :db/valueType")
        (is (= expect-card (:db/cardinality (get ds-schema attr))))
        ;; datalevin: value type matches the canonical :type
        (is (= type (:db/valueType (get dl-schema attr))))
        (is (= expect-card (:db/cardinality (get dl-schema attr))))
        ;; datahike: vector entry keyed by :db/ident, carries value type
        (is (= type (:db/valueType (get dh-by-ident attr))))
        (is (= expect-card (:db/cardinality (get dh-by-ident attr))))))))

(deftest ^:contract schema-adapter-unique-attrs
  (testing "identity attrs carry the VALID namespaced :db.unique/identity across
            every backend — datascript/datalevin/datahike all reject the bare
            :identity shorthand, which silently defeats upsert/identity (the
            basis of deterministic-edge-id dedup). an earlier bug report"
    (doseq [[attr {:keys [unique?]}] sa/attr-spec
            :when unique?]
      (testing (str attr)
        (is (= :db.unique/identity (:db/unique (get ds-schema attr))) "datascript")
        (is (= :db.unique/identity (:db/unique (get dl-schema attr))) "datalevin")
        (is (= :db.unique/identity (:db/unique (get dh-by-ident attr))) "datahike")))))

;; =============================================================================
;; registry — pure value shaping
;; =============================================================================

(deftest composite-score-weighted-and-bounded
  (testing "all-1.0 components with summing-to-1.0 weights -> 1.0"
    (is (== 1.0 (reg/composite-score {:centrality 1.0 :confidence 1.0 :grounding 1.0}))))
  (testing "all-zero / empty -> 0.0"
    (is (zero? (reg/composite-score {})))
    (is (zero? (reg/composite-score {:centrality 0.0 :confidence 0.0 :grounding 0.0}))))
  (testing "weights sum to exactly 1.0"
    (is (== 1.0 (reduce + (vals reg/composite-score-weights))))))

(deftest edge-rows-normalizes-and-drops-self-loops
  (testing "pull-shaped + bare rows both project; self-loops removed"
    (let [rows (reg/edge-rows [[{:kg-edge/from "a" :kg-edge/to "a"}]   ; self-loop
                               [{:kg-edge/from "a" :kg-edge/to "b"}]   ; pull-wrapped
                               {:kg-edge/from "b" :kg-edge/to "c"}])]  ; bare
      (is (= 2 (count rows)))
      (is (every? map? rows))
      (is (not-any? #(= (:kg-edge/from %) (:kg-edge/to %)) rows))))
  (testing "nil input -> empty vector"
    (is (= [] (reg/edge-rows nil)))))

(deftest bounded-bfs-respects-caps
  (testing "a frontier wider than the cap sets :truncated?"
    (let [wide (fn [_frontier]
                 ;; 300 distinct callers -> exceeds the 256 frontier cap
                 (r/ok {:results (mapv (fn [i] {:kg-edge/from (str "n" i) :kg-edge/to "root"})
                                       (range 300))}))
          res  (reg/bounded-bfs wide "root" 1)]
      (is (r/ok? res))
      (is (true? (get-in res [:ok :truncated?])))
      (is (= 1 (get-in res [:ok :depth])))))
  (testing "an empty frontier terminates cleanly at depth 0, not truncated"
    (let [empty-fn (fn [_] (r/ok {:results []}))
          res      (reg/bounded-bfs empty-fn "root" 3)]
      (is (r/ok? res))
      (is (= [] (get-in res [:ok :reached])))
      (is (false? (get-in res [:ok :truncated?])))))
  (testing "a frontier error short-circuits"
    (is (r/err? (reg/bounded-bfs (fn [_] (r/err :boom {})) "root" 2)))))

(deftest tx-shaping
  (testing "edge->tx / rows->tx scope every row"
    (is (= [{:kg-edge/scope "s" :kg-edge/from "a" :kg-edge/to "b"}]
           (reg/edge->tx {:kg-edge/from "a" :kg-edge/to "b"} "s")))
    (is (= 2 (count (reg/rows->tx [{:kg-edge/from "a"} {:kg-edge/from "b"}] "s"))))
    (is (every? #(= "s" (:kg-edge/scope %))
                (reg/rows->tx [{:kg-edge/from "a"} {:kg-edge/from "b"}] "s"))))
  (testing "build-retract targets the edge by :kg-edge/id"
    (is (= [[:db/retractEntity [:kg-edge/id "e1"]]] (reg/build-retract "e1")))))

(deftest build-spec-is-portable-core-only
  (testing "no spec template references :fulltext"
    (doseq [[id params] [[:callers {:node "n" :rel :depends-on :scopes ["s"]}]
                         [:callees {:node "n" :rel :depends-on :scopes ["s"]}]
                         [:caller-count {:node "n" :scopes ["s"]}]
                         [:edge-by-relation {:rel :implements :scopes ["s"]}]
                         [:grounding {:path "p" :scope "s"}]
                         [:grounding-batch {:paths ["p"] :scope "s"}]
                         [:centrality {:node "n" :metric :synth/betweenness}]
                         [:community {:node "n"}]]]
      (testing (str id)
        (let [{:keys [datalog limit]} (reg/build-spec id params)]
          (is (vector? datalog))
          (is (pos-int? limit))
          (is (not (some #{:fulltext 'fulltext} (flatten datalog)))
              "portable-core templates never use :fulltext"))))))

;; =============================================================================
;; capability gate — DefaultCartoAdapter over a stub inner (LSP)
;; =============================================================================

;; Stub implements ONLY the mandatory planes. The adapter must delegate those
;; and turn every deferred plane into :carto/capability-unsupported.
(defrecord MandatoryOnlyStub []
  repo/ICartoRepositoryRead
  (definition [_ _ _] (r/ok :stub/definition))
  (callers [_ _ _] (r/ok :stub/callers))
  (callers [_ _ _ _] (r/ok :stub/callers))
  (callees [_ _ _] (r/ok :stub/callees))
  (callees [_ _ _ _] (r/ok :stub/callees))
  (implements-of [_ _ _] (r/ok :stub/implements-of))
  (namespace-surface [_ _ _] (r/ok :stub/namespace-surface))
  (impact [_ _ _ _] (r/ok :stub/impact))
  repo/ICartoRepositoryWrite
  (assert-edge! [_ _ _] (r/ok :stub/assert-edge))
  (retract-edge! [_ _ _ _] (r/ok :stub/retract-edge))
  (transact-rows! [_ _ _] (r/ok :stub/transact-rows))
  repo/ICartoRawDatalog
  (-query [_ _] (r/ok :stub/query))
  repo/IGroundingRead
  (grounding [_ _ _] (r/ok :stub/grounding))
  (grounding-batch [_ _ _] (r/ok :stub/grounding-batch))
  repo/IAnalyticRead
  (centrality [_ _ _ _] (r/ok :stub/centrality))
  (community [_ _ _] (r/ok :stub/community)))

(deftest ^:contract adapter-delegates-mandatory-planes
  (let [a (adapter/->DefaultCartoAdapter (->MandatoryOnlyStub))]
    (testing "mandatory planes delegate to inner"
      (is (= (r/ok :stub/definition) (repo/definition a "qn" "s")))
      (is (= (r/ok :stub/callers) (repo/callers a "qn" "s")))
      (is (= (r/ok :stub/query) (repo/-query a {:datalog []})))
      (is (= (r/ok :stub/grounding) (repo/grounding a "p" "s")))
      (is (= (r/ok :stub/centrality) (repo/centrality a "qn" "s" :m))))))

(deftest ^:contract adapter-defers-unsupported-planes
  (let [a (adapter/->DefaultCartoAdapter (->MandatoryOnlyStub))]
    (testing "deferred planes return :carto/capability-unsupported with :cap"
      (doseq [[res cap] [[(repo/locate a "qn" "s") :locate]
                         [(repo/search-similar a "t" 3 {}) :search-similar]
                         [(repo/as-of a {} 0) :as-of]
                         [(repo/impact-recursive a "qn" "s") :impact-recursive]
                         [(repo/neighbors-ranked a "qn" "s" {}) :neighbors-ranked]]]
        (testing (str cap)
          (is (r/err? res))
          (is (= :carto/capability-unsupported (:error res)))
          (is (= cap (:cap res))))))))

;; =============================================================================
;; write guard — destructive retract requires explicit confirm
;; =============================================================================

(deftest retract-requires-i-mean-it
  (let [sr (repo/->slot-repository :carto {})]
    (testing "missing/incorrect confirm -> :carto/unconfirmed-destructive (no store hit)"
      (let [res (repo/retract-edge! sr "e1" "s" :nope)]
        (is (r/err? res))
        (is (= :carto/unconfirmed-destructive (:error res)))
        (is (= "e1" (:edge-id res)))))))

;; =============================================================================
;; analytic plane — :synth/* lives in :default, NOT the carto edge slot
;;. The repo edge slot is :carto (Datalevin),
;; but the precomputed centrality/community plane is keyed by :synth/node-id in
;; the :default slot (Datahike). IAnalyticRead must target :analytic-slot.
;; =============================================================================

(deftest analytic-slot-defaults-to-default
  (testing "edge slot is independent of the analytic (synth) slot"
    (let [sr (repo/->slot-repository :carto {})]
      (is (= :carto (:slot sr)) "edge slot threads through verbatim")
      (is (= :default (:analytic-slot sr))
          ":synth/* plane lives in :default, so analytic-slot defaults there"))
    (testing "explicit :analytic-slot override is honored"
      (is (= :carto (:analytic-slot (repo/->slot-repository :carto {:analytic-slot :carto})))))))

;; Stub locator: resolve any qn to a fixed synth node-id. Lets the analytic
;; reads exercise the slot routing without a live carto qn -> entry-id resolve.
(defrecord FixedLocator [eid]
  loc/ILocator
  (resolve-form-location [_ _qn _scope]
    (r/ok {:file "test.clj" :line 1 :col 1 :form-text "" :entry-id eid})))

(defn- with-memory-slots [f]
  (let [store (mem-slot/create!)]
    (try
      (ports/with-ports (mem-slot/port-map store) (f))
      (finally
        (mem-slot/destroy! store)))))

(deftest analytic-reads-target-default-synth-plane
  (let [node "carto-repo-test/synth-node"]
    (testing "centrality/community read synthetic :synth/* from an isolated :default"
      (with-memory-slots
        (fn []
          (slots/transact! :default
                           [{:synth/node-id node
                             :synth/betweenness 0.42
                             :synth/community-id 7}])
          (let [sr  (repo/->slot-repository :carto {:locator (->FixedLocator node)})
                cen (repo/centrality sr "any/qn" "hive-carto" :synth/betweenness)
                com (repo/community sr "any/qn" "hive-carto")]
            (is (r/ok? cen) (str "centrality: " (pr-str cen)))
            (is (= [0.42] (get-in cen [:ok :results])))
            (is (= :default (get-in cen [:ok :slot])))
            (is (r/ok? com) (str "community: " (pr-str com)))
            (is (= [7] (get-in com [:ok :results])))))))
    (testing "an isolated empty :carto analytic slot has no synth value"
      (with-memory-slots
        (fn []
          (let [sr  (repo/->slot-repository
                     :carto {:locator (->FixedLocator node)
                             :analytic-slot :carto})
                cen (repo/centrality sr "any/qn" "hive-carto" :synth/betweenness)]
            (is (r/ok? cen))
            (is (= [] (get-in cen [:ok :results])))
            (is (= :carto (get-in cen [:ok :slot])))))))))

;; =============================================================================
;; granular adapter — ISnippetRead / ISemanticRead concretion (kanban 6c0029fe)
;; Pure shaping helpers + present-vs-nil delegation (LSP: same Result shape).
;; =============================================================================

(deftest granular-pure-shaping
  (testing "locate-row projects resolve-qn-raw into the canonical locate row"
    (let [row (gran/locate-row {:qn "a.b/f" :entry-id "e1" :entry-ids ["e1" "e2"]
                                :location {:file "f.clj" :line 3 :col 1 :form-text "(defn f [])"}})]
      (is (= "a.b/f" (:qn row)))
      (is (= "e1" (:entry-id row)))
      (is (= ["e1" "e2"] (:entry-ids row)))
      (is (= "f.clj" (:file row)))
      (is (= "(defn f [])" (:form-text row))))
    (is (nil? (gran/locate-row nil)) "nil resolution -> nil"))
  (testing "snippet-row parses qn/ns/form/vis/file/line tags + content"
    (let [row (gran/snippet-row {:id "x1" :content "(defn f [])"
                                 :tags ["carto" "ns:a.b" "form:defn" "vis:public"
                                        "qn:a.b/f" "file:/p/a/b.clj" "line:42"]
                                 :project-id "p"})]
      (is (= "x1" (:entry-id row)))
      (is (= "a.b/f" (:qn row)))
      (is (= "a.b" (:ns row)))
      (is (= "defn" (:form-type row)))
      (is (= "public" (:visibility row)))
      (is (= "/p/a/b.clj" (:file row)))
      (is (= 42 (:line row)))
      (is (= "(defn f [])" (:content row))))
    (is (nil? (gran/snippet-row nil))))
  (testing "normalize-semantic flattens the {:results} envelope AND bare seqs;
            distance->score, opaque rows degrade without throwing"
    (let [env (gran/normalize-semantic {:success? true
                                        :results [{:id "i1" :distance 0.25 :_qname "a/b" :content "c"}]})]
      (is (= "i1" (:entry-id (first env))))
      (is (== 0.75 (:score (first env))) "1.0 - distance")
      (is (= "a/b" (:qn (first env)))))
    (is (= [{:entry-id "i2" :score 0.9 :qn nil :content nil}]
           (gran/normalize-semantic [{:id "i2" :score 0.9}])))
    (is (= [] (gran/normalize-semantic nil)) "nil/unknown -> empty")))

;; Stub granular: deterministic ISnippetRead + ISemanticRead, no live backend.
(defrecord StubGranular []
  repo/ISnippetRead
  (locate [_ qn _] (r/ok {:qn qn :entry-id "stub-eid"}))
  (namespace-snippets [_ n _] (r/ok [{:entry-id "ns-eid" :ns n :qn (str n "/f") :content "(defn f [])"}]))
  (form-content [_ eid] (r/ok {:entry-id eid :content "(defn stub [])" :qn "stub/qn"}))
  repo/ISemanticRead
  (search-similar [_ _ k _] (r/ok (vec (repeat (or k 1) {:entry-id "sim-eid" :score 0.5}))))
  (similar-to-form [_ eid _] (r/ok [{:entry-id (str "near-" eid) :score 0.42}])))

(deftest definition-delegates-content-to-granular-when-present
  (testing "definition embeds granular form-content; nil-granular degrades to the
            :carto/capability-unsupported content marker — SAME Result shape"
    (let [loc-stub (->FixedLocator "stub-eid")
          ;; present: SlotRepository carrying a StubGranular
          sr-g  (repo/->slot-repository :carto {:locator loc-stub :granular (->StubGranular)})
          ;; degraded: explicit nil granular
          sr-n  (repo/->slot-repository :carto {:locator loc-stub :granular nil})
          ;; grounding/caller-count run against an empty-but-available slot
          empty-slot (fn [spec] {:success true :results [] :result-count 0
                                 :truncated false :slot (:slot spec)})]
      ;; both run definition; grounding/caller-count hit the (empty) :carto slot
      ;; but definition still assembles a row regardless.
      (with-redefs [dl/run empty-slot]
        (let [res-g (repo/definition sr-g "any/qn" "hive-mcp")
              res-n (repo/definition sr-n "any/qn" "hive-mcp")]
          (is (r/ok? res-g) (str "present: " (pr-str res-g)))
          (is (r/ok? res-n) (str "nil: " (pr-str res-n)))
          ;; identical envelope shape: vector of one definition row with :content
          (is (vector? (:ok res-g)))
          (is (vector? (:ok res-n)))
          (is (= 1 (count (:ok res-g))))
          (is (= 1 (count (:ok res-n))))
          (is (contains? (first (:ok res-g)) :content))
          (is (contains? (first (:ok res-n)) :content))
          ;; present: real granular content
          (is (= "(defn stub [])" (-> res-g :ok first :content :content)))
          (is (= "stub/qn" (-> res-g :ok first :content :qn)))
          ;; nil: degraded marker (no throw, capability-unsupported reason)
          (is (= :carto/capability-unsupported (-> res-n :ok first :content :degraded))))))))

(deftest namespace-surface-delegates-to-granular-or-degrades
  (testing "present granular -> namespace-snippets rows; nil -> capability-unsupported"
    (let [sr-g (repo/->slot-repository :carto {:granular (->StubGranular)})
          sr-n (repo/->slot-repository :carto {:granular nil})]
      (let [res (repo/namespace-surface sr-g "a.b" "hive-mcp")]
        (is (r/ok? res))
        (is (= "a.b" (-> res :ok first :ns)))
        (is (= "a.b/f" (-> res :ok first :qn))))
      (let [res (repo/namespace-surface sr-n "a.b" "hive-mcp")]
        (is (r/err? res))
        (is (= :carto/capability-unsupported (:error res)))
        (is (= :namespace-surface (:cap res)))))))

(deftest adapter-wires-default-granular-and-honors-explicit-nil
  (testing "make-repository defaults :granular to the live adapter; explicit nil degrades"
    ;; default: granular present -> namespace-surface is NOT capability-unsupported
    ;; (it delegates; may err on a cold store, but with a different error key).
    (let [rp-default (adapter/make-repository :carto {:locator (->FixedLocator "x")})
          rp-nil     (adapter/make-repository :carto {:locator (->FixedLocator "x") :granular nil})]
      ;; the granular plane is injected into SlotRepository's :granular field
      ;; (NOT implemented by SlotRepository itself); definition/namespace-surface
      ;; delegate to it. Default wires a live KgSnippetSemanticAdapter.
      (is (satisfies? repo/ISnippetRead (:granular (:inner rp-default)))
          "default-injected granular satisfies ISnippetRead")
      (is (some? (:granular (:inner rp-default))) "default wires a live granular")
      (is (nil? (:granular (:inner rp-nil))) "explicit nil forces degraded")
      ;; nil path: namespace-surface degrades to capability-unsupported
      (let [res (repo/namespace-surface rp-nil "a.b" "hive-mcp")]
        (is (r/err? res))
        (is (= :carto/capability-unsupported (:error res)))))))

(deftest granular-degrades-gracefully-without-backend
  (testing "the live granular adapter never throws when called directly; absent
            backend or cold store yields a typed err, present store yields ok"
    (let [g     (gran/->granular)
          store (reify mem/IMemoryStore
                  (get-entry [_ _id] nil)
                  (query-entries [_ _opts] []))]
      ;; no :memory/store port -> typed err, never a throw
      (ports/with-ports {}
        (let [res (repo/form-content g "nonexistent-entry-id-xyz")]
          (is (r/err? res) (str "form-content without a store: " (pr-str res)))
          (is (= :carto/granular-failed (:error res))))
        (let [res (repo/namespace-snippets g "no.such.namespace.zzz" "hive-mcp")]
          (is (r/err? res) (str "namespace-snippets without a store: " (pr-str res)))
          (is (= :carto/granular-failed (:error res)))))
      ;; store present but cold
      (ports/with-ports {:memory/store (fn [_slot] store)}
        ;; form-content for a bogus id: ok (missing? marker)
        (let [res (repo/form-content g "nonexistent-entry-id-xyz")]
          (is (r/ok? res) (str "form-content degrades to ok marker: " (pr-str res)))
          (when (r/ok? res)
            (is (or (:missing? (:ok res)) (string? (:entry-id (:ok res)))))))
        ;; namespace-snippets for a ns with no snippets: ok empty vec
        (let [res (repo/namespace-snippets g "no.such.namespace.zzz" "hive-mcp")]
          (is (r/ok? res))
          (is (vector? (:ok res))))))))

;; =============================================================================
;; trifecta — composite-score (mutation-killed pure invariant)
;; =============================================================================

(def ^:private gen-unit (gen/double* {:min 0.0 :max 1.0 :infinite? false :NaN? false}))

(deftrifecta composite-score-trifecta
  reg/composite-score
  {:gen   (gen/fmap (fn [[a b c]] {:centrality a :confidence b :grounding c})
                    (gen/tuple gen-unit gen-unit gen-unit))
   :pred  (fn [v] (and (number? v) (<= 0.0 v 1.0)))
   :num-tests 100
   :mutations [["always-1"   (fn [_] 1.0)]
               ["over-1"     (fn [_] 2.0)]
               ["negative"   (fn [_] -1.0)]]
   :assert (fn []
             ;; convex combination of [0,1] components stays in [0,1]
             (is (<= 0.0 (reg/composite-score {:centrality 1.0 :confidence 1.0 :grounding 1.0}) 1.0))
             (is (zero? (reg/composite-score {}))))})

;; =============================================================================
;; isolated repository integration — synthetic :carto slot
;; =============================================================================

(deftest slot-repository-structural-reads
  (with-memory-slots
    (fn []
      (cis/seed-edges!
       [(cis/edge "edge-caller" "caller-id" "target-id" :depends-on "hive-carto")
        (cis/edge "edge-parent" "parent-id" "caller-id" :depends-on "hive-carto")])
      (testing "callers/definition/impact against fixture-owned :carto data"
        (let [qn "fixture.target/f"
              sc "hive-carto"
              rp (adapter/make-repository
                  :carto {:locator (->FixedLocator "target-id")})]
          (let [res (repo/callers rp qn sc)]
            (is (r/ok? res) (str "callers: " (pr-str res)))
            (is (= [:depends-on] (mapv :relation (:ok res)))))
          (let [res (repo/definition rp qn sc)]
            (is (r/ok? res) (str "definition: " (pr-str res)))
            (is (= qn (-> res :ok first :qn)))
            (is (= "test.clj" (-> res :ok first :file))))
          (let [res (repo/impact rp qn sc 2)]
            (is (r/ok? res) (str "impact: " (pr-str res)))
            (is (contains? (:ok res) :reached))
            (is (contains? (:ok res) :truncated?))))))))

(comment
  (clojure.test/run-tests 'hive-carto.cartography.repository-test))
