;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.repository-contract-test
  "Generative tri-backend CONTRACT test for the carto Repository (CARTO-REPO P4,
   an earlier bug report).

   Asserts that ANY ICartoRepository impl satisfies the protocol-family contract
   uniformly, across the three backend store types (datascript / datahike /
   datalevin) and across stub impls:

     P1 mandatory-result-shaped : every mandatory-plane verb (read/write/raw/
                                  grounding/analytic) returns a hive-dsl Result
                                  value for EVERY impl — never throws, never a
                                  bare non-Result.
     P2 optin-unsupported-or-ok : every opt-in capability verb returns either OK
                                  or :carto/capability-unsupported — never throws
                                  and never leaks a foreign error type.
     P3 analytic-separation     : the edge `slot` is independent of the
                                  `analytic-slot` for every constructed repo
                                  (defaults to :default; override honored).
     P4 cross-backend-equality  : writing identical generated edges into
                                  datascript + datalevin yields equal decoded
                                  read-back results (portable-subset agreement).

   Backends:
     * datascript — fresh in-mem store (cheap; full write+read).
     * datalevin  — fresh tmp-dir store (full write+read).
     * datahike   — the live :default slot (a DatahikeStore); READ-ONLY contract
                    probe so the shared store is never polluted. In-mem datahike
                    is not spun up per-test (its mem backend needs DB norms
                    registered — uncheap; the brief says use in-mem where cheap).

   Run from nREPL:
     (clojure.test/run-tests 'hive-carto.cartography.repository-contract-test)"
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-dsl.result :as r]
            [hive-carto.cartography.locator :as loc]
            [hive-carto.cartography.repository :as repo]
            [hive-carto.cartography.repository.adapter :as adapter]
            [hive-carto.cartography.repository.registry :as reg]
            [hive-carto.cartography.test-support.carto-isolation :as ciso]))

;; =============================================================================
;; Result-shape predicate (the mandatory-plane contract)
;; =============================================================================

(defn result-shaped?
  "True iff `x` is a hive-dsl Result (ok OR err). The mandatory-plane contract:
   every verb returns one of these, never a bare value, never a throw."
  [x]
  (and (map? x) (or (r/ok? x) (r/err? x))))

;; =============================================================================
;; Generators — qns / edges / scopes
;; =============================================================================

(def gen-ns-seg (gen/such-that seq gen/string-alphanumeric))

(def gen-qn
  "ns/name qualified names. Always a string with a single slash."
  (gen/fmap (fn [[segs nm]] (str (str/join "." segs) "/" nm))
            (gen/tuple (gen/vector gen-ns-seg 1 3) gen-ns-seg)))

(def gen-scope
  "Valid carto scopes (project-id form)."
  (gen/elements ["hive-mcp" "hive-knowledge" "hive-dsl"]))

(def gen-relation
  (gen/elements [:depends-on :implements :calls]))

(def gen-edge
  "A minimal valid :kg-edge/* map with a unique id."
  (gen/fmap (fn [[from to rel conf]]
              {:kg-edge/id (str (java.util.UUID/randomUUID))
               :kg-edge/from from
               :kg-edge/to to
               :kg-edge/relation rel
               :kg-edge/confidence conf})
            (gen/tuple gen-ns-seg gen-ns-seg gen-relation
                       (gen/double* {:min 0.0 :max 1.0 :infinite? false :NaN? false}))))

;; =============================================================================
;; Subjects under test — stub impls + live SlotRepository-over-backend
;; =============================================================================

;; mandatory-only: every opt-in plane must surface as capability-unsupported.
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

;; full-stub: every plane (including opt-in) implemented -> always ok.
(defrecord FullStub []
  repo/ICartoRepositoryRead
  (definition [_ _ _] (r/ok :full/definition))
  (callers [_ _ _] (r/ok :full/callers))
  (callers [_ _ _ _] (r/ok :full/callers))
  (callees [_ _ _] (r/ok :full/callees))
  (callees [_ _ _ _] (r/ok :full/callees))
  (implements-of [_ _ _] (r/ok :full/implements-of))
  (namespace-surface [_ _ _] (r/ok :full/namespace-surface))
  (impact [_ _ _ _] (r/ok :full/impact))
  repo/ICartoRepositoryWrite
  (assert-edge! [_ _ _] (r/ok :full/assert-edge))
  (retract-edge! [_ _ _ _] (r/ok :full/retract-edge))
  (transact-rows! [_ _ _] (r/ok :full/transact-rows))
  repo/ICartoRawDatalog
  (-query [_ _] (r/ok :full/query))
  repo/IGroundingRead
  (grounding [_ _ _] (r/ok :full/grounding))
  (grounding-batch [_ _ _] (r/ok :full/grounding-batch))
  repo/IAnalyticRead
  (centrality [_ _ _ _] (r/ok :full/centrality))
  (community [_ _ _] (r/ok :full/community))
  repo/ISnippetRead
  (locate [_ _ _] (r/ok :full/locate))
  (namespace-snippets [_ _ _] (r/ok :full/namespace-snippets))
  (form-content [_ _] (r/ok :full/form-content))
  repo/ISemanticRead
  (search-similar [_ _ _ _] (r/ok :full/search-similar))
  (similar-to-form [_ _ _] (r/ok :full/similar-to-form))
  repo/ITemporalCartoRead
  (as-of [_ _ _] (r/ok :full/as-of))
  (history [_ _] (r/ok :full/history))
  repo/IRecursiveTraversal
  (impact-recursive [_ _ _] (r/ok :full/impact-recursive))
  repo/IComposedRead
  (neighbors-ranked [_ _ _ _] (r/ok :full/neighbors-ranked))
  (concept-search [_ _ _ _] (r/ok :full/concept-search)))

;; Fixed locator so SlotRepository structural reads resolve without a live qn
;; resolution (the contract is about Result shape + never-throw, not hydration).
(defrecord FixedLocator [eid]
  loc/ILocator
  (resolve-form-location [_ _qn _scope]
    (r/ok {:file "c.clj" :line 1 :col 1 :form-text "" :entry-id eid})))

(defn- try-resolve* [sym] (try (requiring-resolve sym) (catch Throwable _ nil)))

(defn backends-available?
  "True when every store this contract compares is on the classpath. False
   means the comparison cannot be made at all — the properties SKIP rather
   than error, so one absent host does not redden or abort the run."
  []
  (every? some? (map try-resolve*
                     ['hive-mcp.knowledge-graph.store.datascript/create-store
                      'hive-datalevin.kg.store/create-store
                      'hive-mcp.knowledge-graph.schema/full-schema])))

(defn- mk-backend-stores
  "Construct the three backend stores once. datahike = live :default slot
   (read-only). Returns {:datascript store :datalevin store :datahike :default},
   or nil when a backend is absent.
   The datalevin store is schemaless unless the host injects :base-schema."
  []
  (when (backends-available?)
    (let [dss (try-resolve* 'hive-mcp.knowledge-graph.store.datascript/create-store)
          dls (try-resolve* 'hive-datalevin.kg.store/create-store)
          sch (try-resolve* 'hive-mcp.knowledge-graph.schema/full-schema)
          tmp (str (System/getProperty "java.io.tmpdir") "/carto-contract-dl-" (System/nanoTime))]
      {:datascript (dss)
       :datalevin  (dls {:db-path tmp :base-schema (sch)})
       :datahike   :default})))

(defonce ^:private skip-announced (atom #{}))

(defn- skip!
  "Announce (once per label) that a tri-backend property could not run, and
   return true so the property passes vacuously instead of erroring."
  [label]
  (when-not (contains? @skip-announced label)
    (swap! skip-announced conj label)
    (println (str "SKIP [repository-contract] " label
                  " — not every backend store is on this classpath, so the "
                  "cross-backend comparison did NOT run.")))
  true)

(defn- with-backend
  "Run (f repo) with `backend-key` bound to its store under the :contract-test
   slot (datahike uses the live :default slot read-only). `granular` is the
   injection (nil -> degraded). Always returns (f repo)."
  [stores backend-key {:keys [] :as opts} f]
  (let [ov-var (requiring-resolve 'hive-mcp.knowledge-graph.slots/*slot-overrides*)
        store  (get stores backend-key)]
    (if (= backend-key :datahike)
      ;; live :default slot — read-only, no override needed.
      (f (adapter/make-repository :default (merge {:granular nil :locator (->FixedLocator "eid")} opts)))
      (with-bindings {ov-var (assoc (deref ov-var) :contract-test store)}
        (f (adapter/make-repository :contract-test
                                    (merge {:granular nil :locator (->FixedLocator "eid")} opts)))))))

;; =============================================================================
;; P1 — mandatory planes are Result-shaped for EVERY impl (never throw)
;; =============================================================================

(defn- exercise-mandatory
  "Call every mandatory-plane verb on `rp` and return a seq of [label value]
   pairs. Catches throws as [:label/throw <ex>] so the property can assert
   no-throw uniformly."
  [rp qn scope]
  (letfn [(call [label thunk]
            (try [label (thunk)]
                 (catch Throwable t [label (ex-info "THREW" {:label label :ex t})])))]
    [(call :definition    #(repo/definition rp qn scope))
     (call :callers       #(repo/callers rp qn scope))
     (call :callers-rel   #(repo/callers rp qn scope :depends-on))
     (call :callees       #(repo/callees rp qn scope))
     (call :implements-of #(repo/implements-of rp qn scope))
     (call :impact        #(repo/impact rp qn scope 1))
     (call :raw-datalog   #(repo/-query rp {:datalog '[:find ?e :where [?e :kg-edge/from _]] :limit 1}))
     (call :grounding     #(repo/grounding rp "/p/f.clj" scope))
     (call :centrality    #(repo/centrality rp qn scope :synth/betweenness))
     (call :community     #(repo/community rp qn scope))]))

(defspec mandatory-planes-result-shaped-all-backends 40
  (prop/for-all [qn gen-qn scope gen-scope]
    (if-let [stores (mk-backend-stores)]
      (every?
       (fn [backend]
         (with-backend stores backend {}
           (fn [rp]
             (every? (fn [[_label v]] (result-shaped? v))
                     (exercise-mandatory rp qn scope)))))
       [:datascript :datalevin :datahike])
      (skip! "mandatory-planes-result-shaped-all-backends"))))

;; =============================================================================
;; P2 — opt-in capability planes: OK or :carto/capability-unsupported, no throw
;; =============================================================================

(defn- exercise-optin
  "Call every opt-in capability verb on `rp`. Returns seq of [label value]."
  [rp qn scope]
  (letfn [(call [label thunk]
            (try [label (thunk)]
                 (catch Throwable t [label (ex-info "THREW" {:label label :ex t})])))]
    [(call :locate           #(repo/locate rp qn scope))
     (call :namespace-snip   #(repo/namespace-snippets rp "a.b" scope))
     (call :form-content     #(repo/form-content rp "eid"))
     (call :search-similar   #(repo/search-similar rp "txt" 3 {}))
     (call :similar-to-form  #(repo/similar-to-form rp "eid" 3))
     (call :as-of            #(repo/as-of rp {} 0))
     (call :history          #(repo/history rp "eid"))
     (call :impact-recursive #(repo/impact-recursive rp qn scope))
     (call :neighbors-ranked #(repo/neighbors-ranked rp qn scope {}))
     (call :concept-search   #(repo/concept-search rp "txt" scope {}))]))

(defn- optin-ok-or-unsupported?
  "Contract for an opt-in verb result: ok, OR an err whose type is
   :carto/capability-unsupported (or the granular's typed degrade). Never a
   bare value, never an ExceptionInfo with :ex (= a caught throw)."
  [v]
  (cond
    (and (map? v) (:ex v)) false                       ; caught throw
    (r/ok? v) true
    (r/err? v) (contains? #{:carto/capability-unsupported
                            :carto/granular-unavailable
                            :carto/granular-failed
                            :carto/qn-unresolved}
                          (:error v))
    :else false))

(defspec optin-planes-unsupported-or-ok-all-backends 40
  (prop/for-all [qn gen-qn scope gen-scope]
    (if-let [stores (mk-backend-stores)]
      (every?
       (fn [backend]
         (with-backend stores backend {:granular nil}
           (fn [rp]
             (every? (fn [[_label v]] (optin-ok-or-unsupported? v))
                     (exercise-optin rp qn scope)))))
       [:datascript :datalevin :datahike])
      (skip! "optin-planes-unsupported-or-ok-all-backends"))))

;; stub-adapter coverage of the SAME two properties (LSP: DefaultCartoAdapter
;; over MandatoryOnlyStub defers; over FullStub everything is ok).
(deftest stub-adapters-honor-mandatory-and-optin-contract
  (let [mand (adapter/->DefaultCartoAdapter (->MandatoryOnlyStub))
        full (adapter/->DefaultCartoAdapter (->FullStub))]
    (testing "MandatoryOnlyStub: mandatory ok, opt-in capability-unsupported"
      (doseq [[_l v] (exercise-mandatory mand "a/b" "hive-mcp")]
        (is (result-shaped? v)))
      (doseq [[_l v] (exercise-optin mand "a/b" "hive-mcp")]
        (is (optin-ok-or-unsupported? v))
        (is (r/err? v) "mandatory-only stub defers every opt-in plane")))
    (testing "FullStub: every plane (incl. opt-in) returns ok"
      (doseq [[_l v] (exercise-mandatory full "a/b" "hive-mcp")]
        (is (r/ok? v)))
      (doseq [[_l v] (exercise-optin full "a/b" "hive-mcp")]
        (is (r/ok? v))))))

;; =============================================================================
;; P3 — analytic-slot separation holds for every constructed repo
;; =============================================================================

(defspec analytic-slot-separation-invariant 50
  (prop/for-all [edge-slot (gen/elements [:carto :contract-test :default])
                 a-slot     (gen/one-of [(gen/return nil)
                                         (gen/elements [:default :carto :synth])])]
    (let [opts (cond-> {} a-slot (assoc :analytic-slot a-slot))
          sr   (repo/->slot-repository edge-slot opts)]
      (and (= edge-slot (:slot sr))                       ; edge slot verbatim
           (= (or a-slot :default) (:analytic-slot sr))   ; analytic defaults :default
           ;; independence: setting one never silently mutates the other
           (or (nil? a-slot) (= a-slot (:analytic-slot sr)))))))

;; =============================================================================
;; P4 — cross-backend value equality (datascript == datalevin read-back)
;; The kanban's portable-subset agreement: identical edges -> equal decoded
;; results across the two write-capable backends.
;; =============================================================================

(defspec cross-backend-readback-equal 25
  (prop/for-all [edges (gen/vector gen-edge 1 6)]
    (if-let [stores (mk-backend-stores)]
      (let [ov-var (try-resolve* 'hive-mcp.knowledge-graph.slots/*slot-overrides*)
            tx!    (try-resolve* 'hive-mcp.knowledge-graph.slots/transact!)
            read-back
            (fn [_backend store]
              (with-bindings {ov-var (assoc (deref ov-var) :contract-test store)}
                (tx! :contract-test (vec edges))
                (let [rp (adapter/make-repository :contract-test {:granular nil})
                      q  (repo/-query rp {:datalog '[:find ?f ?t ?r
                                                     :where [?e :kg-edge/from ?f]
                                                            [?e :kg-edge/to ?t]
                                                            [?e :kg-edge/relation ?r]]
                                          :limit 1000})]
                  (when (r/ok? q)
                    (set (get-in q [:ok :results]))))))
            ds-res (read-back :datascript (:datascript stores))
            dl-res (read-back :datalevin (:datalevin stores))]
        (and (set? ds-res) (set? dl-res) (= ds-res dl-res)))
      (skip! "cross-backend-readback-equal"))))

;; =============================================================================
;; P4b — non-portable builtin / non-allowlisted call REJECTION
;; The read-only gate must REJECT any spec outside the portable-core allowlist
;; (fulltext, arbitrary fn calls) as a typed err — never silently run it.
;; =============================================================================

(deftest non-portable-builtins-rejected-all-backends
  (testing "fulltext + non-allowlisted calls are rejected (err) on every backend"
    (when-let [stores (or (mk-backend-stores)
                          (do (skip! "non-portable-builtins-rejected-all-backends") nil))]
      (doseq [backend [:datascript :datalevin :datahike]]
        (with-backend stores backend {}
          (fn [rp]
            (is (r/err? (repo/-query rp {:datalog '[:find ?e :where [(fulltext $ :kg-edge/to "x") [[?e]]]]
                                         :limit 5}))
                (str (name backend) ": fulltext rejected"))
            (is (r/err? (repo/-query rp {:datalog '[:find ?e :where [?e :kg-edge/from "n"]
                                                    [(clojure.core/slurp "/x")]]
                                         :limit 5}))
                (str (name backend) ": non-allowlisted call rejected"))))))))

;; =============================================================================
;; P4c — per-registry-query-id cross-backend equality
;; Identical edge fixtures into datascript + datalevin; every portable registry
;; query-id decodes to the SAME result set across both write-capable backends.
;; =============================================================================

(def ^:private fixture-edges
  [{:kg-edge/id "x1" :kg-edge/from "A" :kg-edge/to "B" :kg-edge/relation :depends-on :kg-edge/confidence 1.0 :kg-edge/scope "s"}
   {:kg-edge/id "x2" :kg-edge/from "B" :kg-edge/to "C" :kg-edge/relation :depends-on :kg-edge/confidence 1.0 :kg-edge/scope "s"}
   {:kg-edge/id "x3" :kg-edge/from "A" :kg-edge/to "C" :kg-edge/relation :implements  :kg-edge/confidence 0.9 :kg-edge/scope "s"}])

(def ^:private query-specs
  {:callers          (reg/build-spec :callers          {:node "C" :rel :depends-on :scopes ["s"]})
   :callees          (reg/build-spec :callees          {:node "A" :rel :depends-on :scopes ["s"]})
   :edge-by-relation (reg/build-spec :edge-by-relation {:rel :implements :scopes ["s"]})})

(deftest registry-query-ids-equal-across-backends
  (testing "every portable registry query-id decodes equal across datascript + datalevin"
    (when (or (backends-available?)
              (do (skip! "registry-query-ids-equal-across-backends") false))
     (let [ov-var (try-resolve* 'hive-mcp.knowledge-graph.slots/*slot-overrides*)
          tx!    (try-resolve* 'hive-mcp.knowledge-graph.slots/transact!)
          sch    (try-resolve* 'hive-mcp.knowledge-graph.schema/full-schema)
          dss    ((try-resolve* 'hive-mcp.knowledge-graph.store.datascript/create-store))
          dls    ((try-resolve* 'hive-datalevin.kg.store/create-store)
                  {:db-path (str (System/getProperty "java.io.tmpdir") "/carto-qid-" (System/nanoTime))
                   :base-schema (sch)})
          load!  (fn [store slot]
                   (with-bindings {ov-var (assoc (deref ov-var) slot store)}
                     (tx! slot fixture-edges)))
          read-q (fn [store slot spec]
                   (with-bindings {ov-var (assoc (deref ov-var) slot store)}
                     (let [res (repo/-query (adapter/make-repository slot {:granular nil}) spec)]
                       (when (r/ok? res) (set (get-in res [:ok :results]))))))]
      (load! dss :qid-ds)
      (load! dls :qid-dl)
      (doseq [[qid spec] query-specs]
        (let [ds (read-q dss :qid-ds spec)
              dl (read-q dls :qid-dl spec)]
          (is (some? ds) (str (name qid) ": datascript query succeeded"))
          (is (= ds dl)  (str (name qid) ": datascript == datalevin decoded set"))))))))

(comment
  (clojure.test/run-tests 'hive-carto.cartography.repository-contract-test))
