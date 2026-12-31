;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.scan-state-persist-trifecta-test
  "RED→GREEN tests for carto scan-state JVM persistence.

   Motivation: the in-memory `scan-state` atom in handlers.core was
   wiped on JVM restart. Catchup's `last-scan-ts` came back nil even
   minutes after a successful scan. This test pins the contract for
   the persist+hydrate cycle through carto-facade.

   Model: one carto snippet per project-id, tagged
     [\"carto\" \"scan-state\" (str \"pid:\" project-id)]
   :content  (pr-str state-map) – :status, :started-at, :finished-at,
             :result/:error are all EDN-readable.
   :duration \"long\" so it survives JVM restarts.

   Upsert: query existing entries by tags, delete-all, then add. Same
   pattern as perfile-hash-trifecta — single-key upsert via delete+add.

   Hydration: `scan-state-snapshot` checks the in-memory atom first;
   on miss, reads the persisted snippet via carto-facade, EDN-parses,
   swaps it into the atom slot, then returns it.

   No real backend — the tests drive an in-memory stub that mirrors the
   carto-facade query-by-tags / add / delete surface."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [clojure.edn]))

;; =============================================================================
;; Lazy var refs — RED phase compiles even before the SUT vars exist
;; =============================================================================

(defn- persist-state!*
  "Testable form: (fn [stub project-id state-map] -> result-map).
   Stub shape: {:query (fn [opts] entries) :add! (fn [entry] id)
                :delete! (fn [id] nil)}."
  [& args]
  (apply (requiring-resolve
           'hive-carto.cartography.handlers.core/persist-state!*)
         args))

(defn- hydrate-state!*
  "Testable form: (fn [stub project-id] -> state-map | nil).
   Reads persisted entry via stub :query, EDN-parses :content,
   swaps into the live atom, returns the hydrated map."
  [& args]
  (apply (requiring-resolve
           'hive-carto.cartography.handlers.core/hydrate-state!*)
         args))

(defn- scan-state-deref
  "Dereferenced scan-state atom value (the {project-id -> state-map} map)."
  []
  @@(requiring-resolve
      'hive-carto.cartography.handlers.core/scan-state))

(defn- reset-scan-state!
  "Wipe the scan-state atom. Simulates a JVM restart for hydration tests."
  []
  (reset! @(requiring-resolve
             'hive-carto.cartography.handlers.core/scan-state)
          {}))

;; =============================================================================
;; In-memory store stub mirroring carto-facade surface
;; =============================================================================

(defn- make-stub
  "In-memory store backing the persist/hydrate seam.
   :query (fn [opts]) — opts ≈ {:tags [...] :project-id pid}.
     Returns entries whose tags ⊇ opts :tags AND :project-id matches.
   :add! (fn [entry])  — assigns id, conjoins entry, returns id.
   :delete! (fn [id])  — removes entry by id, returns nil."
  []
  (let [state (atom {:entries [] :next 0})]
    {:state   state
     :query   (fn [{:keys [tags project-id]}]
                (filterv
                  (fn [e]
                    (and (every? (set (:tags e)) tags)
                         (or (nil? project-id)
                             (= project-id (:project-id e)))))
                  (:entries @state)))
     :add!    (fn [entry]
                (let [id (str "id-" (:next @state))]
                  (swap! state
                         #(-> %
                              (update :next inc)
                              (update :entries conj
                                      (assoc entry :id id))))
                  id))
     :delete! (fn [id]
                (swap! state update :entries
                       (fn [es] (filterv #(not= id (:id %)) es)))
                nil)}))

(defn- entries-for
  "All persisted scan-state entries for project-id (filtering by tags)."
  [stub project-id]
  ((:query stub) {:tags ["carto" "scan-state" (str "pid:" project-id)]
                  :project-id project-id}))

;; =============================================================================
;; Fresh per-test atom isolation
;; =============================================================================

(use-fixtures :each
  (fn [f]
    (reset-scan-state!)
    (try (f) (finally (reset-scan-state!)))))

;; =============================================================================
;; (a) Persist on write — single transition writes one entry
;; =============================================================================

(deftest persists-on-write
  (testing "persist-state!* writes one entry per project-id with EDN content"
    (let [stub  (make-stub)
          state {:status :running :started-at 100}]
      (persist-state!* stub "hive-mcp" state)
      (let [es (entries-for stub "hive-mcp")]
        (is (= 1 (count es))
            "exactly one persisted entry per project-id")
        (let [e (first es)]
          (is (= "snippet" (:type e)))
          (is (= "long" (:duration e)))
          (is (contains? (set (:tags e)) "carto"))
          (is (contains? (set (:tags e)) "scan-state"))
          (is (contains? (set (:tags e)) "pid:hive-mcp"))
          (is (= state (clojure.edn/read-string (:content e)))
              "content round-trips state-map via pr-str/edn"))))))

;; =============================================================================
;; (b) Upsert — repeat persist replaces, never duplicates
;; =============================================================================

(deftest upsert-replaces-old-entry
  (testing "second persist deletes prior entry and writes the new one"
    (let [stub (make-stub)]
      (persist-state!* stub "hive-mcp" {:status :running :started-at 100})
      (persist-state!* stub "hive-mcp"
                       {:status      :done
                        :started-at  100
                        :finished-at 200
                        :result      {:snippets 42 :files 3 :edges 5}})
      (let [es (entries-for stub "hive-mcp")]
        (is (= 1 (count es))
            "still exactly one entry — old one was deleted, not duplicated")
        (let [content (clojure.edn/read-string (:content (first es)))]
          (is (= :done (:status content)))
          (is (= 42 (get-in content [:result :snippets]))))))))

(deftest upsert-isolated-per-project
  (testing "persisting one project does not touch other projects' entries"
    (let [stub (make-stub)]
      (persist-state!* stub "hive-mcp"        {:status :done :result {:files 1}})
      (persist-state!* stub "hive-knowledge"  {:status :done :result {:files 2}})
      (persist-state!* stub "hive-mcp"        {:status :done :result {:files 99}})
      (is (= 1 (count (entries-for stub "hive-mcp"))))
      (is (= 1 (count (entries-for stub "hive-knowledge"))))
      (is (= 99 (-> (entries-for stub "hive-mcp")
                    first :content clojure.edn/read-string
                    :result :files)))
      (is (= 2  (-> (entries-for stub "hive-knowledge")
                    first :content clojure.edn/read-string
                    :result :files))))))

;; =============================================================================
;; (c) Hydrate — read populates atom on first access after restart
;; =============================================================================

(deftest hydrates-from-store-when-atom-empty
  (testing "hydrate-state!* reads persisted entry into the atom slot"
    (let [stub  (make-stub)
          state {:status :done :started-at 100 :finished-at 200
                 :result {:snippets 7 :files 1 :edges 0}}]
      (persist-state!* stub "hive-mcp" state)
      (reset-scan-state!)
      (is (nil? (get (scan-state-deref) "hive-mcp"))
          "precondition: atom is empty (simulated JVM restart)")
      (let [hydrated (hydrate-state!* stub "hive-mcp")]
        (is (= state hydrated)
            "hydrate returns the persisted state-map")
        (is (= state (get (scan-state-deref) "hive-mcp"))
            "hydrate populates the live atom for subsequent reads")))))

(deftest hydrate-prefers-live-when-newer
  (testing "hydrate reads the store for live-vs-persisted coherence and returns the newer in-memory state"
    (let [stub      (make-stub)
          calls     (atom 0)
          query-fn  (:query stub)
          spy-stub  (assoc stub :query (fn [opts]
                                         (swap! calls inc)
                                         (query-fn opts)))]
      (persist-state!* stub "hive-mcp" {:status :running :started-at 100})
      (reset-scan-state!)
      (swap! @(requiring-resolve
                'hive-carto.cartography.handlers.core/scan-state)
             assoc "hive-mcp" {:status :running :started-at 999})
      (let [out (hydrate-state!* spy-stub "hive-mcp")]
        (is (= 999 (:started-at out))
            "in-memory state wins when it is newer than the persisted row")
        (is (= 1 @calls)
            "store is queried once to compare live against persisted")
        (is (nil? (:coherence-warning out))
            "no coherence warning when live and persisted statuses agree")))))

(deftest hydrate-returns-nil-when-no-state-anywhere
  (testing "no atom + no persisted entry → nil (idle scope)"
    (let [stub (make-stub)]
      (reset-scan-state!)
      (is (nil? (hydrate-state!* stub "never-scanned"))))))

;; =============================================================================
;; (d) Roundtrip: persist → wipe atom → hydrate ≡ original
;; =============================================================================

(defn run-roundtrip
  "Subject for trifecta: persist a state-map, wipe the atom, hydrate back."
  [state]
  (let [stub (make-stub)
        pid  "hive-mcp"]
    (persist-state!* stub pid state)
    (reset-scan-state!)
    (hydrate-state!* stub pid)))

(deftest roundtrip-survives-atom-reset
  (testing "persist → reset! atom → hydrate yields the original state"
    (let [state {:status      :done
                 :started-at  100
                 :finished-at 200
                 :result      {:snippets 12 :files 4 :edges 3}}]
      (is (= state (run-roundtrip state))))))

;; =============================================================================
;; Property: idempotent persist — persist∘persist ≡ persist (one entry, same content)
;; =============================================================================

(def ^:private gen-status
  (gen/elements [:running :done :error]))

(def ^:private gen-state-map
  (gen/let [status     gen-status
            started    gen/nat
            finished?  gen/boolean
            snippets   gen/nat
            files      gen/nat
            edges      gen/nat]
    (cond-> {:status status :started-at started}
      finished?
      (assoc :finished-at (+ started 1000)
             :result {:snippets snippets :files files :edges edges}))))

(tc/defspec prop-idempotent-persist 40
  (prop/for-all
    [m gen-state-map]
    (let [stub (make-stub)]
      (persist-state!* stub "p" m)
      (persist-state!* stub "p" m)
      (and (= 1 (count (entries-for stub "p")))
           (= m (clojure.edn/read-string
                  (:content (first (entries-for stub "p")))))))))

(tc/defspec prop-roundtrip-via-hydrate 40
  (prop/for-all
    [m gen-state-map]
    (= m (run-roundtrip m))))

;; =============================================================================
;; (e) Atom-first finalize — persist hang must NOT strand state at :running
;; =============================================================================

(deftest finalize-scope-atom-first-under-stalled-persist
  (testing "scan-state transitions to :done immediately even when persist hangs"
    (let [run-scope!    (requiring-resolve
                          'hive-carto.cartography.handlers.core/run-scope!)
          persist-var   (requiring-resolve
                          'hive-carto.cartography.handlers.core/persist-state!)
          scan-var      (requiring-resolve
                          'hive-carto.cartography.scan/scan-project!)
          persist-calls (atom 0)
          start-ms      (System/currentTimeMillis)]
      (reset-scan-state!)
      ;; with-redefs-fn accepts a runtime {Var fn} map — keeps the lazy-load
      ;; RED-phase contract documented in this ns's docstring. Plain
      ;; `with-redefs` macroexpands its bindings as compile-time symbols,
      ;; which is incompatible with the lazy `requiring-resolve` pattern.
      (with-redefs-fn {scan-var    (fn [_] {:snippets 1 :files 1 :edges 0 :errors []})
                       persist-var (fn [& _]
                                     (swap! persist-calls inc)
                                     (Thread/sleep 30000) ;; longer than persist-timeout-ms
                                     {:ok {}})}
        #(run-scope! "stalled-persist-test"))
      (let [elapsed (- (System/currentTimeMillis) start-ms)
            state   (get (scan-state-deref) "stalled-persist-test")]
        (is (= :done (:status state))
            "atom reflects terminal :done state despite persist hanging")
        (is (some? (:last-persist-error state))
            ":last-persist-error patched in once timeout fires")
        (is (< elapsed 15000)
            (str "finalize-scope! returned bounded by persist-timeout-ms — "
                 "elapsed=" elapsed "ms"))
        (is (pos? @persist-calls)
            "persist-state! was attempted (just didn't return in time)")))))

;; =============================================================================
;; (f) started-at fallback — finalize must not persist :done with nil started-at
;; when a scope is finalized without ever seeding :running (nil-arithmetic gap).
;; =============================================================================

(deftest finalize-scope-started-at-falls-back-to-scheduled
  (testing "finalize-scope! prefers :started-at, falls back to :scheduled-at, never fabricates"
    (let [finalize      (requiring-resolve 'hive-carto.cartography.handlers.core/finalize-scope!)
          ss            @(requiring-resolve 'hive-carto.cartography.handlers.core/scan-state)
          persist-stamp (requiring-resolve 'hive-carto.cartography.handlers.core/persist-and-stamp!)
          emit-fin      (requiring-resolve 'hive-carto.cartography.handlers.core/emit-scan-finished!)]
      ;; stub the persist + emit effects so we assert only the started-at logic
      (with-redefs-fn {persist-stamp (fn [& _] nil)
                       emit-fin      (fn [& _] nil)}
        (fn []
          ;; scheduled-only slot: no :started-at, has :scheduled-at
          (reset-scan-state!)
          (swap! ss assoc "sched-only" {:status :scheduled :scheduled-at 1000})
          (let [r (finalize "sched-only" {:result {:errors []}})]
            (is (= 1000 (:started-at r)) "falls back to :scheduled-at")
            (is (= :done (:status r))))
          ;; evicted/empty slot: both nil -> nil started-at (NOT fabricated), still terminal
          (reset-scan-state!)
          (let [r (finalize "evicted" {:result {:errors []}})]
            (is (nil? (:started-at r)) "does NOT fabricate a start time")
            (is (= :done (:status r)) "still finalizes to a terminal status"))
          ;; normal slot: :started-at present wins over :scheduled-at
          (reset-scan-state!)
          (swap! ss assoc "normal" {:status :running :started-at 500 :scheduled-at 1000})
          (let [r (finalize "normal" {:result {:errors []}})]
            (is (= 500 (:started-at r)) ":started-at wins when present")))))))

(deftest finalize-scope-records-needs-rescan
  (testing "a partial (needs-rescan) result is durably flagged; a clean result is not"
    (let [finalize      (requiring-resolve 'hive-carto.cartography.handlers.core/finalize-scope!)
          ss            @(requiring-resolve 'hive-carto.cartography.handlers.core/scan-state)
          persist-stamp (requiring-resolve 'hive-carto.cartography.handlers.core/persist-and-stamp!)
          emit-fin      (requiring-resolve 'hive-carto.cartography.handlers.core/emit-scan-finished!)]
      (with-redefs-fn {persist-stamp (fn [& _] nil)
                       emit-fin      (fn [& _] nil)}
        (fn []
          (reset-scan-state!)
          (swap! ss assoc "p" {:status :running :started-at 1})
          (let [r (finalize "p" {:result {:errors [] :needs-rescan true}})]
            (is (true? (:needs-rescan r)) "partial scan durably flagged :needs-rescan")
            (is (= :done (:status r)) "status stays in the known enum (no new :partial value)"))
          (reset-scan-state!)
          (swap! ss assoc "c" {:status :running :started-at 1})
          (let [r (finalize "c" {:result {:errors [] :needs-rescan false}})]
            (is (false? (:needs-rescan r)) "a clean scan is not flagged")))))))

;; =============================================================================
;; Trifecta — roundtrip contract
;;
;;   Subject: (fn [state] -> hydrated-state)
;;   Mutations break the persist/hydrate seam in different ways and must
;;   make the golden cases disagree.
;; =============================================================================

(deftrifecta scan-state-roundtrip-contract
  hive-carto.cartography.handlers.scan-state-persist-trifecta-test/run-roundtrip
  {:golden-path "test/golden/cartography/scan-state-roundtrip.edn"
   :cases       {:running {:status :running :started-at 100}
                 :done    {:status      :done
                           :started-at  100
                           :finished-at 200
                           :result      {:snippets 5 :files 2 :edges 1}}
                 :error   {:status      :error
                           :started-at  100
                           :finished-at 150
                           :error       "boom"}}
   :gen           gen-state-map
   :pred          map?
   :property-type :pred
   :num-tests     40
   :mutations     [["always-nil"  (fn [_] nil)]
                   ["drop-status" (fn [m] (when (map? m) (dissoc m :status)))]
                   ["scramble-result"
                    (fn [m] (when (map? m)
                              (assoc m :result {:snippets -1
                                                :files    -1
                                                :edges    -1})))]]})
