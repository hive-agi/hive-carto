;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scope-universe-store-trifecta-test
  "Trifectas (golden + property + mutation) over the store-backed
   CARTO-SCAN-UNIVERSE boundary: the read projection, staleness, the readers
   that see the index as stored, the retirement through the handlers' seam,
   and the sync. Every deftest runs on a fresh `test-support.universe-fixture`,
   its stores installed as host ports.

   These subjects are STATEFUL (a sync reaps, a retirement purges), so their
   goldens are committed and must be refreshed through the golden test alone
   (UPDATE_GOLDEN): with a golden missing, the mutation arm seeds it from one
   real call and then compares a second call on the same, already reaped,
   fixture.

   A mutant that decorates the real function calls the ORIGINAL fn object,
   captured below before any mutation can swap the var root."
  (:require [clojure.test :refer [use-fixtures]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :as trifecta]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.entry-query :as eq]
            [hive-carto.cartography.query :as query]
            [hive-carto.cartography.scan.universe :as universe]
            [hive-carto.cartography.worktree :as wt]
            [hive-carto.cartography.worktree-enter :as wt-enter]
            [hive-carto.cartography.handlers.scan-state :as sstate]
            [hive-carto.cartography.handlers.sync :as sync]
            [hive-carto.cartography.test-support.universe-fixture :as fx]))

(use-fixtures :each fx/with-universe-fixture)

(def ^:private original
  "The production fns the decorating mutants wrap, captured unmutated."
  {:query-stale       query/query-stale
   :get-stored-hashes query/get-stored-hashes
   :sync-scope!*      sync/sync-scope!*
   :retire-candidates! wt-enter/retire-candidates!})

;; =============================================================================
;; The read projection: the WITNESSED leak fixture
;; =============================================================================

(defn- base-query-memory
  "`query/query-memory` as base 5345955 shipped it: the fan-out read with no
   universe mask. The witness mutant: it hands the parent the nested
   worktree's row."
  [tags project-id & {:keys [limit] :or {limit 200}}]
  (eq/inherited-rows tags (config/canonical-project-id project-id) {:limit limit}))

(defn- self-masking-query-memory
  "`query/query-memory` as 7c9109f shipped it: every read masked as if it
   were the parent's, so a worktree under the parent root loses its own
   rows."
  [tags project-id & {:keys [limit] :or {limit 200}}]
  (let [pid    (config/canonical-project-id project-id)
        parent (wt/parent-of pid)]
    (universe/resident-rows (vec (eq/inherited-rows tags pid {:limit limit}))
                            {:pid parent :parent parent :root (:root fx/*fx*)})))

(defn- file-keyed-query-memory
  "`query/query-memory` as 5caa26f shipped it: the mask decided by file alone,
   so the parent's one row of a form its own file declares, tagged with the
   nested copy's file, is hidden from every read."
  [tags project-id & {:keys [limit] :or {limit 200}}]
  (let [pid    (config/canonical-project-id project-id)
        parent (wt/parent-of pid)]
    (universe/resident-rows (vec (eq/inherited-rows tags pid {:limit limit}))
                            {:pid pid :parent parent :root (:root fx/*fx*)
                             :own-root (when (not= pid parent) (:live fx/*fx*))
                             :owner-fn (constantly nil)})))

(trifecta/deftrifecta parent-query-scope
  ;; The WITNESSED leak fixture, on production ids (one row per qn and scope).
  ;; :removed-checkout-file answered the parent's copy of the removed
  ;; worktree's file on base 5345955 (:base-unmasked); 7c9109f lost the
  ;; worktree's own row (:self-masking); 5caa26f hid the parent's own greet,
  ;; whose one row carries the nested copy's file tag (:file-keyed).
  hive-carto.cartography.query/query-memory
  {:golden-path "test/golden/parent-query-scope.edn"
   :apply?      true
   :xf          (fn [rows]
                  (let [{:keys [pid live-scope]} fx/*fx*
                        names {(fx/row-id "demo.core/greet" pid)        :parent-greet
                               (fx/row-id "demo.core/greet" live-scope) :live-greet
                               (fx/row-id "demo.gone/bye" pid)          :parent-bye
                               (fx/row-id "demo.core/shout" pid)        :parent-shout
                               (fx/row-id "demo.core/shout" live-scope) :live-shout}]
                    (mapv #(get names (:id %) (:id %)) rows)))
   :cases       {:parent-read           [["carto" "qn:demo.core/greet"] (:pid fx/*fx*)]
                 :path-scope            [["carto" "qn:demo.core/greet"] (:root fx/*fx*)]
                 :worktree-read         [["carto" "qn:demo.core/greet"] (:live-scope fx/*fx*)]
                 :removed-checkout-file [["carto" "qn:demo.gone/bye"] (:pid fx/*fx*)]
                 ;; no owned file declares shout: the parent's nested copy is masked,
                 ;; the worktree's own row never is
                 :parent-shout          [["carto" "qn:demo.core/shout"] (:pid fx/*fx*)]
                 :worktree-shout        [["carto" "qn:demo.core/shout"] (:live-scope fx/*fx*)]}
   :gen         (gen/tuple (gen/elements [["carto" "qn:demo.core/greet"] ["carto" "qn:demo.gone/bye"]
                                          ["carto" "qn:demo.app/main"] ["carto" "ns:demo.core"]])
                           (gen/elements [(:pid fx/*fx*) (:live-scope fx/*fx*) (:root fx/*fx*)]))
   :pred        vector?
   :num-tests   20
   :mutations   [[:base-unmasked base-query-memory]
                 [:self-masking self-masking-query-memory]
                 [:file-keyed file-keyed-query-memory]]})

;; =============================================================================
;; Staleness, and the readers that see the index as stored
;; =============================================================================

(trifecta/deftrifecta stale-foreign-files
  hive-carto.cartography.query/query-stale
  {:golden-path "test/golden/universe-stale-foreign-files.edn"
   :xf          (fn [r]
                  (-> (select-keys r [:total-tracked :changed-count :added-detection])
                      (assoc :foreign-files (mapv fx/relative (:foreign-files r))
                             :stale-files (mapv (comp fx/relative :file) (:stale-files r)))))
   :cases       {:parent-by-path {:scope (:root fx/*fx*)}
                 :parent-by-id   {:scope (:pid fx/*fx*)}}
   :gen         (gen/elements [{:scope (:root fx/*fx*)} {:scope (:pid fx/*fx*)}])
   :pred        #(vector? (:foreign-files %))
   :num-tests   10
   :mutations   [[:hides-the-foreign (fn [opts]
                                       (assoc ((:query-stale original) opts) :foreign-files []))]
                 [:tracks-the-foreign (fn [opts]
                                        (let [r ((:query-stale original) opts)]
                                          (update r :total-tracked + (count (:foreign-files r)))))]]})

(trifecta/deftrifecta stored-hashes-as-stored
  hive-carto.cartography.query/get-stored-hashes
  {:golden-path "test/golden/universe-stored-hashes.edn"
   :xf          (fn [hashes] (vec (sort (map fx/relative (keys hashes)))))
   :cases       {:parent   {:scope (:root fx/*fx*)}
                 :worktree {:scope (:live fx/*fx*)}}
   :gen         (gen/elements [{:scope (:root fx/*fx*)} {:scope (:pid fx/*fx*)}])
   :pred        map?
   :num-tests   10
   :mutations   [[:masked (fn [opts]
                            (select-keys ((:get-stored-hashes original) opts) [(:own fx/*fx*)]))]
                 [:nothing (constantly {})]]})

(trifecta/deftrifecta placing-paths-as-stored
  hive-carto.cartography.query/indexed-file-paths
  {:golden-path "test/golden/universe-placing-paths.edn"
   :apply?      true
   :xf          (fn [paths] (vec (sort (map fx/relative paths))))
   :cases       {:parent      [(:pid fx/*fx*) {:limit 8}]
                 :parent-path [(:root fx/*fx*) {:limit 8}]}
   :gen         (gen/elements [[(:pid fx/*fx*) {:limit 8}] [(:pid fx/*fx*) {:limit 1}]])
   :pred        sequential?
   :num-tests   10
   :mutations   [[:masked (fn [_pid _opts] [(:own fx/*fx*)])]
                 [:nothing (constantly [])]]})

;; =============================================================================
;; The retirement through the handlers' scan-state seam, and the sync
;; =============================================================================

(def ^:private scan-state-seam
  {:scan-states-fn #(vec @sstate/scan-state)
   :clear-state-fn sstate/clear-scan-state!})

(trifecta/deftrifecta retire-through-the-handlers
  ;; Report-only, over the fixture's real git repository: the removed
  ;; worktree (no admin entry) is a candidate, the live one is not.
  hive-carto.cartography.worktree-enter/retire-candidates!
  {:golden-path "test/golden/universe-retire-through-handlers.edn"
   :apply?      true
   :xf          (fn [r]
                  (let [named (fn [k] (mapv #(if (= (:gone-scope fx/*fx*) (:scope-id %)) :gone-scope (:scope-id %))
                                            (get r k)))]
                    {:candidates (named :retire-candidates)
                     :deferred   (named :retire-deferred)
                     :renamed    (named :retire-renamed)
                     :error      (:error r)}))
   :cases       {:main-checkout [scan-state-seam {:main-dir (:root fx/*fx*) :parent-id (:pid fx/*fx*)}]
                 :worktree-path [scan-state-seam {:main-dir (:live fx/*fx*) :parent-id (:pid fx/*fx*)}]}
   :gen         (gen/return [scan-state-seam {:main-dir (:root fx/*fx*) :parent-id (:pid fx/*fx*)}])
   :pred        #(vector? (:retire-candidates %))
   :num-tests   3
   :mutations   [[:reports-nothing (constantly {:retire-candidates [] :retire-deferred [] :retire-renamed []})]
                 [:ignores-the-admin-entry
                  (fn [opts request]
                    ((:retire-candidates! original)
                     (assoc opts :registry (reify hive-carto.cartography.worktree.registry/IWorktreeRegistry
                                             (registered-worktrees [_ _] (hive-dsl.result/ok []))
                                             (admin-worktree-dirs [_ _] (hive-dsl.result/ok #{}))))
                     request))]]})

(trifecta/deftrifecta parent-sync-universe
  hive-carto.cartography.handlers.sync/sync-scope!*
  {:golden-path "test/golden/universe-parent-sync.edn"
   :apply?      true
   :xf          (fn [r]
                  (-> (select-keys r [:route])
                      (assoc :universe (-> (:universe r)
                                           (update :retire-candidates count)
                                           (update :retire-deferred count)
                                           (update :rescan #(mapv fx/relative %))))))
   :cases       {:next-parent-sync [fx/sync-deps {:scope (:root fx/*fx*)}]}
   :gen         (gen/return [fx/sync-deps {:scope (:root fx/*fx*)}])
   :pred        #(contains? % :universe)
   :num-tests   3
   :mutations   [[:skips-the-hygiene (fn [deps params]
                                       (dissoc ((:sync-scope!* original) deps params) :universe))]
                 [:reaps-nothing (constantly {:route    :no-changes
                                              :universe {:foreign-files 0 :retracted 0
                                                         :edges-retracted 0 :hash-rows 0
                                                         :rescan [] :deferred 0
                                                         :retire-candidates [] :retire-deferred []
                                                         :retire-renamed []}})]]})
