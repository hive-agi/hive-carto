;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scope-universe-test
  "CARTO-SCAN-UNIVERSE, measured end to end:
   the regression witnesses.

   A scope's file universe is ONE predicate (`discovery/scope-file?`) with
   three projections: scan discovery, staleness, and the read path. The rows
   a parent collected before that predicate existed are reaped on its next
   sync, and a worktree removed outside carto is retired there too.

   Each witness runs on a fresh `test-support.universe-fixture` (a main
   checkout with a live and a removed worktree, its stores installed as host
   ports), so the production code runs unmodified: no with-redefs anywhere.
   The sync and parent-read witnesses fail on base 5345955; the worktree-read
   and cold-read witnesses fail on 7c9109f, the branch's own first cut. The
   trifectas over the same boundary live in
   `scope-universe-store-trifecta-test` and `scope-universe-trifecta-test`."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-spi.memory.ports :as mem]
            [hive-carto.runtime.ports :as ports]
            [hive-carto.cartography.slots :as slots]
            [hive-carto.cartography.test-support.mem-slot :as mem-slot]
            [hive-carto.cartography.scope :as scope]
            [hive-carto.cartography.query :as query]
            [hive-carto.cartography.handlers.scan-state :as sstate]
            [hive-carto.cartography.handlers.sync :as sync]
            [hive-carto.cartography.test-support.universe-fixture :as fx]
            [hive-carto.cartography.worktree.archive :as archive]
            [hive-carto.cartography.scan.discovery :as discovery]
            [hive-carto.cartography.scan :as scan]))

(use-fixtures :each fx/with-universe-fixture)

;; =============================================================================
;; Regression witnesses
;; =============================================================================

(deftest next-parent-sync-retracts-foreign-rows-and-reports-the-removed-worktree
  (let [{:keys [root pid store kg live gone gone-scope live-scope]} fx/*fx*
        result (sync/sync-scope!* fx/sync-deps {:scope root})
        ids    (fx/index-ids store)]
    (testing "(b) a removed worktree's file loses every parent row; (a) the nested copy's form no owned file declares, and its hash row, go"
      (is (not-any? ids [(fx/row-id "demo.gone/bye" pid) "removed-hash"
                         (fx/row-id "demo.core/shout" pid) "nested-hash"])))
    (testing "the parent's own rows and the live worktree's own rows stay"
      (is (every? ids [(fx/row-id "demo.core/greet" pid) "own-hash"
                       (fx/row-id "demo.app/main" pid) "app-hash"
                       (fx/row-id "demo.core/greet" live-scope)
                       (fx/row-id "demo.core/shout" live-scope) "live-hash"])))
    (testing "an edge incident on a retracted row goes, the parent's own call edges stay"
      (is (contains? (fx/edge-ids kg) "e-main->greet"))
      (is (not (contains? (fx/edge-ids kg) "e-removed->greet"))))
    (testing "a sync never purges another scope: the removed worktree is only REPORTED"
      (is (every? ids [(fx/row-id "demo.gone/bye" gone-scope) "gone-hash"]))
      (is (contains? @sstate/scan-state gone-scope))
      (is (= [gone-scope] (get-in result [:universe :retire-candidates]))))
    (testing "the live worktree's scan-state stays"
      (is (contains? @sstate/scan-state live))
      (is (contains? (fx/persisted-state-keys kg) live)))))

(deftest a-briefly-absent-worktree-is-deferred-never-purged
  ;; D1/D2 witness (review findings 1 and 8). Git still registers the live
  ;; worktree (its admin entry is present) while its directory is moved away.
  ;; On 5caa26f the sync called it gone and purged its rows and scan-state.
  (let [{:keys [root store live live-scope]} fx/*fx*
        moved  (java.io.File. (str live ".moved"))
        result (try (.renameTo (java.io.File. ^String live) moved)
                    (sync/sync-scope!* fx/sync-deps {:scope root})
                    (finally (.renameTo moved (java.io.File. ^String live))))
        ids    (fx/index-ids store)]
    (is (every? ids [(fx/row-id "demo.core/greet" live-scope) "live-hash"])
        "the live worktree's rows survive")
    (is (contains? @sstate/scan-state live) "its scan-state survives")
    (is (= [live-scope] (get-in result [:universe :retire-deferred]))
        "it is reported as deferred: git still registers it")
    (is (not-any? #{live-scope} (get-in result [:universe :retire-candidates])))))

(deftest an-admin-entry-without-gitdir-never-reads-as-pruned
  ;; Minor (review rv-scan-universe-2, D1): on 1d1eee7 read-admin-dirs dropped
  ;; an admin entry with no gitdir file, so its worktree read as pruned and
  ;; became retirable. An entry that is present but unreadable decides nothing.
  (let [{:keys [root store gone-scope]} fx/*fx*
        admin (java.io.File. (str root "/.git/worktrees/gone"))]
    (.mkdirs admin)
    (spit (java.io.File. admin "HEAD") "ref: refs/heads/feat/gone\n")
    (is (nil? (hive-carto.cartography.worktree.registry/read-admin-dirs root))
        "a present entry whose gitdir cannot be read makes the admin area unreadable")
    (let [result (sync/sync-scope!* fx/sync-deps {:scope root})]
      (is (not-any? #{gone-scope} (get-in result [:universe :retire-candidates])))
      (is (contains? (fx/index-ids store) (fx/row-id "demo.gone/bye" gone-scope))))))

(deftest worktree-reap-archives-before-it-purges
  ;; D2 witness: the explicit verb is dry-run by default, and with i-mean-it
  ;; it COPIES the retired scope out before purging it.
  (let [{:keys [root store gone gone-scope]} fx/*fx*
        data   (str root "/.carto-data")
        opts   {:archive-fn (fn [scope extra] (archive/archive-scope! scope extra data))}
        dry    (sync/worktree-reap* opts {:scope root})
        _      (is (true? (:dry-run? dry)))
        _      (is (contains? (fx/index-ids store) (fx/row-id "demo.gone/bye" gone-scope))
                   "a dry run purges nothing")
        done   (sync/worktree-reap* opts {:scope root :i-mean-it true})
        file   (get-in done [:archives gone-scope])
        saved  (some-> file slurp clojure.edn/read-string)]
    (is (= [gone-scope] (:retired-scopes done)))
    (is (some? file) "the archive path is reported")
    (is (some #(= (fx/row-id "demo.gone/bye" gone-scope) (:id %)) (:entries saved))
        "the archive holds the purged scope's rows")
    (is (contains? (:scan-states saved) gone-scope) "and its scan-state")
    (is (not (contains? (fx/index-ids store) (fx/row-id "demo.gone/bye" gone-scope)))
        "only then is the scope purged")
    (is (not-any? #{gone gone-scope} (keys @sstate/scan-state)))))

(deftest an-archive-holds-every-row-whatever-the-callers-print-length
  ;; Minor (review rv-scan-universe-2): on 1d1eee7 write-archive! checked only
  ;; that the file was non-empty, so a caller's *print-length* truncated the
  ;; archive a purge then relied on.
  (let [file    (str (:root fx/*fx*) "/.carto-data/reaped/x.edn")
        payload {:entries (mapv (fn [i] {:id (str "e" i)}) (range 5)) :edges [{:id "g"}]}
        res     (binding [*print-length* 2] (archive/write-archive! file payload))]
    (is (= 5 (count (:entries (clojure.edn/read-string (slurp file))))) "every row is on disk")
    (is (= 5 (get-in res [:ok :entries])) "and the write reports success")))

(deftest archive-readback-rejects-equal-count-corruption
  (let [file (str (:root fx/*fx*) "/.carto-data/reaped/corrupt.edn")
        payload {:scope-id "p@x" :entries [{:id "a" :content "original"}]
                 :edges [{:id "e" :from "a"}]}
        result (archive/write-archive! file payload
                 (fn [f] (-> (clojure.edn/read-string (slurp f))
                             (assoc-in [:entries 0 :content] "corrupted"))))]
    (is (contains? result :error) "equal counts cannot certify a changed row")
    (is (= :worktree/archive-write-failed (:error result)))))

(deftest archive-readback-rejects-equal-count-row-substitution
  (let [file (str (:root fx/*fx*) "/.carto-data/reaped/swapped.edn")
        payload {:entries [{:id "a" :content "same"}] :edges [{:id "e"}]}
        result (archive/write-archive! file payload
                 (fn [f] (-> (clojure.edn/read-string (slurp f))
                             (assoc-in [:entries 0 :id] "b"))))]
    (is (contains? result :error) "equal-count replacement must not authorize purge")))

(deftest an-absent-query-slot-is-an-archive-error-never-an-empty-edge-list
  ;; The purge that follows an ok archive drops the scope's edges, so an
  ;; archive that silently read none would lose them for good.
  (let [{:keys [root gone-scope]} fx/*fx*
        data (str root "/.carto-data")]
    (ports/with-ports (dissoc (ports/snapshot) :kg/slot-query)
      (if (slots/available? :query)
        (is true "a host on this classpath provides :query by name; nothing to remove")
        (let [res (archive/archive-scope! gone-scope {} data)]
          (is (= :worktree/archive-edges-unavailable (:error res)))
          (is (not (.exists (java.io.File. data "reaped")))
              "no archive file is written")
          (is (= :worktree/archive-edges-unavailable
                 (:error (archive/collect-scope! gone-scope)))))))))

(deftest edges-beyond-one-batch-are-all-collected-in-bounded-queries
  (let [{:keys [kg gone-scope]} fx/*fx*
        n      11
        size   4
        ids    (mapv #(str "bulk-" %) (range n))
        pulls  (atom [])
        base   (mem-slot/port-map kg)
        spy    (fn [slot query & [inputs]]
                 (let [rows ((:kg/slot-query base) slot query inputs)]
                   (when (= '(pull ?e [*]) (second query))
                     (swap! pulls conj (count rows)))
                   rows))]
    (fx/add-edges! kg (mapv #(fx/edge % "a" "b" gone-scope) ids))
    (ports/with-ports (merge (ports/snapshot) base {:kg/slot-query spy})
      (with-bindings {#'archive/edge-batch-size size}
        (let [edges (get-in (archive/collect-scope! gone-scope) [:ok :edges])
              got   (set (map :kg-edge/id edges))]
          (is (vector? edges))
          (is (every? got ids) "every bulk edge is collected")
          (is (contains? got "e-gone") "and the fixture's own edge")
          (is (= (inc n) (count edges)) "none twice")
          (is (every? #(contains? % :kg-edge/created-by) edges)
              "every attribute is preserved")
          (is (= [4 4 4] @pulls) "pulled in batches no larger than the batch size"))))))

(deftest an-out-of-root-candidate-never-opens-the-ignore-mask
  ;; D4 witness (review finding 3): on 5caa26f one path outside the root made
  ;; `git check-ignore` exit 128, the ignored set read as #{}, and gen/x.clj
  ;; was admitted.
  (let [root (:root fx/*fx*)]
    (spit (str root "/.gitignore") "gen/\n")
    (is (= #{(str root "/src/a.clj")}
           (discovery/scope-files root [(str root "/src/a.clj") (str root "/gen/x.clj") "/tmp/elsewhere/z.clj"])))
    (is (= :universe/oracle-unavailable
           (:error (ex-data (try (discovery/scope-files "/" ["/x/a.clj"]) (catch Exception e e)))))
        "a root git cannot answer for is an error, never 'nothing ignored'")))

(deftest a-reap-never-leaves-an-owned-qn-without-its-row
  ;; D3 witness (review finding 2). Production ids are one per (qn, scope):
  ;; the parent's demo.core/greet and its nested copy under the live worktree
  ;; share ONE row, tagged with the nested file. On 5caa26f the reap swept
  ;; that row by its file tag, took the main->greet edge with it, and routed
  ;; :no-changes, so nothing re-indexed greet: the parent lost the form.
  (let [{:keys [root pid kg own]} fx/*fx*
        greet  (fx/row-id "demo.core/greet" pid)
        result (sync/sync-scope!* fx/sync-deps {:scope root})]
    (testing "the owned file declaring the reaped ns is rescanned in the same sync"
      (is (= :incremental (:route result)))
      (is (= [own] (get-in result [:universe :rescan]))))
    (testing "the parent still answers demo.core/greet, from its own file"
      (is (= [greet] (mapv :id (query/query-memory ["carto" "qn:demo.core/greet"] pid)))))
    (testing "the parent's call edge into greet survives"
      (is (contains? (fx/edge-ids kg) "e-main->greet")))
    (testing "the next sync has nothing left to do"
      (is (= :no-changes (:route (sync/sync-scope!* fx/sync-deps {:scope root})))))))

(deftest a-reap-keeps-the-qns-of-every-dialect-file-of-an-owned-ns
  ;; B1 witness (review rv-scan-universe-2). demo.core is owned twice, by
  ;; core.clj AND core.cljs; the nested worktree copy of core.cljs was written
  ;; last, so the ONE production row of the cljs-only qn demo.core/render
  ;; carries the nested path. On 1239410 the owner was ONE file per ns (the
  ;; first dialect hit, core.clj), so render was not in the keep set: the sync
  ;; retracted its row and its edge, and core.cljs (hash unchanged, never in
  ;; :rescan) was never re-indexed.
  (let [{:keys [root pid store kg live]} fx/*fx*
        own-cljs (str root "/src/demo/core.cljs")
        nested   (str live "/src/demo/core.cljs")
        render   (fx/row-id "demo.core/render" pid)
        main     (fx/row-id "demo.app/main" pid)
        body     "(ns demo.core)\n\n(defn render [x] x)\n"]
    (spit own-cljs body)
    (spit nested body)
    (mem/add-entry! store (fx/snippet render pid own-cljs "demo.core/render"))
    (mem/add-entry! store (fx/hash-row "own-cljs-hash" pid own-cljs
                                       (hive-carto.cartography.scan/file-content-hash own-cljs)))
    ;; the nested copy re-mints render's id: one row, nested tag
    (mem/add-entry! store (fx/snippet render pid nested "demo.core/render"))
    (mem/add-entry! store (fx/hash-row "nested-cljs-hash" pid nested
                                       (hive-carto.cartography.scan/file-content-hash nested)))
    (fx/add-edges! kg [(fx/edge "e-main->render" main render pid)])
    (let [result (sync/sync-scope!* fx/sync-deps {:scope root})]
      (testing "every dialect file of the owned ns is rescanned"
        (is (some #{own-cljs} (get-in result [:universe :rescan]))))
      (testing "the cljs-only qn keeps its row, and its edge survives"
        (is (contains? (fx/index-ids store) render))
        (is (contains? (fx/edge-ids kg) "e-main->render")))
      (testing "the nested copy's hash row is still reaped"
        (is (not (contains? (fx/index-ids store) "nested-cljs-hash")))))))

(deftest a-cljc-only-owned-namespace-keeps-its-foreign-collision
  (let [{:keys [root pid store kg live]} fx/*fx*
        own (str root "/src/demo/portable.cljc")
        nested (str live "/src/demo/portable.cljc")
        qn "demo.portable/shared"
        id (fx/row-id qn pid)
        main (fx/row-id "demo.app/main" pid)
        body "(ns demo.portable)\n(defn shared [] :ok)\n"]
    (spit own body)
    (clojure.java.io/make-parents nested)
    (spit nested body)
    (mem/add-entry! store (fx/snippet id pid own qn))
    (mem/add-entry! store (fx/hash-row "portable-own-hash" pid own (scan/file-content-hash own)))
    (mem/add-entry! store (fx/snippet id pid nested qn))
    (mem/add-entry! store (fx/hash-row "portable-nested-hash" pid nested (scan/file-content-hash nested)))
    (fx/add-edges! kg [(fx/edge "e-main->shared" main id pid)])
    (let [result (sync/sync-scope!* fx/sync-deps {:scope root})]
      (is (some #{own} (get-in result [:universe :rescan])))
      (is (contains? (fx/index-ids store) id))
      (is (contains? (fx/edge-ids kg) "e-main->shared"))
      (is (not (contains? (fx/index-ids store) "portable-nested-hash"))))))

(deftest three-owned-dialects-keep-all-their-qns
  (let [{:keys [root pid store kg live]} fx/*fx*
        names ["server" "client" "shared"]
        exts ["clj" "cljs" "cljc"]
        main (fx/row-id "demo.app/main" pid)]
    (doseq [[ext name] (map vector exts names)]
      (let [own (str root "/src/demo/portable." ext)
            nested (str live "/src/demo/portable." ext)
            qn (str "demo.portable/" name)
            id (fx/row-id qn pid)
            body (str "(ns demo.portable)\n(defn " name " [] :ok)\n")]
        (spit own body)
        (clojure.java.io/make-parents nested)
        (spit nested body)
        (mem/add-entry! store (fx/snippet id pid own qn))
        (mem/add-entry! store (fx/hash-row (str "own-" ext) pid own (scan/file-content-hash own)))
        (mem/add-entry! store (fx/snippet id pid nested qn))
        (mem/add-entry! store (fx/hash-row (str "nested-" ext) pid nested (scan/file-content-hash nested)))
        (fx/add-edges! kg [(fx/edge (str "e-main->" name) main id pid)])))
    (let [result (sync/sync-scope!* fx/sync-deps {:scope root})]
      (doseq [[ext name] (map vector exts names)]
        (is (some #{(str root "/src/demo/portable." ext)} (get-in result [:universe :rescan])))
        (is (contains? (fx/index-ids store) (fx/row-id (str "demo.portable/" name) pid)))
        (is (contains? (fx/edge-ids kg) (str "e-main->" name)))
        (is (not (contains? (fx/index-ids store) (str "nested-" ext))))))))

(deftest a-reap-derives-a-pathless-ns-the-way-its-retraction-does
  ;; M1 witness (review rv-scan-universe-2). A copy of the owned demo.app
  ;; lives outside every source root, so its path derives no ns. On 1d1eee7
  ;; the plan then swept the path whole (keep #{}), while the retraction fell
  ;; back to the row's ns: tag and deleted the shared demo.app/main row, owner
  ;; check skipped, taking the main->greet edge with it.
  (let [{:keys [root pid store kg live]} fx/*fx*
        scratch (str live "/scratch/app.clj")
        main    (fx/row-id "demo.app/main" pid)]
    (clojure.java.io/make-parents scratch)
    (spit scratch "(ns demo.app)\n\n(defn main [] 1)\n")
    ;; the scratch copy re-mints main's id: one row, scratch tag
    (mem/add-entry! store (fx/snippet main pid scratch "demo.app/main"))
    (mem/add-entry! store (fx/hash-row "scratch-hash" pid scratch (scan/file-content-hash scratch)))
    (sync/sync-scope!* fx/sync-deps {:scope root})
    (is (contains? (fx/index-ids store) main) "the owned qn keeps its row")
    (is (contains? (fx/edge-ids kg) "e-main->greet") "and its edge")
    (is (not (contains? (fx/index-ids store) "scratch-hash")) "the foreign hash row still goes")))

(deftest a-parent-read-answers-only-from-its-own-universe
  (let [pid (:pid fx/*fx*)]
    (is (= [(fx/row-id "demo.core/greet" pid)]
           (mapv :id (query/query-memory ["carto" "qn:demo.core/greet"] pid)))
        "greet's one row carries the nested file tag, yet an owned file declares it: never masked")
    (is (= []
           (mapv :id (query/query-memory ["carto" "qn:demo.gone/bye"] pid)))
        "the parent's copy of a removed worktree's file, which no owned file declares, never answers")))

(deftest a-worktree-read-keeps-its-own-rows-and-the-parents-declared-form
  (let [{:keys [pid live-scope]} fx/*fx*]
    (is (= [(fx/row-id "demo.core/greet" live-scope) (fx/row-id "demo.core/greet" pid)]
           (mapv :id (query/query-memory ["carto" "qn:demo.core/greet"] live-scope)))
        "own row first, the parent's row of a form its own file declares after")))

(defn- counting-store
  "A recording decorator over `store`: every `query-entries` bumps `n`."
  [store n]
  (reify mem/IMemoryStore
    (query-entries [_ opts] (swap! n inc) (mem/query-entries store opts))
    (get-entry [_ id] (mem/get-entry store id))
    (add-entry! [_ entry] (mem/add-entry! store entry))
    (delete-entry! [_ id] (mem/delete-entry! store id))))

(deftest a-cold-read-places-its-scope-without-re-entering-the-read
  ;; Placing a scope can read the index (`config/scope->project-dir`, rung 4),
  ;; and the read mask needs that place. When the mask sat on the placing read
  ;; too, a cold project-dir cache re-entered the read until the stack gave
  ;; out: 370 store queries and ~2.7 s for this one read, measured on 7c9109f.
  (let [{:keys [pid store]} fx/*fx*
        n (atom 0)]
    (scope/clear-project-dir-cache!)
    (ports/with-ports (assoc (ports/snapshot) :memory/store (fn [_slot] (counting-store store n)))
      (let [ids (mapv :id (query/query-memory ["carto" "qn:demo.core/greet"] pid))]
        (is (some #{(fx/row-id "demo.core/greet" pid)} ids) "the cold read still answers")
        (is (<= @n 4)
            (str "a cold read must place its scope in a bounded number of reads, made " @n))))))
