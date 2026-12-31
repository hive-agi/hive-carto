;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.store-undo-test
  "ActionLog persistence + commit!/undo/redo/revert against an in-memory
   datahike store and a temp filesystem. Mirrors the live REPL verification."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.artisan.action-algebra.log :as alog]
            [hive-carto.artisan.action-algebra.resolve-ctx :as rc]
            [hive-carto.artisan.action-algebra.store :as store]
            [hive-carto.artisan.action-algebra.commit :as commit]
            [hive-carto.artisan.action-algebra.undo :as undo]
            [hive-carto.candidate.fixtures :as fixtures]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.cartography.verify.certificate :as cert]
            [hive-carto.carto-editing.patch-apply :as patch-apply]))

;; =============================================================================
;; Fixtures — fresh in-memory store per test; temp dir for filesystem ops
;; =============================================================================

(use-fixtures :each
  (fn [t]
    (store/reset-for-test!)
    (store/set-db-path! (store/make-mem-config (str (java.util.UUID/randomUUID))))
    (store/ensure-conn!)
    (try (t) (finally (store/reset-for-test!)))))

(defn- tmp-file [content]
  (let [dir (str (System/getProperty "java.io.tmpdir") "/aalog-" (java.util.UUID/randomUUID))]
    (.mkdirs (java.io.File. dir))
    (let [p (str dir "/foo.clj")]
      (spit p content)
      p)))

(defn- rf [qn file body] (patch/carto-patch :patch/replace-form {:qn qn :file file :new-body body}))

(defn- vd
  "Hand-built plan verdict (bypasses core/plan — exercises commit! directly)."
  [fwd inv qn]
  {:patch fwd :inverse inv :law {:ok? true}
   :action {:adt/type :Action :adt/variant :action/make-pure :qn qn}
   :conformal-delta {}})

;; =============================================================================
;; store — persistence + temporal axis
;; =============================================================================

(deftest store-roundtrip-and-temporal
  (let [p  (rf "x/a" "/a.clj" "1")
        c1 (alog/make-commit {:id "c1" :parent-id nil :timestamp #inst "2026-01-01"
                              :patch p :inverse p :snapshot {"/a.clj" "old"}})]
    (store/append-commit! c1)
    (store/set-head! "c1")
    (let [rt (store/load-commit "c1")]
      (is (= 1 (count (store/load-log))))
      (is (= "c1" (:commit/id (store/head-commit))))
      (is (= p (:commit/patch rt)) "CartoPatch round-trips through EDN")
      (is (= {"/a.clj" "old"} (:commit/snapshot rt)))
      (is (nil? (:commit/parent-id rt)) "empty-string root sentinel maps back to nil"))
    (testing "datahike as-of — the log's wall-clock axis"
      (is (= 0 (count (store/query-as-of #inst "2000-01-01" '[:find ?e :where [?e :commit/id]]))))
      (is (= 1 (count (store/query-as-of (java.util.Date.) '[:find ?e :where [?e :commit/id]])))))))

(deftest transition-proof-roundtrip-and-legacy-missing-is-unknown
  (let [certificate {:tier :malli
                     :verdict :proven
                     :obligations #{:law/schema}
                     :anchors #{"x/a"}
                     :evidence {:worker :malli}}
        source-world (fixtures/sealed-world "a")
        target-world (fixtures/sealed-world "b")
        patch-value {:adt/type :CartoPatch
                     :adt/variant :patch/empty}
        certified (alog/make-commit
                   {:id "certified" :parent-id nil :timestamp #inst "2026-01-01"
                    :certificate certificate
                    :patch patch-value
                    :source-world source-world
                    :target-world target-world})
        legacy (alog/make-commit
                {:id "legacy" :parent-id "certified" :timestamp #inst "2026-01-02"})
        legacy-entity (dissoc (store/commit->entity legacy)
                              :commit/certificate-edn
                              :commit/source-world-edn
                              :commit/target-world-edn
                              :commit/patch-digest)]
    (store/append-commit! certified)
    ;; Simulate a pre-norm-008/009 row: the transition-proof columns do not exist.
    (store/transact! [legacy-entity])
    (testing "new ActionCommits preserve exact proof and world bindings"
      (let [decoded (store/load-commit "certified")]
        (is (= certificate (:commit/certificate decoded)))
        (is (= source-world (:commit/source-world decoded)))
        (is (= target-world (:commit/target-world decoded)))
        (is (= (:commit/patch-digest certified)
               (:commit/patch-digest decoded)))))
    (testing "legacy absence decodes to unbound unknown, never identity/proven"
      (let [decoded (:commit/certificate (store/load-commit "legacy"))]
        (is (= cert/unknown-certificate decoded))
        (is (not= cert/identity-certificate decoded))
        (is (not (cert/discharged? decoded :structural))))
      (let [decoded (store/load-commit "legacy")]
        (is (nil? (:commit/source-world decoded)))
        (is (nil? (:commit/target-world decoded)))
        (is (nil? (:commit/patch-digest decoded)))))))

(deftest verification-stamp-round-trips
  (testing "the behaviour verdict persists on the ActionCommit + reloads (B0b)"
    (let [vd {:verdict :verified :behavior :preserved :faults []}
          c  (alog/make-commit {:id "cv" :parent-id nil :timestamp #inst "2026-01-01"
                                :patch (rf "x/a" "/a.clj" "1") :verification vd})
          c0 (alog/make-commit {:id "c0" :parent-id nil :timestamp #inst "2026-01-02"
                                :patch (rf "x/b" "/b.clj" "2")})]
      (store/append-commit! c)
      (store/append-commit! c0)
      (is (= vd (:commit/verification (store/load-commit "cv"))) "verdict round-trips through EDN")
      (is (nil? (:commit/verification (store/load-commit "c0"))) "nil verdict reloads as nil"))))

(deftest reproject-scope-marker-round-trips
  (testing "the post-commit re-projection marker (CARTO-RBT-A4) persists, decodes its
            empty-string sentinel to nil, and clears + lists for boot reconcile"
    (let [owed (alog/make-commit {:id "rp-owed" :parent-id nil :timestamp #inst "2026-06-01"
                                  :patch (rf "x/a" "/a.clj" "1") :reproject-scope "hive-knowledge"})
          none (alog/make-commit {:id "rp-none" :parent-id nil :timestamp #inst "2026-06-02"
                                  :patch (rf "x/b" "/b.clj" "2")})]
      (store/append-commit! owed)
      (store/append-commit! none)
      (testing "round-trip + sentinel decode"
        (is (= "hive-knowledge" (:commit/reproject-scope (store/load-commit "rp-owed")))
            "an owed re-projection scope round-trips through the store")
        (is (nil? (:commit/reproject-scope (store/load-commit "rp-none")))
            "no scope (empty-string sentinel) AND pre-norm-007 both decode to nil"))
      (testing "commits-owing-reprojection lists only the owed (crash-orphan) commit"
        (is (= [{:commit/id "rp-owed" :commit/reproject-scope "hive-knowledge"}]
               (store/commits-owing-reprojection))
            "only the non-empty-scope commit is owed; legacy/none excluded"))
      (testing "clear-reproject-scope! marks the re-projection done"
        (store/clear-reproject-scope! "rp-owed")
        (is (nil? (:commit/reproject-scope (store/load-commit "rp-owed")))
            "cleared scope decodes to nil")
        (is (= [] (store/commits-owing-reprojection))
            "nothing owed once cleared")))))

(defn- live-file
  "An absolute path that exists, so boot reconcile does not judge it gone."
  []
  (.getPath (doto (java.io.File/createTempFile "carto-reconcile" ".clj") (.deleteOnExit))))

(deftest reconcile-unreprojected-commits-finishes-owed-reprojection
  (testing "boot reconcile re-scans each crash-orphan commit's snapshot files under
            its stored scope and clears the marker (CARTO-RBT-A4)"
    (let [spy (atom [])
          f   (live-file)
          c   (alog/make-commit {:id "crashed" :parent-id nil :timestamp #inst "2026-06-03"
                                 :patch (rf "x/a" f "1")
                                 :snapshot {f "(ns x)"}
                                 :reproject-scope "hive-knowledge"})]
      (store/append-commit! c)
      (is (= 1 (count (store/commits-owing-reprojection))) "marker survived the crash")
      (with-redefs [scan/scan-files! (fn [m] (swap! spy conj m) {:snippets 1 :edges 0})]
        (let [res (commit/reconcile-unreprojected-commits!)]
          (is (= 1 (:owed res)) "one owed re-projection swept")
          (is (= [{:commit-id "crashed" :scope "hive-knowledge" :files [f] :rescanned? true}]
                 (:reconciled res)))
          (is (= 1 (count @spy)) "scan-files! invoked once")
          (is (= {:scope "hive-knowledge" :files [f]} (first @spy))
              "re-scanned exactly the snapshot files under the stored scope")))
      (is (= [] (store/commits-owing-reprojection)) "marker cleared after a successful re-scan"))))

(deftest reconcile-leaves-marker-when-rescan-fails
  (testing "a re-scan that throws leaves the marker owed for the next boot (CARTO-RBT-A4)"
    (let [f (live-file)
          c (alog/make-commit {:id "still-owed" :parent-id nil :timestamp #inst "2026-06-04"
                               :patch (rf "x/a" f "1")
                               :snapshot {f "(ns x)"}
                               :reproject-scope "hive-knowledge"})]
      (store/append-commit! c)
      (with-redefs [scan/scan-files! (fn [_] (throw (ex-info "boom" {})))]
        (let [res (commit/reconcile-unreprojected-commits!)]
          (is (= 1 (:owed res)))
          (is (= [] (:reconciled res)) "nothing reconciled when the re-scan fails")))
      (is (= 1 (count (store/commits-owing-reprojection)))
          "marker remains owed for the next boot"))))

(deftest reconcile-clears-commit-whose-files-are-gone
  (testing "a commit whose files left with a removed worktree clears its marker
            without a re-scan"
    (let [spy (atom [])
          c   (alog/make-commit {:id "gone-wt" :parent-id nil :timestamp #inst "2026-06-05"
                                 :patch (rf "x/a" "/nonexistent-worktree/x/a.clj" "1")
                                 :snapshot {"/nonexistent-worktree/x/a.clj" "(ns x)"}
                                 :reproject-scope "hive-knowledge"})]
      (store/append-commit! c)
      (with-redefs [scan/scan-files! (fn [m] (swap! spy conj m) {:snippets 1 :edges 0})]
        (let [res (commit/reconcile-unreprojected-commits!)]
          (is (= [{:commit-id "gone-wt" :scope "hive-knowledge" :files [] :rescanned? false}]
                 (:reconciled res)))
          (is (= [] @spy) "no re-scan for a path that is gone")))
      (is (= [] (store/commits-owing-reprojection)) "marker cleared"))))

(deftest inverse-action-round-trips
  (testing "the semantic inverse Action (F2c) survives the EDN store round-trip"
    (let [inv-act {:adt/type :Action :adt/variant :action/rename-symbol
                   :qn "x/b" :new-name "a"}
          p       (rf "x/a" "/a.clj" "1")
          c       (alog/make-commit
                   {:id "rc1" :parent-id nil :timestamp #inst "2026-02-02"
                    :patch p :inverse p :inverse-action inv-act
                    :action {:adt/type :Action :adt/variant :action/rename-symbol
                             :qn "x/a" :new-name "b"}
                    :snapshot {"/a.clj" "old"}})]
      (store/append-commit! c)
      (is (= inv-act (:commit/inverse-action (store/load-commit "rc1"))))))
  (testing "commits written before the column (nil edn) load with nil inverse-action"
    (let [c (alog/make-commit {:id "rc2" :parent-id nil :timestamp #inst "2026-02-03"
                               :patch (rf "x/a" "/a.clj" "1")})]
      (store/append-commit! c)
      (is (nil? (:commit/inverse-action (store/load-commit "rc2")))))))

(deftest merge-parent-round-trips
  (testing "the second parent (CARTO-RBT-A3, norm 004) survives the EDN store round-trip"
    (let [p (rf "x/a" "/a.clj" "1")
          c (alog/make-commit
             {:id "mc1" :parent-id "target-tip" :merge-parent-id "source-tip"
              :timestamp #inst "2026-03-03" :patch p :inverse p
              :snapshot {"/a.clj" "old"}})]
      (store/append-commit! c)
      (let [rt (store/load-commit "mc1")]
        (is (= "target-tip" (:commit/parent-id rt)) "first parent = target tip")
        (is (= "source-tip" (:commit/merge-parent-id rt)) "second parent round-trips"))))
  (testing "ordinary + pre-norm-004 commits load with nil merge-parent (empty-string + missing both collapse)"
    (let [c (alog/make-commit {:id "mc2" :parent-id nil :timestamp #inst "2026-02-03"
                               :patch (rf "x/a" "/a.clj" "1")})]
      (store/append-commit! c)
      (is (nil? (:commit/merge-parent-id (store/load-commit "mc2")))))))

(deftest named-refs-crud
  (testing "set-ref!/ref-commit-id/ref-exists?/list-refs/delete-ref! round-trip an arbitrary ref"
    (is (false? (store/ref-exists? "feature")))
    (is (nil? (store/ref-commit-id "feature")) "absent ref => nil")
    (store/set-ref! "feature" "c9")
    (is (true? (store/ref-exists? "feature")))
    (is (= "c9" (store/ref-commit-id "feature")))
    (is (= {"feature" "c9"} (store/list-refs)))
    (store/set-ref! "feature" "c10")
    (is (= "c10" (store/ref-commit-id "feature")) "idempotent upsert moves the ref")
    (store/delete-ref! "feature")
    (is (false? (store/ref-exists? "feature")))
    (is (nil? (store/ref-commit-id "feature")) "deleted ref => nil")))

(deftest head-via-named-ref-and-legacy-fallback
  (let [p  (rf "x/a" "/a.clj" "1")
        c1 (alog/make-commit {:id "h1" :parent-id nil  :timestamp #inst "2026-04-01" :patch p})
        c2 (alog/make-commit {:id "h2" :parent-id "h1" :timestamp #inst "2026-04-02" :patch p})]
    (store/append-commit! c1)
    (store/append-commit! c2)
    (testing "set-head! writes the \"HEAD\" ref; head-commit reads it"
      (store/set-head! "h1")
      (is (= "h1" (store/ref-commit-id "HEAD")) "HEAD is just a named ref")
      (is (= "h1" (:commit/id (store/head-commit)))))
    (testing "legacy :log/head resolves HEAD only when no \"HEAD\" ref exists yet"
      (store/delete-ref! "HEAD")
      (is (false? (store/ref-exists? "HEAD")))
      (store/transact! [{:log/head "singleton" :log/head-commit-id "h2"}])
      (is (= "h2" (:commit/id (store/head-commit))) "falls back to legacy :log/head singleton"))
    (testing "a present \"HEAD\" ref is authoritative over a stale legacy pointer"
      (store/set-head! "h1")
      (is (= "h1" (:commit/id (store/head-commit))) "named ref wins over legacy"))
    (testing "an explicit empty HEAD ref reads as empty, NOT the stale legacy pointer"
      (store/set-head! nil)
      (is (true? (store/ref-exists? "HEAD")))
      (is (nil? (store/head-commit)) "unborn HEAD ref => nil even with a legacy row present"))))

;; =============================================================================
;; commit! / undo / redo — byte-exact round-trip
;; =============================================================================

(deftest commit-undo-redo-byte-exact
  (let [path   (tmp-file "(ns foo)\n\n(defn g [] 1)\n")
        before (slurp path)
        ctx    {:file-of {"foo/g" path}}
        cres   (commit/commit! (vd (rf "foo/g" path "(defn g [] 2)")
                                   (rf "foo/g" path "(defn g [] 1)") "foo/g") ctx)]
    (is (r/ok? cres))
    (is (str/includes? (slurp path) "2)"))
    (let [after-commit (slurp path)
          ures         (undo/undo ctx)]
      (is (r/ok? ures))
      (is (= :inverse (:via (:ok ures))))
      (is (= before (slurp path)) "undo restores the file byte-exact via the inverse patch")
      (let [rres (undo/redo ctx)]
        (is (r/ok? rres))
        (is (= after-commit (slurp path)) "redo re-applies the forward patch")))))

(deftest multi-caller-rename-undo-byte-exact
  (testing "a rename across a def + multiple caller sites in another file round-trips
            byte-exact through commit!/undo/redo — the inverse patch restores EVERY
            caller site, not just the def (AA-RENAME-INVERSE: no dangling callers).
            Hand-built multi-file concat patch, snapshot-inverse path — no live carto KG."
    (let [defp    (tmp-file "(ns foo)\n\n(defn g [] 1)\n")
          callp   (tmp-file "(ns bar (:require [foo]))\n\n(defn use1 [] (foo/g))\n\n(defn use2 [] (foo/g))\n")
          def0    (slurp defp)
          call0   (slurp callp)
          ctx     {:file-of {"foo/g" defp "foo/h" defp "bar/use1" callp "bar/use2" callp}}
          fwd     (patch/concat-patch
                   (rf "foo/g"    defp  "(defn h [] 1)")
                   (rf "bar/use1" callp "(defn use1 [] (foo/h))")
                   (rf "bar/use2" callp "(defn use2 [] (foo/h))"))
          inv     (patch/concat-patch
                   (rf "foo/h"    defp  "(defn g [] 1)")
                   (rf "bar/use1" callp "(defn use1 [] (foo/g))")
                   (rf "bar/use2" callp "(defn use2 [] (foo/g))"))
          verdict {:patch fwd :inverse inv :law {:ok? true}
                   :action {:adt/type :Action :adt/variant :action/rename-symbol
                            :qn "foo/g" :new-name "h"}
                   :conformal-delta {}}
          cres    (commit/commit! verdict ctx)]
      (is (r/ok? cres))
      (is (str/includes? (slurp defp) "(defn h [] 1)") "def renamed g->h")
      (is (= 2 (count (re-seq #"foo/h" (slurp callp)))) "both caller sites updated to foo/h")
      (is (not (str/includes? (slurp callp) "foo/g")) "no caller site left referencing foo/g")
      (let [after-def  (slurp defp)
            after-call (slurp callp)
            ures       (undo/undo ctx)]
        (is (r/ok? ures))
        (is (= :inverse (:via (:ok ures))))
        (is (= def0 (slurp defp)) "undo restores the def file byte-exact")
        (is (= call0 (slurp callp)) "undo restores EVERY caller site byte-exact")
        (let [rres (undo/redo ctx)]
          (is (r/ok? rres))
          (is (= after-def (slurp defp)) "redo re-applies the rename to the def")
          (is (= after-call (slurp callp)) "redo re-applies the rename to all callers"))))))

(deftest reverse-rename-undo-falls-back-loudly-byte-exact
  (testing "when a rename commit's inverse-action can't re-lower (no carto ctx),
            undo LOUDLY falls back to the byte-exact inverse patch — the triple
            guarantee holds and :reverse-action is never falsely claimed (F2c).
            resolve-ctx is stubbed so no live carto/datalevin store is touched."
    (with-redefs [rc/resolve-ctx (fn [_] {})] ;; empty ctx -> rename can't lower -> no patch
      (let [path   (tmp-file "(ns foo)\n\n(defn g [] 1)\n")
            before (slurp path)
            ctx    {:file-of {"foo/g" path}}
            verdict {:patch    (rf "foo/g" path "(defn g [] 2)")
                     :inverse  (rf "foo/g" path "(defn g [] 1)")
                     :inverse-action {:adt/type :Action :adt/variant :action/rename-symbol
                                      :qn "foo/g" :new-name "g0"}
                     :law {:ok? true}
                     :action {:adt/type :Action :adt/variant :action/rename-symbol
                              :qn "foo/g" :new-name "g"}
                     :conformal-delta {}}
            cres   (commit/commit! verdict ctx)
            after  (slurp path)
            ures   (undo/undo ctx)]
        (is (r/ok? cres))
        (is (str/includes? after "(defn g [] 2)") "forward patch applied")
        (is (r/ok? ures))
        (is (= :inverse (:via (:ok ures)))
            "re-lower yielded no patch -> fell back to the inverse patch, not :reverse-action")
        (is (= before (slurp path)) "undo restores the file byte-exact regardless")))))

(deftest reverse-rename-undo-relowers-against-live-territory
  (testing "when the inverse-action re-lowers to a patch, undo applies that
            reverse-rename (via :reverse-action) — NOT the frozen snapshot. The
            re-lowering reads the CURRENT form (stubbed here via :lowered), which
            is what lets it survive post-commit edits a snapshot would clobber (F2c)."
    (let [path   (tmp-file "(ns foo)\n\n(defn g [] 1)\n")
          before (slurp path)
          ctx    {:file-of {"foo/g" path}}
          ;; forward renames g->h on disk
          fwd    (rf "foo/g" path "(defn h [] 1)")
          ;; stub resolve-ctx so the inverse rename (h->g) lowers to a real patch
          ;; without touching any live carto/datalevin store
          stub   (fn [{:keys [qn]}]
                   (if (= qn "foo/h")
                     {:lowered {"foo/h" (rf "foo/h" path "(defn g [] 1)")}
                      :source  {"foo/h" "(defn h [] 1)"}
                      :file-of {"foo/h" path}}
                     {}))]
      (with-redefs [rc/resolve-ctx stub]
        (let [verdict {:patch    fwd
                       :inverse  (rf "foo/g" path "(defn SHOULD-NOT-RUN [] 0)")
                       :inverse-action {:adt/type :Action :adt/variant :action/rename-symbol
                                        :qn "foo/h" :new-name "g"}
                       :law {:ok? true}
                       :action {:adt/type :Action :adt/variant :action/rename-symbol
                                :qn "foo/g" :new-name "h"}
                       :conformal-delta {}}
              cres   (commit/commit! verdict ctx)
              after  (slurp path)
              ures   (undo/undo ctx)]
          (is (r/ok? cres))
          (is (str/includes? after "(defn h [] 1)") "forward rename applied")
          (is (r/ok? ures))
          (is (= :reverse-action (:via (:ok ures)))
              "undo took the re-lowered reverse-rename, not the frozen inverse patch")
          (is (= before (slurp path)) "the live reverse-rename restored the original")
          (is (not (str/includes? (slurp path) "SHOULD-NOT-RUN"))
              "the stale snapshot patch was NOT applied"))))))

;; =============================================================================
;; commit! KG-conformality refresh (AA-COMMIT-KG-REFRESH)
;; =============================================================================

(deftest commit-refreshes-carto-kg-for-touched-files
  (testing "commit! re-scans the patch's touched files (scope present) so the
            snippet index + caller edges follow the change on disk — the fix
            that lets a later undo re-lowering resolve CURRENT callers."
    (let [path (tmp-file "(ns foo)\n\n(defn g [] 1)\n")
          spy  (atom [])
          ctx  {:file-of {"foo/g" path} :scope "test-scope"}]
      (with-redefs [scan/scan-files! (fn [m] (swap! spy conj m) {:snippets 1 :edges 0})]
        (let [cres (commit/commit! (vd (rf "foo/g" path "(defn g [] 2)")
                                       (rf "foo/g" path "(defn g [] 1)") "foo/g") ctx)]
          (is (r/ok? cres))
          ;; The behaviour-iso oracle also rescans changed files for its post-graph,
          ;; so assert the commit's OWN refresh happened (right scope + file) rather
          ;; than an exact call count.
          (is (some #(= {:scope "test-scope" :files [path]}
                        (select-keys % [:scope :files]))
                    @spy)
              "commit re-scanned the touched file under the commit scope"))))))

(deftest commit-kg-refresh-is-best-effort
  (testing "the commit's OWN post-apply KG refresh is advisory — it never fails the commit"
    (let [path (tmp-file "(ns foo)\n\n(defn g [] 1)\n")
          ctx  {:file-of {"foo/g" path} :scope "test-scope"}]
      ;; Two different roles ride on scan-files!: the iso gate's PRE-verification
      ;; rescan, which is load-bearing, and this POST-apply refresh, which is not.
      ;; Stub them apart — a stub on the shared leaf alone asserts the gate's
      ;; behaviour while claiming to assert the refresh's.
      (with-redefs [scan/scan-files!         (fn [_] {:snippets 1 :edges 0})
                    commit/refresh-carto-kg! (fn [_ _] nil)]
        (is (r/ok? (commit/commit! (vd (rf "foo/g" path "(defn g [] 2)")
                                       (rf "foo/g" path "(defn g [] 1)") "foo/g") ctx))
            "commit succeeds despite the KG refresh reporting failure")))))

(deftest commit-refuses-when-the-iso-rescan-could-not-run
  (testing "a rescan the iso gate NEEDED and did not get is not advisory: nothing
            was compared, so the commit is refused and rolled back"
    (let [path (tmp-file "(ns foo)\n\n(defn g [] 1)\n")
          ctx  {:file-of {"foo/g" path} :scope "test-scope"}]
      ;; Two roles ride on scan-files!: the gate's rescan (broken here) and the
      ;; rollback's index recovery. Recovery is its own port; stub it apart so
      ;; this test asserts the refusal and the file restore, not the recovery
      ;; (a recovery that also fails reports :rollback-ok? false by design).
      (with-redefs [scan/scan-files! (fn [_] (throw (ex-info "boom" {})))]
        (binding [patch-apply/*restore-index!*
                  (fn [files _scope] {:certified-files (set files)})]
          (let [res (commit/commit! (vd (rf "foo/g" path "(defn g [] 2)")
                                        (rf "foo/g" path "(defn g [] 1)") "foo/g") ctx)]
            (is (r/err? res) "an unverifiable transition never commits")
            (is (= :verify-failed (:error res)))
            (is (= :iso/index-not-refreshed (get-in res [:detail :error]))
                "and it says WHICH refusal — the index was never refreshed")
            (is (true? (:rollback-ok? res)) "the working tree is restored")
            (is (= "(ns foo)\n\n(defn g [] 1)\n" (slurp path))
                "the file is back at its pre-image")))))))

(deftest commit-without-resolvable-scope-skips-kg-refresh
  (testing "a touched file under NO project (e.g. a /tmp fixture) yields no
            derivable scope, so the re-scan is skipped rather than scanning the
            server's default project — the hermetic no-op is preserved."
    (let [path (tmp-file "(ns foo)\n\n(defn g [] 1)\n")
          spy  (atom 0)
          ctx  {:file-of {"foo/g" path}}]
      (with-redefs [scan/scan-files! (fn [_] (swap! spy inc) {})]
        (is (r/ok? (commit/commit! (vd (rf "foo/g" path "(defn g [] 2)")
                                       (rf "foo/g" path "(defn g [] 1)") "foo/g") ctx)))
        (is (zero? @spy) "no resolvable scope -> scan-files! not called")))))

(deftest commit-derives-scope-from-touched-files-when-ctx-scopeless
  (testing "when the touched file DOES resolve to a project, a scopeless commit
            derives that scope and refreshes the KG (AA-COMMIT-KG-REFRESH: a
            scopeless action_plan/commit no longer silently drifts)."
    (let [path (tmp-file "(ns foo)\n\n(defn g [] 1)\n")
          spy  (atom [])]
      ;; Stub the derivation so the fixture file 'resolves' to a project — the
      ;; wiring under test is that a nil ctx :scope still drives a scoped re-scan.
      (with-redefs [commit/files->scope (fn [_] "derived-scope")
                    scan/scan-files!    (fn [m] (swap! spy conj m) {})]
        (is (r/ok? (commit/commit! (vd (rf "foo/g" path "(defn g [] 2)")
                                       (rf "foo/g" path "(defn g [] 1)") "foo/g")
                                   {:file-of {"foo/g" path}})))
        (is (some #(= {:scope "derived-scope" :files [path]}
                      (select-keys % [:scope :files]))
                  @spy)
            "the derived scope + touched file drive the re-scan")))))

(deftest commit-rejects-uncommittable
  (is (r/err? (commit/commit! {:patch :anything :law {:ok? false}} {}))
      "law violation is not committable")
  (is (r/err? (commit/commit! {:patch nil :law {:ok? true}} {}))
      "no compiled patch is not committable"))

;; =============================================================================
;; revert — selective, commute?-gated (the partial-order capability)
;; =============================================================================

(deftest selective-revert-keeps-later-disjoint
  (let [path (tmp-file "(ns foo)\n\n(defn g [] 1)\n\n(defn h [] 10)\n")
        ctx  {:file-of {"foo/g" path "foo/h" path}}
        cA   (commit/commit! (vd (rf "foo/g" path "(defn g [] 2)")
                                 (rf "foo/g" path "(defn g [] 1)") "foo/g") ctx)
        _    (commit/commit! (vd (rf "foo/h" path "(defn h [] 20)")
                                 (rf "foo/h" path "(defn h [] 10)") "foo/h") ctx)
        rev  (undo/revert (get-in cA [:ok :commit-id]) ctx)]
    (is (r/ok? rev))
    (is (str/includes? (slurp path) "(defn g [] 1)") "target commit was reverted")
    (is (str/includes? (slurp path) "(defn h [] 20)") "the later disjoint commit was kept")
    (is (= 3 (count (store/load-log))) "revert is append-only (A, B, revert-commit)")))

(deftest selective-revert-blocked-on-conflict
  (let [path (tmp-file "(ns foo)\n\n(defn g [] 1)\n")
        ctx  {:file-of {"foo/g" path}}
        cA   (commit/commit! (vd (rf "foo/g" path "(defn g [] 2)")
                                 (rf "foo/g" path "(defn g [] 1)") "foo/g") ctx)
        _    (commit/commit! (vd (rf "foo/g" path "(defn g [] 3)")
                                 (rf "foo/g" path "(defn g [] 2)") "foo/g") ctx)
        rev  (undo/revert (get-in cA [:ok :commit-id]) ctx)]
    (is (r/err? rev))
    (is (= :conflicts (:error rev)))
    (is (seq (:blockers rev)) "the conflicting later commit is named")
    (is (str/includes? (slurp path) "(defn g [] 3)") "file is left untouched on a blocked revert")))

;; =============================================================================
;; Phase 2 — branching redo (explicit child selection on divergence)
;; =============================================================================

(defn- diverge!
  "Build a divergent redo fan-out and return {:path :ctx :a :b}. From a clean
   file: commit A (g→2), undo A; commit B (g→3), undo B. HEAD is now at root
   with TWO reverted children — A and B — both redo candidates."
  []
  (let [path (tmp-file "(ns foo)\n\n(defn g [] 1)\n")
        ctx  {:file-of {"foo/g" path}}
        cA   (commit/commit! (vd (rf "foo/g" path "(defn g [] 2)")
                                 (rf "foo/g" path "(defn g [] 1)") "foo/g") ctx)
        _    (undo/undo ctx)
        cB   (commit/commit! (vd (rf "foo/g" path "(defn g [] 3)")
                                 (rf "foo/g" path "(defn g [] 1)") "foo/g") ctx)
        _    (undo/undo ctx)]
    {:path path :ctx ctx
     :a (get-in cA [:ok :commit-id]) :b (get-in cB [:ok :commit-id])}))

(deftest linear-redo-still-resolves-single-candidate
  (testing "the non-divergent case is unchanged: one reverted child -> redo re-applies it"
    (let [path (tmp-file "(ns foo)\n\n(defn g [] 1)\n")
          ctx  {:file-of {"foo/g" path}}
          _    (commit/commit! (vd (rf "foo/g" path "(defn g [] 2)")
                                   (rf "foo/g" path "(defn g [] 1)") "foo/g") ctx)
          after (slurp path)
          _    (undo/undo ctx)
          post-undo (slurp path)
          rres (undo/redo ctx)]
      (is (= "(ns foo)\n\n(defn g [] 1)\n" post-undo) "undo left the original")
      (is (r/ok? rres))
      (is (= after (slurp path)) "single-candidate redo re-applied the forward patch"))))

(deftest redo-branches-lists-reverted-children-newest-first
  (let [{:keys [ctx a b]} (diverge!)
        res (undo/redo-branches ctx)]
    (is (r/ok? res))
    (is (= [b a] (mapv :commit/id (:branches (:ok res))))
        "both reverted siblings surface, newest (B) first")
    (is (= #{:redo-candidate} (into #{} (map :adt/type) (:branches (:ok res))))
        "each branch is a closed :redo-candidate descriptor")
    (is (nil? (:head (:ok res))) "HEAD is at the root after the divergent undos")))

(deftest ambiguous-redo-returns-options-instead-of-guessing
  (let [{:keys [path ctx a b]} (diverge!)
        before (slurp path)
        res    (undo/redo ctx)]
    (is (r/err? res))
    (is (= :ambiguous-redo (:error res)))
    (is (= #{a b} (into #{} (map :commit/id) (:branches res)))
        "the error carries every divergent option")
    (is (= before (slurp path)) "ambiguous redo is a no-op on disk — it never guessed")))

(deftest redo-to-selects-a-specific-branch
  (let [{:keys [path ctx b]} (diverge!)
        res (undo/redo-to b ctx)]
    (is (r/ok? res))
    (is (= b (:redone (:ok res))))
    (is (= b (:head (:ok res))) "HEAD advanced to the chosen child")
    (is (str/includes? (slurp path) "(defn g [] 3)") "B's forward patch was applied")
    (is (not (str/includes? (slurp path) "(defn g [] 2)")) "A's branch was NOT applied")
    (is (= b (:commit/id (store/head-commit))) "HEAD persisted to the store")))

(deftest redo-to-rejects-a-non-candidate-loudly
  (let [{:keys [path ctx a b]} (diverge!)
        ;; advance to B; now A is a reverted child of the ROOT, not of HEAD=B
        _      (undo/redo-to b ctx)
        after  (slurp path)
        res    (undo/redo-to a ctx)]
    (is (r/err? res))
    (is (= :not-a-redo-candidate (:error res)))
    (is (= b (:head res)) "the error names the live HEAD")
    (is (empty? (:branches res)) "B has no reverted children -> no candidates offered")
    (is (= after (slurp path)) "a rejected redo-to is a no-op on disk")
    (is (str/includes? (slurp path) "(defn g [] 3)") "HEAD=B's content untouched")))

;; =============================================================================
;; Phase 2 — off-branch checkout via merge-base walk (cross-branch HEAD move)
;; =============================================================================

(defn- fork!
  "Build a forked history sharing a base and return {:path :ctx :base :a :b}.
   From a clean file with g and h:
     commit BASE (g→2); HEAD=BASE
     commit A    (g→3) on BASE; undo A   — A is a reverted child of BASE
     commit B    (h→20) on BASE; HEAD=B  — B is the live tip
   merge-base(B,A) = BASE. A and B diverge: A is NOT an ancestor of B and v.v.,
   so `checkout A` must walk to BASE (undo B) then replay forward to A."
  []
  (let [path (tmp-file "(ns foo)\n\n(defn g [] 1)\n\n(defn h [] 10)\n")
        ctx  {:file-of {"foo/g" path "foo/h" path}}
        base (commit/commit! (vd (rf "foo/g" path "(defn g [] 2)")
                                 (rf "foo/g" path "(defn g [] 1)") "foo/g") ctx)
        cA   (commit/commit! (vd (rf "foo/g" path "(defn g [] 3)")
                                 (rf "foo/g" path "(defn g [] 2)") "foo/g") ctx)
        _    (undo/undo ctx)
        cB   (commit/commit! (vd (rf "foo/h" path "(defn h [] 20)")
                                 (rf "foo/h" path "(defn h [] 10)") "foo/h") ctx)]
    {:path path :ctx ctx
     :base (get-in base [:ok :commit-id])
     :a (get-in cA [:ok :commit-id]) :b (get-in cB [:ok :commit-id])}))

(deftest checkout-off-branch-walks-to-merge-base-then-replays
  (testing "HEAD=B, target=A on a divergent line: checkout undoes B back to the
            merge-base (BASE) and replays forward to A — the cross-branch move
            vim's total-order undo cannot express"
    (let [{:keys [path ctx base a b]} (fork!)
          res (undo/checkout a ctx)]
      (is (r/ok? res))
      (is (= :checkout/rebased (:adt/variant (:ok res))) "closed off-branch outcome variant")
      (is (= a (:head (:ok res))) "HEAD landed on the off-branch target")
      (is (= base (:merge-base (:ok res))) "walked through the shared ancestor, not the root")
      (is (= [b] (:undone (:ok res))) "only B (above the merge-base) was undone")
      (is (= [a] (:redone (:ok res))) "only A was replayed forward from the merge-base")
      (is (str/includes? (slurp path) "(defn g [] 3)") "A's forward patch is now on disk")
      (is (str/includes? (slurp path) "(defn h [] 10)") "B's change was rolled back to BASE")
      (is (= a (:commit/id (store/head-commit))) "HEAD persisted to the store"))))

(deftest checkout-off-branch-is-reversible
  (testing "after the merge-base walk to A, a checkout back to B restores B's tip
            (the walk is itself just two more line moves)"
    (let [{:keys [path ctx base a b]} (fork!)
          _   (undo/checkout a ctx)
          res (undo/checkout b ctx)]
      (is (r/ok? res))
      (is (= :checkout/rebased (:adt/variant (:ok res))))
      (is (= base (:merge-base (:ok res))))
      (is (= b (:head (:ok res))))
      (is (str/includes? (slurp path) "(defn h [] 20)") "B's change is back on disk")
      (is (str/includes? (slurp path) "(defn g [] 2)") "A's g→3 was rolled back to BASE"))))

(deftest checkout-disjoint-history-stays-off-branch
  (testing "two commits under DISTINCT roots share no ancestor -> no merge-base
            -> :off-branch with :no-merge-base, never a wrong walk"
    (let [p1 (rf "x/a" "/a.clj" "1")
          p2 (rf "x/b" "/b.clj" "1")
          r1 (alog/make-commit {:id "root1" :parent-id nil :timestamp #inst "2026-01-01"
                                :patch p1 :inverse p1})
          r2 (alog/make-commit {:id "root2" :parent-id nil :timestamp #inst "2026-01-02"
                                :patch p2 :inverse p2})]
      (store/append-commit! r1)
      (store/append-commit! r2)
      (store/set-head! "root2")
      (let [res (undo/checkout "root1" {})]
        (is (r/err? res))
        (is (= :off-branch (:error res)))
        (is (= :no-merge-base (:reason res)) "named the genuinely disjoint case")))))

;; =============================================================================
;; Phase 3 seed — pure touched-qns (foundation for :commit/touches-qn KG edges)
;; =============================================================================

(deftest touched-qns-collects-form-anchored-qns
  (testing "touched-qns reads the qn off each form-anchored op, distinct, no nils;
            file-anchored ops (insert/create-file) contribute nothing — the pure
            basis for the Phase-3 commit↔qn KG edges"
    (is (= ["foo/g"] (commit/touched-qns (rf "foo/g" "/a.clj" "1")))
        "a single replace-form yields its qn")
    (let [concat-p (patch/carto-patch
                    :patch/concat
                    {:patches [(rf "foo/g" "/a.clj" "1")
                               (rf "foo/h" "/a.clj" "2")
                               (rf "foo/g" "/a.clj" "3")        ;; dup qn collapses
                               (patch/carto-patch :patch/insert-form
                                                  {:file "/a.clj" :new-body "(def x 1)"})]})]
      (is (= ["foo/g" "foo/h"] (commit/touched-qns concat-p))
          "distinct form qns across a concat; insert-form (no qn) drops out"))
    (is (= [] (commit/touched-qns (patch/carto-patch :patch/insert-form
                                                     {:file "/a.clj" :new-body "(def x 1)"})))
        "a purely file-anchored patch touches no qn")))

(deftest checkout-in-line-cases-unchanged
  (testing "the ancestor (undo) and descendant (replay) arms still resolve
            without invoking the merge-base walk"
    (let [path (tmp-file "(ns foo)\n\n(defn g [] 1)\n")
          ctx  {:file-of {"foo/g" path}}
          c1   (commit/commit! (vd (rf "foo/g" path "(defn g [] 2)")
                                   (rf "foo/g" path "(defn g [] 1)") "foo/g") ctx)
          c2   (commit/commit! (vd (rf "foo/g" path "(defn g [] 3)")
                                   (rf "foo/g" path "(defn g [] 2)") "foo/g") ctx)
          id1  (get-in c1 [:ok :commit-id])
          id2  (get-in c2 [:ok :commit-id])
          back (undo/checkout id1 ctx)]
      (is (r/ok? back))
      (is (nil? (:adt/variant (:ok back))) "the in-line undo arm is not the off-branch variant")
      (is (str/includes? (slurp path) "(defn g [] 2)") "checked out the ancestor")
      (let [fwd (undo/checkout id2 ctx)]
        (is (r/ok? fwd))
        (is (str/includes? (slurp path) "(defn g [] 3)") "replayed forward to the descendant")))))
