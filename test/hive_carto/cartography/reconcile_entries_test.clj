;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.reconcile-entries-test
  "reconcile.entries: retract stale carto form-index snippet rows on sync.

   Two stale cases, one reconciliation:
   - whole-file deletion  -> keep-qns #{}   -> retract every qn of the ns
   - renamed/deleted form -> keep-qns = current outline -> retract vanished

   Bridges are injected (stub :query-by-tags / :delete! / :file->ns) so the
   contract is exercised without the live vectordb store."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.reconcile.entries :as entries]
            [hive-carto.cartography.reconcile :as reconcile]))

;; =============================================================================
;; Stub bridges
;; =============================================================================

(defn- entry
  ([id ns-name short]
   (entry id ns-name short (str "/src/" (.replace ^String ns-name "." "/") ".clj")))
  ([id ns-name short file]
   {:id id :tags ["carto" (str "ns:" ns-name) "form:defn"
                  (str "qn:" ns-name "/" short) (str "file:" file)]}))

(defn- make-bridges
  "store: {ns-name -> [entry …]}. file->ns via `#(subs … )` from a passed map.
   Records deleted ids in `deleted`."
  [store file->ns-map deleted]
  {:query-by-tags (fn [tags _pid]
                    (let [ns-tag (some #(when (and (string? %) (.startsWith ^String % "ns:")) %) tags)
                          ns-name (some-> ns-tag (subs 3))]
                      (get store ns-name [])))
   :delete!       (fn [id] (swap! deleted conj id))
   :file->ns      (fn [f] (get file->ns-map f))})

;; =============================================================================
;; Whole-file deletion (keep-qns #{})
;; =============================================================================

(deftest whole-file-deletion-retracts-all-ns-snippets
  (testing "every snippet for a deleted file's ns is retracted"
    (let [deleted (atom [])
          store   {"demo.gone" [(entry "a" "demo.gone" "f1")
                                (entry "b" "demo.gone" "f2")]}
          bridges (make-bridges store {"/src/demo/gone.clj" "demo.gone"} deleted)
          res     (entries/retract-file-snippets! "proj" {"/src/demo/gone.clj" #{}} bridges)]
      (is (= 2 (:retracted res)) "both forms retracted")
      (is (= #{"a" "b"} (set @deleted)) "delete! called for each snippet id")
      (is (= #{"a" "b"} (set (:retracted-ids res)))))))

(deftest sweep-deleted-files-convenience-retracts-all
  (testing "sweep-deleted-files! retracts every snippet for each deleted file"
    (let [deleted (atom [])
          store   {"demo.a" [(entry "a1" "demo.a" "x")]
                   "demo.b" [(entry "b1" "demo.b" "y") (entry "b2" "demo.b" "z")]}
          bridges (make-bridges store
                                {"/src/demo/a.clj" "demo.a" "/src/demo/b.clj" "demo.b"}
                                deleted)
          res     (entries/sweep-deleted-files!
                   "proj" ["/src/demo/a.clj" "/src/demo/b.clj"] bridges)]
      (is (= 3 (:retracted res)))
      (is (= #{"a1" "b1" "b2"} (set @deleted))))))

;; =============================================================================
;; Renamed/deleted form within a live file (keep-qns = current outline)
;; =============================================================================

(deftest renamed-form-retracts-only-the-ghost
  (testing "only the vanished qn is retracted; surviving forms untouched"
    (let [deleted (atom [])
          ;; store still holds the OLD ghost `emit` plus the current forms
          store   {"demo.live" [(entry "ghost" "demo.live" "emit")       ; renamed away
                                (entry "keep1" "demo.live" "emit-stage") ; new name
                                (entry "keep2" "demo.live" "other")]}
          bridges (make-bridges store {"/src/demo/live.clj" "demo.live"} deleted)
          keep    #{"demo.live/emit-stage" "demo.live/other"}
          res     (entries/retract-file-snippets!
                   "proj" {"/src/demo/live.clj" keep} bridges)]
      (is (= 1 (:retracted res)) "exactly the ghost retracted")
      (is (= ["ghost"] @deleted) "only the renamed-away form's id deleted")
      (is (not (contains? (set @deleted) "keep1")) "new name survives")
      (is (not (contains? (set @deleted) "keep2")) "sibling survives"))))

(deftest sibling-dialect-file-not-over-retracted
  (testing "rescanning foo.clj must NOT retract foo.cljs rows of the same ns"
    (let [deleted (atom [])
          ;; one ns 'demo.dual' spans two dialect files
          store   {"demo.dual" [(entry "clj-old" "demo.dual" "gone" "/src/demo/dual.clj")
                                (entry "clj-cur" "demo.dual" "here" "/src/demo/dual.clj")
                                (entry "cljs-a"  "demo.dual" "view" "/src/demo/dual.cljs")
                                (entry "cljs-b"  "demo.dual" "sub"  "/src/demo/dual.cljs")]}
          bridges (make-bridges store {"/src/demo/dual.clj" "demo.dual"} deleted)
          ;; only the .clj file rescanned; its current outline keeps `here`
          res     (entries/retract-file-snippets!
                   "proj" {"/src/demo/dual.clj" #{"demo.dual/here"}} bridges)]
      (is (= 1 (:retracted res)) "only the vanished .clj form is retracted")
      (is (= ["clj-old"] @deleted) "the .clj ghost, and only it")
      (is (empty? (filter #{"cljs-a" "cljs-b"} @deleted))
          "sibling .cljs rows of the same ns are untouched"))))

(deftest ns-keyed-core-keeps-current-drops-vanished
  (testing "retract-stale-by-ns! keeps current outline qns, drops the rest"
    (let [deleted (atom [])
          store   {"demo.mod" [(entry "old" "demo.mod" "gone")
                               (entry "cur" "demo.mod" "here")]}
          bridges (make-bridges store {} deleted)
          res     (entries/retract-stale-by-ns!
                   "proj" {"demo.mod" #{"demo.mod/here"}} bridges)]
      (is (= 1 (:retracted res)) "only the vanished form retracted")
      (is (= ["old"] @deleted) "current form kept")))
  (testing "empty keep-qns retracts the whole ns"
    (let [deleted (atom [])
          store   {"demo.all" [(entry "a" "demo.all" "x") (entry "b" "demo.all" "y")]}
          bridges (make-bridges store {} deleted)
          res     (entries/retract-stale-by-ns! "proj" {"demo.all" #{}} bridges)]
      (is (= 2 (:retracted res)))
      (is (= #{"a" "b"} (set @deleted))))))

;; =============================================================================
;; Guards / no-ops
;; =============================================================================

(deftest empty-work-set-is-noop
  (testing "no files -> nothing queried or deleted"
    (let [deleted (atom [])
          bridges (make-bridges {} {} deleted)
          res     (entries/retract-file-snippets! "proj" {} bridges)]
      (is (= 0 (:retracted res)))
      (is (empty? @deleted)))))

(deftest nil-bridges-degrade-gracefully
  (testing "unavailable snippet store -> typed reason, never throws"
    (is (= :snippet-store-unavailable
           (:reason (entries/retract-file-snippets! "proj" {"/f.clj" #{}} nil))))
    (is (= :snippet-store-unavailable
           (:reason (entries/retract-file-snippets!
                     "proj" {"/f.clj" #{}} {:query-by-tags (fn [_ _] [])}))))))

(deftest facade-re-exports-entries
  (testing "the reconcile root re-exports the entries leaf api"
    (is (some? reconcile/retract-file-snippets!))
    (is (some? reconcile/sweep-deleted-files!))
    (let [deleted (atom [])
          store   {"demo.f" [(entry "z" "demo.f" "g" "/f.clj")]}
          bridges (make-bridges store {"/f.clj" "demo.f"} deleted)]
      (is (= 1 (:retracted (reconcile/sweep-deleted-files! "proj" ["/f.clj"] bridges))))
      (is (= ["z"] @deleted)))))

;; =============================================================================
;; Extra-path recovery — a file outside deps.edn :paths still reconciles
;; =============================================================================

(deftest extra-path-file-recovers-ns-from-the-file-tag
  (testing "when :file->ns cannot name the file (path outside the derivable
            source roots) the ns is recovered from the rows' file: tag, so the
            ghost is retracted instead of silently skipped"
    (let [file    "/proj/schemas/demo/engine/schema.clj"
          deleted (atom [])
          rows    [(entry "ghost" "demo.engine.schema" "Gone" file)
                   (entry "cur"   "demo.engine.schema" "Here" file)]
          bridges {:query-by-tags (fn [tags _pid]
                                    (if (or (some #{(str "file:" file)} tags)
                                            (some #{"ns:demo.engine.schema"} tags))
                                      rows
                                      []))
                   :delete!       (fn [id] (swap! deleted conj id))
                   ;; the pure path derivation genuinely misses this root
                   :file->ns      (fn [_] nil)}
          res     (entries/retract-file-snippets!
                   "proj" {file #{"demo.engine.schema/Here"}} bridges)]
      (is (= 1 (:retracted res))
          "the vanished form is retracted — an unnamed file is no longer dropped")
      (is (= ["ghost"] @deleted) "only the ghost id is deleted")
      (is (= ["ghost"] (:retracted-ids res))))))

(deftest unnameable-file-is-skipped-not-swept
  (testing "no path derivation AND no indexed file: row -> the file contributes
            nothing; nothing is retracted"
    (let [deleted (atom [])
          bridges {:query-by-tags (fn [_tags _pid] [])
                   :delete!       (fn [id] (swap! deleted conj id))
                   :file->ns      (fn [_] nil)}
          res     (entries/retract-file-snippets!
                   "proj" {"/nowhere/x.clj" #{}} bridges)]
      (is (= 0 (:retracted res)))
      (is (empty? @deleted)))))