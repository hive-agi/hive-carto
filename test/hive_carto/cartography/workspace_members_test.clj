;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.workspace-members-test
  "A workspace is a PARENT OF SCOPES.

   Pinned here, each against a real directory tree:
     bound       a scope never walks, stores or hash-tracks a member's file
     migrate     rows the parent already holds for member files leave only
                 once the member's own scope holds them (copy-then-deconfigure)
     invalidate  a `.hive-project.edn` appearing drops the scope caches at
                 once, not one scan later
     fan-out     `:type :workspace` expands to its members, any language"
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.baseline.polyglot :as pg]
            [hive-carto.cartography.handlers.auto :as auto]
            [hive-carto.cartography.handlers.scope-expand :as scope-expand]
            [hive-carto.cartography.members :as members]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.hashes :as hashes]
            [hive-carto.cartography.scan.polyglot.pipeline :as pipeline]
            [hive-carto.cartography.scan.tags :as tags]
            [hive-carto.cartography.scope :as scope]))

;; =============================================================================
;; Fixture: a bookstore-shaped workspace
;; =============================================================================
;;
;;   ws/                         .hive-project.edn {:project-id "ws" :type :workspace}
;;     tools.go                  the workspace's OWN file
;;     svc-a/                    member "svc-a"
;;       internal/domain/ports.go
;;       inner/                  member "inner" — nested in a member, not topmost
;;     group/                    no manifest: a plain directory
;;       svc-b/                  member "svc-b"
;;         internal/domain/ports.go
;;     node_modules/pkg/         carries a manifest, but is vendored
;;     same/                     re-declares "ws": a copy, not a member

(def ^:dynamic *ws* nil)

(defn- write! [root rel content]
  (let [f (io/file root rel)]
    (io/make-parents f)
    (spit f content)
    (.getAbsolutePath f)))

(defn- manifest! [root rel m]
  (write! root (str rel (when (seq rel) "/") ".hive-project.edn") (pr-str m)))

(defn- delete-tree! [^java.io.File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)] (delete-tree! c)))
  (.delete f))

(defn- build-ws! []
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                       "carto-ws" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (manifest! root "" {:project-id "ws" :type :workspace})
    (write! root "tools.go" "package main\n")
    (manifest! root "svc-a" {:project-id "svc-a"})
    (write! root "svc-a/internal/domain/ports.go" "package domain\n")
    (manifest! root "svc-a/inner" {:project-id "inner"})
    (write! root "svc-a/inner/x.go" "package inner\n")
    (write! root "group/readme.md" "# group\n")
    (manifest! root "group/svc-b" {:project-id "svc-b"})
    (write! root "group/svc-b/internal/domain/ports.go" "package domain\n")
    (manifest! root "node_modules/pkg" {:project-id "vendored"})
    (manifest! root "same" {:project-id "ws"})
    (write! root "same/copy.go" "package same\n")
    (.getAbsolutePath root)))

(use-fixtures :each
  (fn [t]
    (let [root (build-ws!)]
      ;; Never reach the host project tree: with hive-mcp on the classpath the
      ;; fan-out below rescans the GLOBAL tree, first on this temp fixture and
      ;; then on the whole workspace. The disk
      ;; walk alone answers the members.
      (try (binding [*ws* root
                     scope-expand/*project-tree-resolver* (constantly nil)]
             (t))
           (finally (delete-tree! (io/file root)))))))

(defn- p [rel] (str *ws* "/" rel))

;; =============================================================================
;; Collect: member discovery
;; =============================================================================

(deftest member-roots-are-the-topmost-nested-declarations
  (is (= [{:dir (p "group/svc-b") :project-id "svc-b"}
          {:dir (p "svc-a")       :project-id "svc-a"}]
         (members/member-roots *ws*))
      "svc-a/inner is bounded by svc-a; node_modules is vendored; `same` re-declares ws")
  (testing "a member sees its own members"
    (is (= [{:dir (p "svc-a/inner") :project-id "inner"}]
           (members/member-roots (p "svc-a")))))
  (testing "a leaf project has none, and a missing dir answers [] rather than throwing"
    (is (= [] (members/member-roots (p "group/svc-b"))))
    (is (= [] (members/member-roots (p "does-not-exist"))))))

(deftest member-filters-are-pure-and-prefix-safe
  (let [roots [{:dir "/w/svc-a" :project-id "svc-a"}]]
    (is (= ["/w/svc-a/x.go"] (members/resident-paths roots ["/w/svc-a/x.go" "/w/svc-ab/y.go" "/w/z.go"]))
        "svc-ab is a sibling that merely shares a prefix")
    (is (= [{:file "svc-ab/y.go"} {:file "/w/z.go"}]
           (members/outside-members "/w" roots :file
                                    [{:file "svc-a/x.go"} {:file "svc-ab/y.go"} {:file "/w/z.go"}]))
        "relative and absolute spellings are both judged")
    (is (= [{:file "a"}] (members/outside-members "/w" [] :file [{:file "a"}]))
        "no members, nothing dropped")))

;; =============================================================================
;; Bound: walk, store, hashes
;; =============================================================================

(deftest the-staleness-walk-never-enters-a-member
  (is (= #{(p "tools.go") (p "same/copy.go")}
         (pg/walk-exts *ws* #{"go"}))
      "siblings' edits can no longer make the workspace stale")
  (is (= #{(p "svc-a/internal/domain/ports.go")}
         (pg/walk-exts (p "svc-a") #{"go"}))
      "the member walks itself, minus ITS member"))

(deftest the-store-drops-member-outlines-so-qns-cannot-collide
  (let [outlines [{:file "tools.go"}
                  {:file "svc-a/internal/domain/ports.go"}
                  {:file "group/svc-b/internal/domain/ports.go"}]]
    (is (= [{:file "tools.go"}]
           (pipeline/drop-member-outlines *ws* (members/member-roots *ws*) outlines))
        "two `internal/domain/ports.go` never reach the workspace's store")))

(defn- hash-row [path sha]
  {:id   (str "id:" path)
   :tags [tags/carto-tag tags/polyglot-hash-tag (tags/file-path-tag path) (tags/sha-tag sha)]})

(deftest a-member-files-hash-row-is-disowned-not-deleted
  (let [deleted (atom #{})
        store   {:query   (fn [_] [(hash-row "/w/own.go" "s1")
                                   (hash-row "/w/svc-a/m.go" "s2")
                                   (hash-row "/w/gone.go" "s3")])
                 :add!    (fn [_] nil)
                 :delete! (fn [id] (swap! deleted conj id))
                 :exists? (fn [fp] (not= fp "/w/gone.go"))}
        summary (hashes/store-hashes!* store {"/w/own.go" "s1"} "ws"
                                       {:hash-tag        tags/polyglot-hash-tag
                                        :migrate-legacy? false
                                        :disowned?       #(str/starts-with? % "/w/svc-a/")})]
    (is (= #{"id:/w/svc-a/m.go" "id:/w/gone.go"} @deleted))
    (is (= #{"/w/gone.go"} (:deleted-paths summary))
        "only a file PROVEN gone may drive a form reap")
    (is (= #{"/w/svc-a/m.go"} (:disowned-paths summary)))
    (is (= 1 (:disowned summary)))
    (is (= 0 (:preserved summary))))
  (testing "a throwing predicate keeps the row"
    (let [deleted (atom #{})]
      (hashes/store-hashes!* {:query   (fn [_] [(hash-row "/w/a.go" "s")])
                              :add!    (fn [_] nil)
                              :delete! (fn [id] (swap! deleted conj id))
                              :exists? (fn [_] true)}
                             {} "ws"
                             {:hash-tag tags/polyglot-hash-tag :migrate-legacy? false
                              :disowned? (fn [_] (throw (ex-info "boom" {})))})
      (is (empty? @deleted)))))

;; =============================================================================
;; Migrate: copy-then-deconfigure
;; =============================================================================

(deftest member-rows-leave-only-once-the-member-holds-them
  (let [swept (atom [])
        r     (scan/reap-member-files!
               "ws" "/w"
               {:list-fn         (fn [pid] (is (= "ws" pid))
                                   ["/w/tools.go" "/w/svc-a/p.go" "/w/svc-a/q.go" "/w/svc-b/p.go"])
                :roots-fn        (fn [_] [{:dir "/w/svc-a" :project-id "svc-a"}
                                          {:dir "/w/svc-b" :project-id "svc-b"}])
                :member-files-fn {"svc-a" ["/w/svc-a/p.go"] "svc-b" []}
                :sweep-fn        (fn [pid paths] (swap! swept conj [pid (vec paths)])
                                   {:retracted 4 :retracted-ids ["r1"]})
                :edges-fn        (fn [_ ids] (is (= ["r1"] ids)) {:retracted 7})})]
    (is (= [["ws" ["/w/svc-a/p.go"]]] @swept)
        "only the copied file moves; the workspace's own file is never considered")
    (is (= {:member-files 1 :pending-member-files 2 :pending-members ["svc-a" "svc-b"]
            :retracted 4 :edges-retracted 7}
           r)))
  (testing "no members: the index is never read"
    (is (= {:member-files 0 :pending-member-files 0 :pending-members []
            :retracted 0 :edges-retracted 0}
           (scan/reap-member-files! "ws" "/w"
                                    {:list-fn  (fn [_] (throw (ex-info "must not list" {})))
                                     :roots-fn (fn [_] [])
                                     :sweep-fn (fn [& _] (throw (ex-info "must not sweep" {})))})))))

;; =============================================================================
;; Invalidate: a declaration takes effect on the NEXT resolution
;; =============================================================================

(deftest a-new-manifest-drops-the-scope-caches-immediately
  (let [svc (p "group/svc-c")]
    (.mkdirs (io/file svc))
    (is (= "ws" (scope/ancestor-project-id svc)) "undeclared: the workspace answers")
    (scope/cached-project-dir "svc-c" (constantly nil))
    (is (contains? (scope/project-dir-cache-snapshot) "svc-c") "a proven miss is cached")
    (manifest! (io/file svc) "" {:project-id "svc-c"})
    (is (= "svc-c" (scope/ancestor-project-id svc)) "the declaration wins at once")
    (is (not (contains? (scope/project-dir-cache-snapshot) "svc-c"))
        "the cached miss is gone without any scan completing")))

(deftest manifest-listeners-hear-the-change
  (let [heard (atom 0)
        svc   (p "group/svc-d")]
    (try
      (scope/add-manifest-listener! ::probe #(swap! heard inc))
      (.mkdirs (io/file svc))
      (scope/ancestor-project-id svc)
      (is (zero? @heard) "first sighting is not a change")
      (manifest! (io/file svc) "" {:project-id "svc-d"})
      (scope/ancestor-project-id svc)
      (is (= 1 @heard))
      (finally (scope/remove-manifest-listener! ::probe)))))

;; =============================================================================
;; Fan-out: the workspace stands for its members
;; =============================================================================

(deftest a-workspace-expands-to-every-member-of-any-language
  (is (= #{"svc-a" "inner" "svc-b"}
         (set (scope-expand/workspace-members *ws*)))
      "Go members count; the vendored and the re-declared copies do not")
  (is (nil? (scope-expand/workspace-members (p "svc-a"))) "a member is not a container")
  (testing "reads opt in through :scopes"
    (let [v (scope-expand/expand-read-scopes [*ws* "other" "svc-a"])]
      (is (= *ws* (first v)))
      (is (= #{"svc-a" "svc-b" "inner"} (set (subvec v 1 4))))
      (is (= ["other"] (subvec v 4)) "the rest keeps its order, duplicates dropped"))))

(deftest auto-fans-out-serially-and-reports-a-live-run
  (let [ran   (promise)
        gate  (promise)
        calls (atom [])
        run!  (fn [_ m] @gate (swap! calls conj m) (when (= m "b") (deliver ran true)) {:scope m})
        fan   #'auto/fan-out-workspace!
        first-resp  (fan run! {} "ws-x" ["a" "b"])
        second-resp (fan run! {} "ws-x" ["a" "b"])]
    (is (= :workspace (:strategy first-resp)))
    (is (str/includes? (:text first-resp) "\"started\""))
    (is (str/includes? (:text second-resp) "\"running\"") "one run per workspace at a time")
    (deliver gate true)
    (is (true? (deref ran 5000 false)))
    (is (= ["a" "b"] @calls) "members run one at a time, in order")))
