;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.baseline.polyglot-test
  "The polyglot tier's staleness routing: what makes `carto auto` call the
   engine, and — more importantly — what makes it NOT.

   Two failure modes are asymmetric and both are pinned here:

     never-fresh  a tracked extension the engine does not actually index reads
                  as `:added` on every pass, so the scope never reaches
                  :warm-fresh and every `auto` pays a full engine run. This is
                  why the warm walk calibrates from tracked paths instead of a
                  hardcoded language list.
     never-runs   a pure-Clojure scope must classify :none and never spawn the
                  engine at all."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.baseline.polyglot :as pg]
            [clojure.set :as set]
            [clojure.java.shell :as shell]
            [hive-test.trifecta :as trifecta]
            [hive-carto.cartography.scan.discovery :as discovery]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.query :as query]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.entry-query :as entry-query]))

;; =============================================================================
;; Pure: extension decoding + calibration
;; =============================================================================

(deftest path-ext-is-total
  (testing "the extension is the last dot-segment of the basename, lowercased"
    (is (= "go"  (pg/path-ext "/a/b/Server.go")))
    (is (= "go"  (pg/path-ext "/a/b/Server.GO")))
    (is (= "gz"  (pg/path-ext "/a/b/archive.tar.gz")))
    (is (= "clj" (pg/path-ext "C:\\src\\core.clj")) "windows separators too"))
  (testing "nil rather than a throw for every shape that has no extension"
    (is (nil? (pg/path-ext "/a/b/Makefile")))
    (is (nil? (pg/path-ext "/a/b/.gitignore")) "a dotfile is not an extension")
    (is (nil? (pg/path-ext "/a/b/trailing.")))
    (is (nil? (pg/path-ext "")))
    (is (nil? (pg/path-ext nil)))))

(deftest calibration-reads-the-engines-own-answer
  (testing "the walk set is exactly the extensions the engine already indexed"
    (is (= #{"go" "py"}
           (pg/calibrated-exts ["/x/a.go" "/x/b.go" "/x/c.py"]))))
  (testing "Clojure extensions are refused even if a provider reports them"
    (is (= #{"go"}
           (pg/calibrated-exts ["/x/a.go" "/x/b.clj" "/x/c.cljc" "/x/d.edn"]))
        "a .clj tracked in the polyglot tier would be fought over by both legs"))
  (testing "extension-less paths contribute nothing rather than a nil member"
    (is (= #{"go"} (pg/calibrated-exts ["/x/a.go" "/x/Makefile"]))))
  (testing "no baseline means no calibrated set — the cold path handles that"
    (is (= #{} (pg/calibrated-exts [])))
    (is (= #{} (pg/calibrated-exts nil)))))

;; =============================================================================
;; Pure: classification
;; =============================================================================

(defn- classify [m] (:strategy (pg/classify m)))

(deftest classification-covers-the-four-routes
  (testing "a tracked, unchanged tier is fresh — the engine is not called"
    (is (= :warm-fresh (classify {:total-tracked 12 :changed-count 0}))))
  (testing "a tracked tier with any change is stale"
    (is (= :warm-stale (classify {:total-tracked 12 :changed-count 1}))))
  (testing "no baseline plus foreign source present is cold"
    (is (= :cold (classify {:total-tracked 0 :probe #{"/x/a.go"}}))))
  (testing "no baseline and no foreign source is :none — never an engine call"
    (is (= :none (classify {:total-tracked 0 :probe #{}}))))
  (testing "a probe that could not run is NOT read as absence of source"
    (is (= :cold (classify {:total-tracked 0 :probe nil}))
        "absence of evidence must fall through to a scan, not skip the tier")))

(deftest classification-reports-its-counts
  (let [d (pg/classify {:total-tracked 5
                        :scope "s"
                        :stale-files [{:file "a.go" :change :modified}
                                      {:file "b.go" :change :deleted}
                                      {:file "c.go" :change :added}]})]
    (is (= {:strategy :warm-stale :baseline 5 :stale 3 :deleted 1 :scope "s"} d))))

;; =============================================================================
;; The walk (real filesystem, temp tree)
;; =============================================================================

(defn- touch! [^java.io.File dir path]
  (let [f (io/file dir path)]
    (io/make-parents f)
    (spit f "x")
    f))

(defn- temp-tree!
  "A throwaway source tree: two Go files, one Clojure file, and one Go file
   buried in a directory the walk must refuse to enter."
  []
  (let [root (java.io.File/createTempFile "carto-pg-walk" "")]
    (.delete root)
    (.mkdirs root)
    (touch! root "cmd/main.go")
    (touch! root "pkg/util.go")
    (touch! root "src/core.clj")
    (touch! root "node_modules/dep/vendored.go")
    (touch! root "Makefile")
    root))

(defn- delete-tree! [^java.io.File f]
  (when (.isDirectory f) (run! delete-tree! (.listFiles f)))
  (.delete f))

(deftest the-walk-is-extension-scoped-and-skips-build-output
  (let [root (temp-tree!)]
    (try
      (let [found (pg/walk-exts (.getAbsolutePath root) #{"go"})]
        (testing "only the requested extensions come back"
          (is (= 2 (count found)))
          (is (every? #(.endsWith ^String % ".go") found)))
        (testing "vendored trees are not walked"
          (is (not-any? #(.contains ^String % "node_modules") found)
              "a vendored file the engine ignores would read as :added forever")))
      (testing "an extension set with no members is not a request to walk everything"
        (is (nil? (pg/walk-exts (.getAbsolutePath root) #{}))))
      (testing "an unwalkable scope answers nil — not-computed, not nothing-found"
        (is (nil? (pg/walk-exts "/nonexistent/carto/scope" #{"go"})))
        (is (nil? (pg/walk-exts nil #{"go"}))))
      (finally (delete-tree! root)))))

(deftest the-walk-skips-a-nested-worktree-checkout
  ;; A git worktree under .claude/worktrees is a FULL SECOND CHECKOUT of the
  ;; same project, not a vendored dependency. Walking it indexes every file
  ;; twice under ONE project-id, and since a qualified name is the identity
  ;; key and the last writer wins, the worktree copy SHADOWS the real one.
  ;; Measured on ClojureWasm, whose index carried a whole `compliance-corelib`
  ;; worktree's conformance tree as first-class forms.
  (let [root (java.io.File/createTempFile "carto-pg-worktree" "")]
    (.delete root)
    (.mkdirs root)
    (touch! root "cmd/main.go")
    (touch! root ".claude/worktrees/feature-x/cmd/main.go")
    (touch! root ".claude/settings.json")
    (try
      (let [found (pg/walk-exts (.getAbsolutePath root) #{"go"})]
        (testing "the real checkout is walked exactly once"
          (is (= 1 (count found))))
        (testing "the worktree copy is not walked"
          (is (not-any? #(.contains ^String % ".claude") found)
              "indexed, it would take the qualified name from the real file
               and every read-form and structural edit would land in a
               detached checkout"))
        (testing "the skip is .claude as a whole, not a worktrees special case"
          (is (contains? pg/ignored-dirs ".claude")
              "nothing under .claude is project source")))
      (finally (delete-tree! root)))))

(defn- git-repo-tree!
  "A real repository whose .gitignore names directories `ignored-dirs` does not.
   `.zig-cache` and `generated-src` are the shape that motivated the filter:
   build output living somewhere the static name list cannot anticipate."
  []
  (let [root (java.io.File/createTempFile "carto-pg-gitignore" "")]
    (.delete root)
    (.mkdirs root)
    (touch! root "src/main.go")
    (touch! root ".zig-cache/o/deadbeef/gen.go")
    (touch! root "generated-src/schema.go")
    (spit (io/file root ".gitignore") ".zig-cache/\ngenerated-src/\n")
    (shell/sh "git" "-C" (.getAbsolutePath root) "init" "-q")
    root))

(deftest the-walk-drops-git-ignored-files
  (testing "git is present — this suite measures a git-backed filter"
    (is (zero? (:exit (shell/sh "git" "--version")))
        "no git binary: the ignore filter cannot be measured, so this is a failure, not a skip"))
  (let [root (git-repo-tree!)
        dir  (.getAbsolutePath root)]
    (try
      (let [found (pg/walk-exts dir #{"go"})]
        (testing "only the tracked source survives"
          (is (= 1 (count found)))
          (is (every? #(.endsWith ^String % "/src/main.go") found)))
        (testing "ignored trees are dropped even though ignored-dirs never names them"
          (is (not (contains? pg/ignored-dirs ".zig-cache"))
              "fixture is vacuous if the static list already covers the directory")
          (is (not (contains? pg/ignored-dirs "generated-src")))
          (is (not-any? #(.contains ^String % ".zig-cache") found))
          (is (not-any? #(.contains ^String % "generated-src") found))))
      (testing "the oracle is asked directly"
        (let [walked (set (map #(.getAbsolutePath (io/file dir %))
                               ["src/main.go" "generated-src/schema.go"]))]
          (is (= #{(.getAbsolutePath (io/file dir "generated-src/schema.go"))}
                 (pg/git-ignored dir walked)))))
      (finally (delete-tree! root)))))

(deftest a-nested-git-boundary-and-info-exclude-are-outside-the-scope
  (let [root (git-repo-tree!)
        dir (.getAbsolutePath root)]
    (try
      (touch! root "other-checkout/.git")
      (touch! root "other-checkout/src/foreign.go")
      (touch! root "excluded/src/hidden.go")
      (spit (io/file root ".git/info/exclude") "excluded/\n")
      (is (= #{(.getAbsolutePath (io/file root "src/main.go"))}
             (pg/walk-exts dir #{"go"})))
      (finally (delete-tree! root)))))

(deftest clojure-staleness-and-scan-discovery-share-the-scope-universe
  (let [root (git-repo-tree!) dir (.getAbsolutePath root)
        own (touch! root "src/own.clj")
        foreign (touch! root "src/nested/foreign.clj")
        hidden (touch! root "src/excluded/hidden.clj")]
    (try
      (spit (io/file root "src/nested/.git") "gitdir: /missing\n")
      (spit (io/file root ".git/info/exclude") "src/excluded/\n")
      (let [paths #{(.getAbsolutePath own) (.getAbsolutePath foreign)
                    (.getAbsolutePath hidden)}]
        (is (= #{(.getAbsolutePath own)}
               (hive-carto.cartography.scan.discovery/scope-files dir paths)))
        (is (= #{(.getAbsolutePath own)}
               (set (keys (hive-carto.cartography.scan.discovery/reject-ignored
                            dir (zipmap paths (repeat "test")))))))
        (is (not-any? #(= (.getAbsolutePath foreign) (:file %))
                      (:stale-files (query/query-stale
                                      {:scope dir
                                       :stored-hashes-fn (fn [_] {(.getAbsolutePath own) "old"})
                                       :hash-fn (constantly "old")})))))
      (finally (delete-tree! root)))))

(trifecta/deftrifecta scope-universe-predicate
  hive-carto.cartography.scan.discovery/scope-file?
  {:golden-path "test/golden/scope-universe-predicate.edn"
   :apply? true
   :cases {:own ["src/core.clj" #{} #{"other"}]
           :excluded ["ignored/core.clj" #{"ignored/core.clj"} #{}]
           :boundary ["other/src/core.clj" #{} #{"other"}]
           :sibling ["other-extra/core.clj" #{} #{"other"}]}
   ;; D7: a generator over (path, boundary) PAIRS that share a stem, so the
   ;; prefix, separator and equality edges are hit, not 2-3 fixed cases.
   :gen (gen/let [stem (gen/elements ["nested" "other" "a/b"])
                  tail (gen/elements ["" "/x.clj" "-extra/x.clj" "x/y.clj" "/deep/z.clj"])
                  ign? gen/boolean]
          (let [p (str stem tail)]
            (gen/return [p (if ign? #{p} #{}) #{stem}])))
   :pred boolean?
   :num-tests 60
   :mutations [[:always-true (constantly true)] [:always-false (constantly false)]
               ;; near-miss: prefix without the "/" separator claims siblings
               [:prefix-without-separator
                (fn [path ignored boundaries]
                  (and (not (contains? ignored path))
                       (not-any? #(clojure.string/starts-with? path %) boundaries)))]
               ;; near-miss: equality only, descendants of a boundary admitted
               [:boundary-equality-only
                (fn [path ignored boundaries]
                  (and (not (contains? ignored path))
                       (not (contains? boundaries path))))]
               ;; near-miss: the ignore set is not consulted
               [:ignore-dropped
                (fn [path _ignored boundaries]
                  (not-any? #(or (= path %) (clojure.string/starts-with? path (str % "/"))) boundaries))]]})

(def ^:private oracle-root
  "A real git repository ignoring gen/, with a nested checkout at nest/
   (a .git file), created once for the collector trifecta."
  (delay
    (let [root (str (.getCanonicalFile (.toFile (java.nio.file.Files/createTempDirectory
                                                 "carto-oracle" (make-array java.nio.file.attribute.FileAttribute 0)))))]
      (clojure.java.shell/sh "git" "init" "-q" root)
      (spit (str root "/.gitignore") "gen/\n")
      (.mkdirs (java.io.File. root "nest"))
      (spit (str root "/nest/.git") "gitdir: /nowhere\n")
      root)))

(defn- rel-set
  "The collector's answer relative to the oracle root, so the golden never
   holds the temp directory."
  [owned]
  (into (sorted-set) (map #(subs % (inc (count @oracle-root)))) owned))

(defn- under [& parts] (apply str @oracle-root "/" parts))

(trifecta/deftrifecta scope-files-collector
  hive-carto.cartography.scan.discovery/scope-files
  {:golden-path "test/golden/scope-files-collector.edn"
   :apply? true
   :xf rel-set
   :cases {:empty         [@oracle-root #{}]
           :ignored       [@oracle-root #{(under "src/a.clj") (under "gen/x.clj")}]
           :mixed-in-out  [@oracle-root #{(under "src/a.clj") (under "gen/x.clj") "/tmp/elsewhere/z.clj"}]
           :sibling-root  [@oracle-root #{(under "src/a.clj") (str @oracle-root "x/src/b.clj")}]
           :nested        [@oracle-root #{(under "src/a.clj") (under "nest/src/c.clj") (under "nestx/d.clj")}]}
   :gen (gen/tuple (gen/return @oracle-root)
                   (gen/fmap set (gen/vector (gen/fmap (fn [[dir f]] (str dir f))
                                                       (gen/tuple (gen/elements [(under "src/") (under "gen/") (under "nest/")
                                                                                 (under "nestx/") (str @oracle-root "x/")
                                                                                 "/tmp/elsewhere/"])
                                                                  (gen/fmap #(str % ".clj") gen/string-alphanumeric))))))
   :pred (fn [owned] (and (set? owned)
                          (every? #(clojure.string/starts-with? % (str @oracle-root "/")) owned)
                          (not-any? #(clojure.string/starts-with? % (under "gen/")) owned)
                          (not-any? #(clojure.string/starts-with? % (under "nest/")) owned)))
   :num-tests 30
   :mutations [[:out-of-root-admitted (fn [root paths] (into (hive-carto.cartography.scan.discovery/scope-files root paths)
                                                             (remove #(clojure.string/starts-with? % (str root "/")) paths)))]
               [:fails-open (fn [root paths] (set (filter #(clojure.string/starts-with? % (str root "/")) paths)))]
               [:prefix-without-separator
                (fn [root paths] (set (filter #(and (clojure.string/starts-with? % root)
                                                    (not (clojure.string/starts-with? % (str root "/gen/")))
                                                    (not (clojure.string/starts-with? % (str root "/nest"))))
                                              paths)))]]})

(trifecta/deftrifecta scan-discovery-reject-ignored
  ;; D9 rule: the universe judges only paths UNDER the root; an out-of-root
  ;; path (an explicitly named rescan file, an out-of-root index root) is
  ;; outside its jurisdiction and kept. 5caa26f dropped it (:snippets 0 in
  ;; scan-edges-trifecta-test/scan-files-edge-shape).
  hive-carto.cartography.scan.discovery/reject-ignored
  {:golden-path "test/golden/scan-discovery-reject-ignored.edn"
   :apply? true
   :xf (comp vec sort keys)
   :cases {:empty       ["/nonexistent/carto-universe" {}]
           :in-root     ["/nonexistent/carto-universe" {"/nonexistent/carto-universe/a.clj" "a"}]
           :out-of-root ["/nonexistent/carto-universe" {"/proj/src/shop/orders.clj" "shop.orders"}]
           :sibling     ["/nonexistent/carto-universe" {"/nonexistent/carto-universe-x/b.clj" "b"}]
           :mixed       ["/nonexistent/carto-universe" {"/nonexistent/carto-universe/a.clj" "a"
                                                       "/proj/src/shop/orders.clj" "shop.orders"}]}
   :gen (gen/let [names (gen/vector (gen/elements ["a" "b" "c"]) 0 3)
                  dirs  (gen/vector (gen/elements ["/nonexistent/carto-universe/"
                                                   "/nonexistent/carto-universe-x/"
                                                   "/proj/src/"])
                                    (count names))]
          (gen/return ["/nonexistent/carto-universe"
                       (zipmap (map #(str %1 %2 ".clj") dirs names) names)]))
   :pred map?
   :num-tests 30
   :mutations [[:empty (constantly {})]
               ;; near-miss: the 5caa26f rule, the universe masks out-of-root paths
               [:drop-out-of-root (fn [root m]
                                    (into {} (filter #(.startsWith ^String (key %) (str root "/"))) m))]
               ;; near-miss: string prefix without the separator admits siblings
               ;; into the universe's jurisdiction and drops nothing else
               [:in-root-only (fn [root m]
                                (into {} (filter #(.startsWith ^String (key %) root)) m))]]})

(trifecta/deftrifecta edn-discovery-eligibility
  hive-carto.cartography.scan.discovery/discover-edn
  {:golden-path "test/golden/edn-discovery-eligibility.edn"
   :cases {:empty {:project-dir "/nonexistent/carto-universe"
                   :candidates [] :existing-file-ns {} :byte-cap? false}}
   :gen (gen/return {:project-dir "/nonexistent/carto-universe"
                     :candidates [] :existing-file-ns {} :byte-cap? false})
   :pred map?
   :num-tests 10
   :mutations [[:wrong (constantly {:wrong "x"})]]})

(deftest scan-does-not-mutate-project-descriptor
  ;; D6 witness: the production scan entry, on a temp project whose tracked
  ;; .hive-project.edn declares no :carto :source-roots, leaves the
  ;; descriptor's bytes exactly as they were (no derived roots written back).
  ;; Fails on 5345955, whose scan wrote :carto :source-roots into it.
  (let [root (str (.getCanonicalFile (.toFile (java.nio.file.Files/createTempDirectory
                                               "carto-descriptor" (make-array java.nio.file.attribute.FileAttribute 0)))))
        desc (java.io.File. root ".hive-project.edn")
        body (pr-str {:project-id (str "descriptor-" (System/nanoTime))})]
    (spit (str root "/deps.edn") (pr-str {:paths ["src" "dev"]}))
    (.mkdirs (java.io.File. root "src/demo"))
    (.mkdirs (java.io.File. root "dev"))
    (spit (str root "/src/demo/core.clj") "(ns demo.core)\n(defn f [] 1)\n")
    (spit (str root "/dev/user.clj") "(ns user)\n")
    (spit desc body)
    (try
      (let [res (hive-carto.cartography.scan/scan-project! {:scope root})]
        (is (pos? (or (:files res) 0)) "the scan really ran over the project")
        (is (= body (slurp desc)) "the tracked descriptor is byte-identical after a scan"))
      (finally
        (doseq [f (reverse (file-seq (java.io.File. root)))] (.delete ^java.io.File f))))))

(deftest scan-does-not-dirty-a-tracked-lsp-config
  ;; an earlier bug report: the same defect class as the descriptor
  ;; witness above, in the OTHER config a scan used to write. A repo that
  ;; TRACKS `.lsp/config.edn` (clojure-lsp, hive-assay roll that way) was left
  ;; dirty by every scan, which blocks a git live fast-forward and a hot
  ;; reload. Witness: the production scan entry on a temp GIT repo whose
  ;; `.lsp/config.edn` is committed leaves it byte-identical and the work-tree
  ;; clean of it.
  (let [root (str (.getCanonicalPath (.toFile (java.nio.file.Files/createTempDirectory
                                               "carto-tracked-lsp" (make-array java.nio.file.attribute.FileAttribute 0)))))
        desc (java.io.File. root ".hive-project.edn")
        cfg  (java.io.File. root ".lsp/config.edn")
        body (pr-str {:project-id (str "tracked-lsp-" (System/nanoTime))})
        git! (fn [& args]
               (let [r (apply clojure.java.shell/sh "git" "-C" root args)]
                 (when-not (zero? (:exit r))
                   (throw (ex-info "git failed" {:args args :res r})))
                 r))]
    (spit (str root "/deps.edn") (pr-str {:paths ["src"] :aliases {:test {:extra-paths ["test"]}}}))
    (.mkdirs (java.io.File. root "src/demo"))
    (.mkdirs (java.io.File. root "test"))
    (.mkdirs (java.io.File. root ".lsp"))
    (spit (str root "/src/demo/core.clj") "(ns demo.core)\n(defn f [] 1)\n")
    (spit desc body)
    (spit cfg (pr-str {:source-paths #{"src"}}))
    (git! "init" "--quiet")
    (git! "config" "user.email" "t@example.com")
    (git! "config" "user.name" "t")
    (git! "add" "deps.edn" ".hive-project.edn" ".lsp/config.edn")
    (git! "commit" "--quiet" "-m" "base")
    (try
      (let [cfg-before (slurp cfg)
            res (hive-carto.cartography.scan/scan-project! {:scope root})
            porcelain (:out (git! "status" "--porcelain"))]
        (is (pos? (or (:files res) 0)) "the scan really ran over the project")
        (is (= cfg-before (slurp cfg))
            "a tracked .lsp/config.edn is byte-identical after a scan")
        (is (= body (slurp desc)) "the tracked descriptor is byte-identical too")
        (is (not (re-find #"\.lsp/config\.edn" porcelain))
            "the scan left no tracked config dirty"))
      (finally
        (doseq [f (reverse (file-seq (java.io.File. root)))] (.delete ^java.io.File f))))))

(trifecta/deftrifecta resident-hash-projection
  hive-carto.cartography.scan.discovery/resident-hashes
  {:golden-path "test/golden/resident-hash-projection.edn"
   :apply? true
   :cases {:own [{"/root/src/a.clj" "sha"} #{} #{} "/root"]
           :boundary [{"/root/nested/a.clj" "sha"} #{} #{"nested"} "/root"]
           :sibling [{"/root/nested-a/a.clj" "sha"} #{} #{"nested"} "/root"]}
   :gen (gen/tuple (gen/return {"/root/src/a.clj" "sha"})
                   (gen/return #{}) (gen/return #{"nested"}) (gen/return "/root"))
   :pred map?
   :num-tests 10
   :mutations [[:empty (constantly {})] [:all (fn [hashes & _] hashes)]]})

(trifecta/deftrifecta resident-entry-projection
  hive-carto.cartography.scan.discovery/resident-entries
  {:golden-path "test/golden/resident-entry-projection.edn"
   :apply? true
   :cases {:owned [[{:file "own"}] #{"own"} :file]
           :foreign [[{:file "nested"}] #{"own"} :file]
           :metadata [[{:id "meta"}] #{} :file]}
   :gen (gen/tuple (gen/return [{:file "own"}])
                   (gen/return #{"own"}) (gen/return :file))
   :pred vector?
   :num-tests 10
   :mutations [[:empty (constantly [])] [:all (fn [rows & _] rows)]]})

(trifecta/deftrifecta stale-scope-universe
  hive-carto.cartography.query/query-stale
  {:golden-path "test/golden/stale-scope-universe.edn"
   :xf #(select-keys % [:total-tracked :changed-count :added-detection])
   :cases {:empty {:scope "/nonexistent/carto-universe"
                   :stored-hashes-fn (constantly {})}
           :one {:scope "/nonexistent/carto-universe"
                 :stored-hashes-fn (constantly {"/nonexistent/carto-universe/a.clj" "old"})
                 :hash-fn (constantly "old") :walk-fn (fn [_ _] #{})}}
   :gen (gen/return {:scope "/nonexistent/carto-universe"
                     :stored-hashes-fn (constantly {})})
   :pred map?
   :num-tests 10
   :mutations [[:empty (constantly {})] [:wrong (constantly {:total-tracked -1})]]})

(trifecta/deftrifecta scope-walk-boundaries
  hive-carto.cartography.baseline.polyglot/walk-exts
  {:golden-path "test/golden/scope-walk-boundaries.edn"
   :apply? true
   :xf #(if (nil? %) :unavailable (count %))
   :cases {:own [(.getAbsolutePath (temp-tree!)) #{"go"}]
           :unavailable ["/nonexistent/carto/scope" #{"go"}]}
   :gen (gen/tuple (gen/return "/nonexistent/carto/scope")
                   (gen/return #{"go"}))
   :pred #(or (nil? %) (set? %))
   :num-tests 10
   :mutations [[:no-walk (constantly nil)] [:empty-walk (constantly #{})]]})

(deftest an-unreadable-ignore-list-fails-open
  (let [root (temp-tree!)
        dir  (.getAbsolutePath root)]
    (try
      (testing "a scope outside any repository prunes nothing"
        (is (= #{} (pg/git-ignored dir #{(.getAbsolutePath (io/file dir "cmd/main.go"))})))
        (is (= 2 (count (pg/walk-exts dir #{"go"})))
            "failing closed here would starve the index of every file in a non-repo scope"))
      (testing "an empty walk never spawns the oracle"
        (is (= #{} (pg/git-ignored dir #{}))))
      (finally (delete-tree! root)))))

(deftest the-cold-probe-separates-mixed-repos-from-clojure-ones
  (let [root (temp-tree!)]
    (try
      (testing "a repo with foreign source trips the bootstrap probe"
        (is (seq (pg/walk-exts (.getAbsolutePath root) pg/bootstrap-exts))))
      (testing "a Clojure-only tree does not — so the tier classifies :none"
        (let [clj-only (java.io.File/createTempFile "carto-pg-clj" "")]
          (try
            (.delete clj-only)
            (.mkdirs clj-only)
            (touch! clj-only "src/core.clj")
            (touch! clj-only "deps.edn")
            (is (empty? (pg/walk-exts (.getAbsolutePath clj-only) pg/bootstrap-exts)))
            (is (= :none (classify {:total-tracked 0
                                    :probe (pg/walk-exts (.getAbsolutePath clj-only)
                                                         pg/bootstrap-exts)})))
            (finally (delete-tree! clj-only)))))
      (finally (delete-tree! root)))))

(deftest calibration-converges-so-a-scanned-scope-reaches-warm-fresh
  (let [root (temp-tree!)
        dir  (.getAbsolutePath root)
        abs  (fn [p] (.getAbsolutePath (io/file dir p)))]
    (try
      (testing "walk(calibrate(tracked)) equals tracked, or the tier is never fresh"
        ;; What a scan tracks: the absolute paths of the files the engine
        ;; returned outlines for. The vendored .go is NOT among them — the
        ;; engine skips such trees, and so must the walk.
        (let [tracked (set (map abs ["cmd/main.go" "pkg/util.go"]))
              walked  (pg/walk-exts dir (pg/calibrated-exts tracked))]
          (is (= tracked walked))
          (is (empty? (remove tracked walked))
              "a walked path outside the tracked set reads as :added on EVERY
               pass, so the scope can never classify :warm-fresh and auto
               re-runs the engine forever")
          (is (= :warm-fresh
                 (classify {:total-tracked (count tracked)
                            :changed-count (count (remove tracked walked))}))
              "with nothing added and nothing changed, the tier is fresh")))
      (testing "a new file in a tracked language IS caught by the calibrated walk"
        (let [tracked #{(abs "cmd/main.go")}
              walked  (pg/walk-exts dir (pg/calibrated-exts tracked))]
          (is (contains? walked (abs "pkg/util.go"))
              "calibration tracks the EXTENSION, so a sibling .go file is found")
          (is (= :warm-stale
                 (classify {:total-tracked 1
                            :changed-count (count (remove tracked walked))})))))
      (finally (delete-tree! root)))))

(deftest bootstrap-and-clojure-vocabularies-are-disjoint
  (testing "the cold probe can never claim a file the Clojure tier owns"
    (is (empty? (clojure.set/intersection pg/bootstrap-exts pg/clojure-exts)))))
