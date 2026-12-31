;; The polyglot leg over a WORKTREE scope: the plan carries the worktree, the
;; delta becomes `:only-files`, and the store write is restricted to it. A
;; real repository is used because the delta is git's answer; the whole test
;; is skipped, and says so, on a host without git.
(ns hive-carto.cartography.handlers.polyglot.leg-worktree-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.polyglot.leg :as leg]
            [hive-carto.cartography.scan.polyglot.index :as index]
            [hive-carto.cartography.scan.polyglot.ports :as ports]
            [hive-carto.cartography.baseline.polyglot :as pg])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- tmp-dir ^java.io.File []
  (.toFile (Files/createTempDirectory "carto-leg-wt" (into-array FileAttribute []))))

(defn- spit-file! [^java.io.File f ^String content]
  (io/make-parents f)
  (spit f content))

(defn- git-available? []
  (try (zero? (:exit (shell/sh "git" "--version"))) (catch Throwable _ false)))

(defn- git! [dir & args]
  (let [{:keys [exit err] :as r}
        (apply shell/sh "git" "-C" (str dir)
               "-c" "user.name=carto" "-c" "user.email=carto@test" args)]
    (when-not (zero? exit)
      (throw (ex-info (str "git " (str/join " " args) " failed: " err) r)))
    r))

(defn- fixture
  "A Zig+Go repository at `<tmp>/main` and a worktree at `<tmp>/wt` on
   `feat/x` that touches ONE zig file and adds one. The Go file is untouched."
  []
  (let [root (tmp-dir)
        main (io/file root "main")
        wt   (io/file root "wt")]
    (.mkdirs main)
    (git! main "init" "-q" "-b" "main")
    (spit-file! (io/file main ".hive-project.edn") (pr-str {:project-id "acme"}))
    (spit-file! (io/file main "src" "kept.zig") "pub fn kept() void {}\n")
    (spit-file! (io/file main "src" "touched.zig") "pub fn touched() void {}\n")
    (spit-file! (io/file main "pkg" "a.go") "package pkg\nfunc A() {}\n")
    (git! main "add" ".")
    (git! main "commit" "-q" "-m" "base")
    (git! main "worktree" "add" "-q" "-b" "feat/x" (.getPath wt))
    (spit (io/file wt "src" "touched.zig") "pub fn touched() u8 { return 1; }\n")
    (spit-file! (io/file wt "src" "fresh.zig") "pub fn fresh() void {}\n")
    {:main (.getCanonicalPath main) :wt (.getCanonicalPath wt)}))

(defrecord ProbeAnalyzer [available?]
  ports/IPolyglotAnalyzer
  (-provider-id [_] :probe)
  (-available? [_] available?)
  (-row-spec [_] {:node {} :edge {} :label->kind {}})
  (-ensure-index! [_ _ _] {:handle "h" :indexed? true :nodes 0 :edges 0})
  (-nodes [_ _] [])
  (-edges [_ _] {:rows [] :skipped []}))

(deftest a-worktree-plan-carries-its-delta-as-only-files
  (if-not (git-available?)
    (is true "SKIPPED: no git on this host")
    (let [{:keys [main wt]} (fixture)
          ;; the baseline read touches the store; pin it cold so the plan
          ;; proceeds to the engine gate deterministically
          ctx (with-redefs [pg/collect-state (fn [{:keys [scope probe]}]
                                               {:total-tracked 0 :stored-hashes {}
                                                :stale-files [] :changed-count 0
                                                :scope scope
                                                :probe (or probe #{"x.zig"})})]
                (leg/plan {:scope wt :routing :force :analyzer (->ProbeAnalyzer true) :tiers []}))]
      (testing "identity and root are the worktree's"
        (is (= "acme@feat~x" (:project-id ctx)))
        (is (= wt (:project-dir ctx)))
        (is (= main (:main-dir (:worktree ctx)))))
      (testing "only the delta may be indexed"
        (is (= #{(str wt "/src/touched.zig") (str wt "/src/fresh.zig")}
               (:only-files ctx))
            "kept.zig and a.go are the parent's business"))
      (is (= :index (:action ctx)))
      (testing "execute! hands the restriction to the store write"
        (let [seen (atom nil)]
          (with-redefs [index/scan-polyglot! (fn [req] (reset! seen req) {:files 2 :forms 2})]
            (let [report (leg/execute! ctx)]
              (is (= (:only-files ctx) (get-in @seen [:opts :only-files])))
              (is (= "acme@feat~x" (:project-id @seen)))
              (is (= wt (:project-dir @seen)))
              (is (= 2 (:only-files report)))
              (is (= {:parent-id "acme" :branch "feat/x" :worktree-dir wt :strategy :delta}
                     (:worktree report))))))))))

(deftest a-worktree-with-no-delta-indexes-its-own-scope
  (if-not (git-available?)
    (is true "SKIPPED: no git on this host")
    (let [{:keys [wt]} (fixture)]
      (git! wt "add" ".")
      (git! wt "commit" "-q" "-m" "wt")
      ;; now the worktree equals its own HEAD, but STILL differs from main's
      ;; HEAD (that is the comparison point), so first reset it onto main
      (git! wt "checkout" "-q" "--" ".")
      (git! wt "reset" "-q" "--hard" "main")
      (let [ctx (with-redefs [pg/collect-state (fn [{:keys [scope]}]
                                                 {:total-tracked 0 :stored-hashes {}
                                                  :stale-files [] :changed-count 0
                                                  :scope scope :probe #{"src/kept.zig"}})]
                  (leg/plan {:scope wt :routing :force :analyzer (->ProbeAnalyzer true) :tiers []}))]
        (is (= :index (:action ctx)))
        (is (= :empty (:worktree-delta ctx)))
        (is (nil? (:only-files ctx)))
        (is (= "acme@feat~x" (:project-id ctx)))
        (is (= wt (:project-dir ctx)))))))

(deftest a-callers-own-only-files-wins-over-the-delta
  (if-not (git-available?)
    (is true "SKIPPED: no git on this host")
    (let [{:keys [wt]} (fixture)
          one (str wt "/src/fresh.zig")
          ctx (with-redefs [pg/collect-state (fn [{:keys [scope]}]
                                               {:total-tracked 0 :stored-hashes {}
                                                :stale-files [] :changed-count 0
                                                :scope scope :probe #{"x.zig"}})]
                (leg/plan {:scope wt :routing :force :only-files [one]
                           :analyzer (->ProbeAnalyzer true) :tiers []}))]
      (is (= #{one} (:only-files ctx))
          "a write re-indexing the file it touched names exactly that file"))))

(deftest a-plain-project-plan-is-unchanged
  (let [dir (.getPath (tmp-dir))]
    (spit-file! (io/file dir ".hive-project.edn") (pr-str {:project-id "plain"}))
    (spit-file! (io/file dir "a.go") "package a\n")
    (let [ctx (with-redefs [pg/collect-state (fn [{:keys [scope]}]
                                               {:total-tracked 0 :stored-hashes {}
                                                :stale-files [] :changed-count 0
                                                :scope scope :probe #{"a.go"}})]
                (leg/plan {:scope dir :routing :force :analyzer (->ProbeAnalyzer true) :tiers []}))]
      (is (nil? (:worktree ctx)))
      (is (nil? (:only-files ctx)))
      (is (= :index (:action ctx)))
      (let [seen (atom nil)]
        (with-redefs [index/scan-polyglot! (fn [req] (reset! seen req) {})]
          (let [report (leg/execute! ctx)]
            (is (nil? (get-in @seen [:opts :only-files])))
            (is (not (contains? report :worktree)))
            (is (not (contains? report :only-files)))))))))
