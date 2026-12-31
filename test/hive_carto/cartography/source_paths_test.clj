;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.source-paths-test
  "Unit tests for ensure-source-paths! — the deps.edn-driven widening of a
   project's clojure-lsp .lsp/config.edn :source-paths.

   Covers: create-when-absent (with default :project-specs), merge preserving
   hand-written comments + :project-specs, idempotency (byte-identical re-run),
   union (never drops a hand-set root), never-throws on garbage, and the
   tracked-file guard (a scan never dirties a tracked config, proven on temp
   git repositories)."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.source-paths :as sp]))

;; ============================================================
;; merge-source-paths — PURE union (trifecta: golden + property + mutation)
;;
;; The grow-only union at the heart of ensure-source-paths!: (current,
;; discovered) -> sorted-set of strings. Golden pins canonical merges; the
;; property guards the output shape (a set of strings) over random inputs; the
;; mutations encode the two ways the union could silently break — replacing
;; (drops a hand-set current root) and ignoring discovered (never widens).
;; ============================================================

(def ^:private gen-strs
  (gen/vector (gen/elements ["src" "test" "dev" "resources" "a" "b"]) 0 5))

(deftrifecta merge-source-paths
  hive-carto.cartography.source-paths/merge-source-paths
  {:golden-path "test/golden/cartography/merge-source-paths.edn"
   :apply?      true
   :cases       {:union         [["src"] ["test" "dev"]]
                 :grow-only     [["src" "custom"] ["src" "test"]]
                 :empty-current [[] ["src" "test"]]
                 :both-empty    [[] []]}
   :gen         (gen/tuple gen-strs gen-strs)
   :pred        (fn [r] (and (set? r) (every? string? r)))
   :mutations   [["replace-not-union" (fn [_ discovered] (set (filter string? discovered)))]
                 ["drops-discovered"  (fn [current _] (set (filter string? current)))]]})

(defn- tmp-dir []
  (let [d (java.io.File/createTempFile "carto-source-paths-test" "")]
    (.delete d)
    (.mkdirs d)
    d))

(defn- mkdir! [^java.io.File dir path]
  (.mkdirs (io/file dir path)))

(defn- spit-deps! [^java.io.File dir contents]
  (spit (io/file dir "deps.edn") (pr-str contents)))

(defn- cfg-file ^java.io.File [^java.io.File dir]
  (io/file dir ".lsp" "config.edn"))

(deftest creates-config-when-absent
  (testing "config-less project → file created with :source-paths AND :project-specs"
    (let [d (tmp-dir)]
      (spit-deps! d {:paths ["src"]
                     :aliases {:test {:extra-paths ["test"]}
                               :dev  {:extra-paths ["dev"]}}})
      (mkdir! d "src") (mkdir! d "test") (mkdir! d "dev")
      (let [res (sp/ensure-source-paths! (.getAbsolutePath d))
            on-disk (edn/read-string (slurp (cfg-file d)))]
        (is (:changed? res))
        (is (:created? res))
        (is (= #{"src" "test" "dev"} (:source-paths res)))
        (is (= #{"src" "test" "dev"} (set (:source-paths on-disk))))
        ;; CRITICAL: a created config MUST carry :project-specs, else the
        ;; sidecar flips to --settings {} and clojure-lsp reverts to alias probing.
        (is (= [{:project-path "deps.edn" :classpath-cmd ["clojure" "-Spath"]}]
               (:project-specs on-disk)))))))

(deftest refuses-to-touch-a-project-with-no-clojure-build
  (testing "no build file → nothing is created, and the tree is left clean"
    (let [d (tmp-dir)]
      (mkdir! d "cmd") (mkdir! d "internal")
      (spit (io/file d "go.mod") "module example.com/svc\n")
      (let [res (sp/ensure-source-paths! (.getAbsolutePath d))]
        (is (false? (:changed? res)))
        (is (false? (:created? res)))
        (is (= :no-clojure-build (:skipped res)))
        (is (not (.exists (cfg-file d)))
            "a read-only scan must not write into the scanned repo"))))
  (testing "no build file → an EXISTING config is not widened either"
    (let [d (tmp-dir)
          existing (pr-str {:source-paths #{"lib"}})]
      (mkdir! d "src") (mkdir! d ".lsp")
      (spit (cfg-file d) existing)
      (let [res (sp/ensure-source-paths! (.getAbsolutePath d))]
        (is (false? (:changed? res)))
        (is (= :no-clojure-build (:skipped res)))
        (is (= existing (slurp (cfg-file d))) "byte-identical — untouched")))))

(deftest every-clojure-build-marker-admits
  (testing "each recognised build file is on its own sufficient evidence"
    (doseq [marker ["deps.edn" "project.clj" "bb.edn" "shadow-cljs.edn"]]
      (let [d (tmp-dir)]
        (mkdir! d "src")
        (spit (io/file d marker) "{}")
        (is (true? (sp/clojure-project? (.getAbsolutePath d)))
            (str marker " must admit"))
        (is (nil? (:skipped (sp/ensure-source-paths! (.getAbsolutePath d))))
            (str marker " must not be skipped")))))
  (testing "nil and a non-directory are not Clojure projects"
    (is (false? (sp/clojure-project? nil)))
    (is (false? (sp/clojure-project? "/no/such/dir/anywhere")))))

(deftest merges-preserving-comments-and-project-specs
  (testing "existing config → :source-paths added, comments + :project-specs survive"
    (let [d (tmp-dir)
          existing (str ";; hand-written comment — must survive\n"
                        "{:project-specs [{:project-path \"deps.edn\"\n"
                        "                  :classpath-cmd [\"clojure\" \"-Sdeps\" \"{}\" \"-Spath\"]}]}\n")]
      (spit-deps! d {:paths ["src"] :aliases {:test {:extra-paths ["test"]}}})
      (mkdir! d "src") (mkdir! d "test") (mkdir! d ".lsp")
      (spit (cfg-file d) existing)
      (let [res (sp/ensure-source-paths! (.getAbsolutePath d))
            txt (slurp (cfg-file d))
            parsed (edn/read-string txt)]
        (is (:changed? res))
        (is (not (:created? res)))
        (is (str/includes? txt "hand-written comment") "leading comment preserved")
        (is (str/includes? txt "-Sdeps") ":project-specs classpath-cmd preserved")
        (is (= #{"src" "test"} (set (:source-paths parsed))))
        (is (= 1 (count (:project-specs parsed))) ":project-specs untouched")))))

(deftest idempotent-second-call-is-noop
  (testing "second call leaves the file byte-identical and reports :changed? false"
    (let [d (tmp-dir)]
      (spit-deps! d {:paths ["src"] :aliases {:test {:extra-paths ["test"]}}})
      (mkdir! d "src") (mkdir! d "test")
      (sp/ensure-source-paths! (.getAbsolutePath d))
      (let [after-first (slurp (cfg-file d))
            res2 (sp/ensure-source-paths! (.getAbsolutePath d))
            after-second (slurp (cfg-file d))]
        (is (false? (:changed? res2)))
        (is (= after-first after-second) "no churn — byte-identical")))))

(deftest union-never-drops-handset-root
  (testing "a hand-set :source-paths entry not in deps discovery is kept (grow-only)"
    (let [d (tmp-dir)]
      (spit-deps! d {:paths ["src"] :aliases {:test {:extra-paths ["test"]}}})
      (mkdir! d "src") (mkdir! d "test") (mkdir! d "custom-extra") (mkdir! d ".lsp")
      (spit (cfg-file d) (pr-str {:source-paths #{"src" "custom-extra"}}))
      (let [res (sp/ensure-source-paths! (.getAbsolutePath d))]
        (is (= #{"src" "test" "custom-extra"} (:source-paths res))
            "discovered roots unioned in; hand-set root retained")))))

(deftest never-throws-on-garbage-config
  (testing "unparseable .lsp/config.edn → {:changed? false :error ...}, no throw"
    (let [d (tmp-dir)]
      (spit-deps! d {:paths ["src"]})
      (mkdir! d "src") (mkdir! d ".lsp")
      (spit (cfg-file d) "{not edn")
      (let [res (sp/ensure-source-paths! (.getAbsolutePath d))]
        ;; parsed → nil (rescue), current empties, merged = discovered roots →
        ;; would attempt a rewrite-clj round-trip on garbage which throws and is
        ;; caught by the outer rescue-log. Either way: never throws, :changed? false.
        (is (false? (:changed? res)))))))

;; ============================================================
;; The tracked-file guard
;;
;; A scan is a READ. Writing the widened :source-paths into a config file the
;; repo TRACKS left checkouts dirty on every scan, which blocks a git live
;; fast-forward and a hot reload. The pure verdict is proven here, then the
;; real thing on a temp git repo: tracked → refusal with bytes intact;
;; untracked/ignored → still created and widened, unchanged behaviour.
;; ============================================================

(deftest tracked-write-verdict-is-pure
  (is (= {:write? true} (sp/tracked-write-verdict false false))
      "untracked file: a scan may write it")
  (is (= {:write? true} (sp/tracked-write-verdict false true)))
  (is (= {:write? false :skipped :tracked-file} (sp/tracked-write-verdict true false))
      "tracked file: refused unless the caller opted in")
  (is (= {:write? true} (sp/tracked-write-verdict true true))
      "explicit :allow-tracked-write? true still writes"))

(defn- git! [dir & args]
  (let [res (apply shell/sh "git" "-C" (str dir) args)]
    (when-not (zero? (:exit res))
      (throw (ex-info "git failed" {:args args :res res})))
    res))

(defn- tmp-git-dir
  "A throwaway git repository with deps.edn and src/ + test/ on disk, and the
   two paths COMMITTED when `track?`."
  [track?]
  (let [d (tmp-dir)]
    (spit-deps! d {:paths ["src"] :aliases {:test {:extra-paths ["test"]}}})
    (mkdir! d "src") (mkdir! d "test")
    (git! d "init" "--quiet")
    (git! d "config" "user.email" "t@example.com")
    (git! d "config" "user.name" "t")
    (when track?
      (git! d "add" "deps.edn")
      (git! d "commit" "--quiet" "-m" "base"))
    d))

(deftest a-scan-never-writes-a-tracked-lsp-config
  (testing "tracked .lsp/config.edn → refused, byte-identical, work-tree clean"
    (let [d (tmp-git-dir true)
          cfg (cfg-file d)
          before (str ";; hand-written\n"
                      (pr-str {:source-paths #{"src"}}))]
      (mkdir! d ".lsp")
      (spit cfg before)
      (git! d "add" ".lsp/config.edn")
      (git! d "commit" "--quiet" "-m" "track the lsp config")
      (let [res (sp/ensure-source-paths! (.getAbsolutePath d))
            porcelain (:out (git! d "status" "--porcelain"))]
        (is (false? (:changed? res)))
        (is (= :tracked-file (:skipped res)) "refused, and says why")
        (is (= before (slurp cfg)) "the tracked file is untouched")
        (is (= "" porcelain) "the work-tree is still clean after the attempt"))))

  (testing ":allow-tracked-write? true writes it anyway (the explicit opt-in)"
    (let [d (tmp-git-dir true)
          cfg (cfg-file d)]
      (mkdir! d ".lsp")
      (spit cfg (pr-str {:source-paths #{"src"}}))
      (git! d "add" ".lsp/config.edn")
      (git! d "commit" "--quiet" "-m" "track it")
      (let [res (sp/ensure-source-paths! (.getAbsolutePath d)
                                         {:allow-tracked-write? true})]
        (is (true? (:changed? res)))
        (is (= #{"src" "test"} (set (:source-paths (edn/read-string (slurp cfg))))))))))

(deftest an-untracked-lsp-config-is-still-created-and-widened
  (testing "git repo, .lsp/ ignored → the config is created, exactly as before"
    (let [d (tmp-git-dir true)]
      (spit (io/file d ".gitignore") ".lsp/\n")
      (git! d "add" ".gitignore")
      (git! d "commit" "--quiet" "-m" "ignore .lsp")
      (let [res (sp/ensure-source-paths! (.getAbsolutePath d))]
        (is (true? (:changed? res)))
        (is (true? (:created? res)))
        (is (= #{"src" "test"} (set (:source-paths (edn/read-string (slurp (cfg-file d)))))))
        (is (= "" (:out (git! d "status" "--porcelain")))))))

  (testing "git repo, config present but NOT committed → widened as before"
    (let [d (tmp-git-dir true)
          cfg (cfg-file d)]
      (mkdir! d ".lsp")
      (spit cfg (pr-str {:source-paths #{"src"}}))
      (let [res (sp/ensure-source-paths! (.getAbsolutePath d))]
        (is (true? (:changed? res)))
        (is (= #{"src" "test"} (set (:source-paths (edn/read-string (slurp cfg))))))))))

(deftest a-non-git-project-is-unaffected
  (testing "no git repo at all → the probe answers untracked and the write proceeds"
    (let [d (tmp-dir)]
      (spit-deps! d {:paths ["src"] :aliases {:test {:extra-paths ["test"]}}})
      (mkdir! d "src") (mkdir! d "test")
      (let [res (sp/ensure-source-paths! (.getAbsolutePath d))]
        (is (true? (:changed? res)))
        (is (nil? (:skipped res)))))))
