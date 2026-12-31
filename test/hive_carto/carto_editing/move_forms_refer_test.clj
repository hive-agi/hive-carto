;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.move-forms-refer-test
  "Regression: after a form moves out, survivors in its ORIGINAL ns still call
   it by bare short name, so move-forms step 5 must carry the moved short names
   as :refer on that file's target require — guarded against shadowing.

   Part B of an earlier bug report (part A, external requires, lives
   in move-forms-external-requires-test)."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.move-forms :as mf]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.config :as cc]))

;; =============================================================================
;; Private-var reach (clj-kondo clean)
;; =============================================================================

(def ^:private moved-names-by-file
  (deref (resolve 'hive-carto.carto-editing.move-forms/moved-names-by-file)))

(def ^:private refer-safe-names
  (deref (resolve 'hive-carto.carto-editing.move-forms/refer-safe-names)))

;; =============================================================================
;; Test helpers
;; =============================================================================

(defn- tmp-file
  "Absolute path of a temp .clj file seeded with `body`, deleted on JVM exit."
  [body]
  (let [f (doto (java.io.File/createTempFile "mf-refer-" ".clj") .deleteOnExit)]
    (spit f body)
    (.getAbsolutePath f)))

(defn- ns->path-seg
  "Namespace string to its conventional on-disk path segment."
  [ns-str]
  (-> ns-str (str/replace "." "/") (str/replace "-" "_")))

(defn- mk-tmp-project
  "Fresh tmp project skeleton whose src layout matches `source-ns` +
   `target-ns`. Returns {:dir :src-file :target-file}."
  [source-ns target-ns]
  (let [tag      (str (System/currentTimeMillis) "-" (rand-int 1e6))
        project  (str (System/getProperty "java.io.tmpdir") "/mfr-" tag)
        src-file (str project "/src/" (ns->path-seg source-ns) ".clj")
        tgt-file (str project "/src/" (ns->path-seg target-ns) ".clj")]
    (io/make-parents src-file)
    (io/make-parents tgt-file)
    {:dir project :src-file src-file :target-file tgt-file}))

(defn- with-stubbed-cut
  "Invoke `f` with compute-cut-edges stubbed to `cut` and project-dir
   resolution pinned to `project`."
  [project cut f]
  (with-redefs [cq/compute-cut-edges    (fn [_] {:ok cut})
                cc/resolve-scope-or-pwd (fn [s] s)
                cc/scope->project-dir   (fn [_] project)]
    (f)))

(def ^:private empty-cut
  {:internal [] :outbound [] :inbound []
   :requires-needed #{} :callers-to-update #{}})

(def ^:private survivor-src
  "Three defns; alpha + gamma move out, survivor keeps calling both by bare name."
  (str "(defn alpha [x] (inc x))\n\n"
       "(defn gamma [x] (dec x))\n\n"
       "(defn survivor [x] (gamma (alpha x)))\n"))

;; =============================================================================
;; 1. UNIT — grouping + clash guard
;; =============================================================================

(deftest moved-names-group-by-origin-file
  (testing "every moved name lands under the file it leaves"
    (is (= {"/t/a.clj" #{"alpha" "beta"}
            "/t/b.clj" #{"gamma"}}
           (moved-names-by-file
            [{:file "/t/a.clj" :name "alpha" :source "_"}
             {:file "/t/a.clj" :name "beta"  :source "_"}
             {:file "/t/b.clj" :name "gamma" :source "_"}])))))

(deftest refer-safe-names-drops-clashing-local-def
  (testing "a moved name a surviving local def already binds is NOT referred"
    (let [path (tmp-file "(ns t.src)\n\n(defn beta [x] (dec x))\n")]
      (is (= ["alpha"] (refer-safe-names path ["alpha" "beta"]))
          "beta is def'd in this file — :refer [beta] would not compile"))))

(deftest refer-safe-names-drops-already-referred
  (testing "a moved name the file already :refers from another ns is NOT referred"
    (let [path (tmp-file (str "(ns t.src\n  (:require [clojure.string :refer [join]]))\n\n"
                              "(defn survivor [xs] (join xs))\n"))]
      (is (= ["alpha"] (refer-safe-names path ["alpha" "join"]))))))

(deftest refer-safe-names-sorted-and-deduped
  (testing "output is sorted + deduped so the emitted libspec is deterministic"
    (let [path (tmp-file "(ns t.src)\n")]
      (is (= ["a" "b" "c"] (refer-safe-names path ["c" "a" "b" "a"]))))))

(deftest refer-safe-names-unreadable-file-refers-nothing
  (testing "an unreadable source file yields no :refer — the bare require stands"
    (is (= [] (refer-safe-names "/nonexistent/hive-carto/mf-refer/absent.clj"
                                ["alpha"])))))

;; =============================================================================
;; 2. END-TO-END — the require step 5 actually writes
;; =============================================================================

(deftest moved-names-referred-into-source-require
  (testing "step 5 emits [target-ns :refer [moved-names]], never a bare require"
    (let [src-ns "mfrefer.src-ns"
          tgt-ns "mfrefer.tgt"
          {:keys [dir src-file]} (mk-tmp-project src-ns tgt-ns)]
      (spit src-file (str "(ns " src-ns ")\n\n" survivor-src))
      (with-stubbed-cut dir empty-cut
        (fn []
          (let [r    (mf/move-forms {:qns       [(str src-ns "/alpha")
                                                 (str src-ns "/gamma")]
                                     :target-ns tgt-ns
                                     :scope     "mf-refer-e2e"})
                src' (slurp src-file)]
            (is (contains? r :ok))
            (is (str/includes? src' (str "[" tgt-ns " :refer [alpha gamma]]"))
                "both moved names ride into the source require, sorted")
            (is (not (str/includes? src' (str "[" tgt-ns "]")))
                "pinned defect: step 5 used to emit a BARE [target-ns] require")
            (is (str/includes? src' "(defn survivor")
                "the bare-name caller survives and now resolves")))))))

(deftest re-exported-name-is-not-referred
  (testing "a name step 6 re-exports as a local def is dropped from the :refer"
    (let [src-ns "mfreferx.src-ns"
          tgt-ns "mfreferx.tgt"
          {:keys [dir src-file]} (mk-tmp-project src-ns tgt-ns)]
      (spit src-file (str "(ns " src-ns ")\n\n" survivor-src))
      (with-stubbed-cut dir
        {:internal [] :outbound []
         :inbound  [{:from "other.ns/caller" :to (str src-ns "/gamma")}]
         :requires-needed #{} :callers-to-update #{"other.ns"}}
        (fn []
          (let [r    (mf/move-forms {:qns       [(str src-ns "/alpha")
                                                 (str src-ns "/gamma")]
                                     :target-ns tgt-ns
                                     :scope     "mf-refer-reexport"})
                src' (slurp src-file)]
            (is (contains? r :ok))
            (is (str/includes? src' (str "(def gamma " tgt-ns "/gamma)"))
                "the inbound edge still yields its re-export def")
            (is (str/includes? src' (str "[" tgt-ns " :refer [alpha]]"))
                "alpha is referred; gamma is not — the re-export def binds it")
            (is (not (str/includes? src' ":refer [alpha gamma]"))
                "a :refer plus a local def of that name will not compile")))))))
