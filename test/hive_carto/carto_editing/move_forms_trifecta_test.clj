;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.move-forms-trifecta-test
  "Trifecta tests for `move-forms` (atomic multi-form transfer).

   - Unit:     ns-stub / re-export-stub / plan-re-exports / run-steps /
               validation paths + in-memory temp-dir round-trip with
               compute-cut-edges stubbed to an empty partition.
   - Property: snapshot+restore is identity on arbitrary content maps;
               rollback restores byte-identical source content when any
               later step fails.
   - Golden:   daemon_selection -> daemon_scoring style extraction. Pinned
               post-move shape for two forms + inbound re-export + target
               file creation with :require seeding."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.carto-editing.move-forms :as mf]
            [hive-carto.carto-editing.queries :as cq]
            [hive-shape.fs.ops :as file-ops]
            [hive-carto.cartography.config :as cc]))

;; =============================================================================
;; Private-var reach (clj-kondo clean)
;; =============================================================================

(def ^:private snapshot-files
  (deref (resolve 'hive-carto.carto-editing.move-forms/snapshot-files)))

(def ^:private restore-files!
  (deref (resolve 'hive-carto.carto-editing.move-forms/restore-files!)))

(def ^:private plan-re-exports
  (deref (resolve 'hive-carto.carto-editing.move-forms/plan-re-exports)))

(def ^:private run-steps
  (deref (resolve 'hive-carto.carto-editing.move-forms/run-steps)))

;; =============================================================================
;; Test helpers
;; =============================================================================

(defn- ns->path-seg
  "Convert a namespace string to its conventional on-disk path
   (dots→slashes, dashes→underscores)."
  [ns-str]
  (-> ns-str
      (str/replace "." "/")
      (str/replace "-" "_")))

(defn- mk-tmp-project
  "Create a fresh tmp project skeleton whose src layout matches the given
   source + target namespace strings.

   Returns {:dir :src-file :target-file}. Both files live under
   `<dir>/src/<ns-path>.clj` so `ns->file-candidates` resolves cleanly."
  [source-ns target-ns]
  (let [tag      (str (System/currentTimeMillis) "-" (rand-int 1e6))
        project  (str (System/getProperty "java.io.tmpdir") "/mf-" tag)
        src-file (str project "/src/" (ns->path-seg source-ns) ".clj")
        tgt-file (str project "/src/" (ns->path-seg target-ns) ".clj")]
    (io/make-parents src-file)
    (io/make-parents tgt-file)
    {:dir project :src-file src-file :target-file tgt-file}))

(defn- with-stubbed-cut
  "Invoke `f` with `compute-cut-edges` stubbed to the supplied cut shape
   and project-dir resolution (`resolve-scope-or-pwd` + `scope->project-dir`)
   pinned to `project`."
  [project cut f]
  (with-redefs [cq/compute-cut-edges    (fn [_] {:ok cut})
                cc/resolve-scope-or-pwd (fn [s] s)
                cc/scope->project-dir   (fn [_] project)]
    (f)))

(def ^:private empty-cut
  {:internal [] :outbound [] :inbound []
   :requires-needed #{} :callers-to-update #{}})

;; =============================================================================
;; 1. UNIT
;; =============================================================================

(deftest ns-stub-minimal
  (testing "Fresh ns stub with no requires"
    (is (= "(ns my.pkg)\n" (mf/ns-stub "my.pkg" [])))))

(deftest ns-stub-with-requires-sorted
  (testing "ns stub sorts :require targets alphabetically for determinism"
    (let [stub (mf/ns-stub "my.pkg" ["clojure.string" "a.b" "x.y"])]
      (is (str/includes? stub "[a.b]"))
      (is (str/includes? stub "[clojure.string]"))
      (is (str/includes? stub "[x.y]"))
      ;; ordering: a.b before clojure.string before x.y
      (is (< (.indexOf ^String stub "[a.b]")
             (.indexOf ^String stub "[clojure.string]")
             (.indexOf ^String stub "[x.y]"))))))

(deftest re-export-stub-form
  (testing "re-export emits `(def sym target-ns/sym)`"
    (is (= "(def foo my.new/foo)" (mf/re-export-stub "foo" "my.new")))))

(deftest plan-re-exports-dedupes
  (testing "plan-re-exports builds entries keyed by source-file + name"
    (let [forms [{:qn "a/x" :ns "a" :name "x" :file "/t/a.clj" :source "_"}
                 {:qn "a/y" :ns "a" :name "y" :file "/t/a.clj" :source "_"}]
          inbound [{:from "caller/c1" :to "a/x"}
                   {:from "caller/c2" :to "a/x"}
                   {:from "caller/c3" :to "unrelated/z"}]
          plan (plan-re-exports inbound forms "tgt")]
      (is (= 1 (count plan))
          "inbound edges targeting the same moved form collapse to one re-export")
      (is (= {:source-file "/t/a.clj" :name "x" :target-ns "tgt"} (first plan))))))

(deftest run-steps-short-circuits-on-err
  (testing "run-steps returns first :err unchanged and stops the chain"
    (let [calls (atom [])
          thunks [(fn [] (swap! calls conj :a) {:ok :a})
                  (fn [] (swap! calls conj :b) {:error :boom :step :b})
                  (fn [] (swap! calls conj :c) {:ok :c})]
          res (run-steps thunks)]
      (is (= {:error :boom :step :b} res))
      (is (= [:a :b] @calls) "thunk :c must not run after :b errors"))))

(deftest validate-empty-qns
  (is (= :empty-qns (:error (mf/move-forms {:qns [] :target-ns "t"})))))

(deftest validate-missing-target
  (is (= :missing-target-ns
         (:error (mf/move-forms {:qns ["a/b"] :target-ns ""})))))

(deftest form-not-found-reports-missing-qn
  (let [{:keys [dir]} (mk-tmp-project "nonexistent.ns" "t.ns")]
    (with-stubbed-cut dir empty-cut
      (fn []
        (let [r (mf/move-forms {:qns ["nonexistent.ns/phantom"]
                                :target-ns "t.ns"
                                :scope    "mf-missing"})]
          (is (= :form-not-found (:error r)))
          (is (= ["nonexistent.ns/phantom"] (:qns r))))))))

(deftest end-to-end-move-two-forms
  (testing "Move alpha + gamma; beta stays; target file created w/ ns stub"
    (let [src-ns "mfe2e.src-ns"
          tgt-ns "mfe2e.target-ns"
          {:keys [dir src-file target-file]} (mk-tmp-project src-ns tgt-ns)
          src-body (str "(ns " src-ns ")\n\n"
                        "(defn alpha [x] (inc x))\n\n"
                        "(defn beta [x y] (+ x y))\n\n"
                        "(defn gamma [] :done)\n")]
      (spit src-file src-body)
      (with-stubbed-cut dir empty-cut
        (fn []
          (let [r (mf/move-forms
                   {:qns       [(str src-ns "/alpha") (str src-ns "/gamma")]
                    :target-ns tgt-ns
                    :scope     "mf-e2e"})]
            (is (contains? r :ok))
            (is (= 2 (get-in r [:ok :forms-moved])))
            (is (true? (get-in r [:ok :target-created?])))
            (let [src' (slurp src-file)
                  tgt' (slurp target-file)]
              (is (not (str/includes? src' "(defn alpha")))
              (is (not (str/includes? src' "(defn gamma")))
              (is (str/includes? src' "(defn beta"))
              (is (str/includes? src' tgt-ns))
              (is (str/includes? tgt' "(defn alpha"))
              (is (str/includes? tgt' "(defn gamma"))
              (is (str/starts-with? tgt' (str "(ns " tgt-ns))))))))))

(deftest preview-mode-no-disk-mutation
  (testing ":preview? true returns :plan and leaves every file untouched"
    (let [src-ns "mfprev.src-ns"
          tgt-ns "mfprev.tgt"
          {:keys [dir src-file target-file]} (mk-tmp-project src-ns tgt-ns)
          src-body (str "(ns " src-ns ")\n\n(defn alpha [x] (inc x))\n")]
      (spit src-file src-body)
      (with-stubbed-cut dir
        {:internal [] :outbound []
         :inbound  []
         :requires-needed   #{"clojure.string"}
         :callers-to-update #{}}
        (fn []
          (let [r (mf/move-forms
                   {:qns       [(str src-ns "/alpha")]
                    :target-ns tgt-ns
                    :scope     "mf-prev"
                    :preview?  true})]
            (is (= src-body (slurp src-file))
                "source file must be byte-identical after preview")
            (is (not (.exists ^java.io.File (io/file target-file)))
                "target file must not be created in preview mode")
            (is (true? (get-in r [:ok :preview?])))
            (is (= ["clojure.string"]
                   (get-in r [:ok :plan :requires-needed])))))))))

(deftest rollback-on-failed-step-restores-sources
  (testing "Forced delete-form failure after target+insert succeed -> rollback"
    (let [src-ns "mfrb.src-ns"
          tgt-ns "mfrb.tgt"
          {:keys [dir src-file target-file]} (mk-tmp-project src-ns tgt-ns)
          src-body (str "(ns " src-ns ")\n\n(defn alpha [x] (inc x))\n")]
      (spit src-file src-body)
      (with-redefs [cq/compute-cut-edges      (fn [_] {:ok empty-cut})
                    cc/resolve-scope-or-pwd   (fn [s] s)
                    cc/scope->project-dir     (fn [_] dir)
                    file-ops/delete-form-file (fn [_] {:error "boom"
                                                       :reason :synthetic})]
        (let [r (mf/move-forms
                 {:qns       [(str src-ns "/alpha")]
                  :target-ns tgt-ns
                  :scope     "mf-rb"})]
          (is (= :rollback (:error r)))
          (is (= :delete-form (:step r)))
          (is (true? (:rollback-ok? r)))
          (is (= src-body (slurp src-file))
              "source file must be byte-identical after rollback")
          (is (not (.exists ^java.io.File (io/file target-file)))
              "target file created mid-transaction must be deleted on rollback"))))))

(deftest inbound-edges-emit-re-exports
  (testing "Inbound cut-edge -> `(def name target-ns/name)` in source file"
    (let [src-ns "mfreex.src-ns"
          tgt-ns "mfreex.tgt"
          {:keys [dir src-file]} (mk-tmp-project src-ns tgt-ns)
          src-body (str "(ns " src-ns ")\n\n(defn alpha [x] (inc x))\n")]
      (spit src-file src-body)
      (with-stubbed-cut dir
        {:internal []
         :outbound []
         :inbound  [{:from "other-ns/caller"
                     :to   (str src-ns "/alpha")}]
         :requires-needed   #{}
         :callers-to-update #{"other-ns"}}
        (fn []
          (let [r (mf/move-forms
                   {:qns       [(str src-ns "/alpha")]
                    :target-ns tgt-ns
                    :scope     "mf-reex"})
                src' (slurp src-file)]
            (is (contains? r :ok))
            (is (= 1 (get-in r [:ok :re-exports-generated])))
            (is (str/includes? src' (str "(def alpha " tgt-ns "/alpha)")))))))))

;; =============================================================================
;; 2. PROPERTY
;; =============================================================================

(tc/defspec snapshot-restore-roundtrip-identity 30
  (prop/for-all [contents (gen/map (gen/fmap #(str "f-" %) gen/nat)
                                   gen/string-alphanumeric
                                   {:min-elements 0 :max-elements 5})]
    (let [dir (str (System/getProperty "java.io.tmpdir")
                   "/mf-prop-" (System/currentTimeMillis) "-" (rand-int 1e7))
          _   (.mkdirs ^java.io.File (io/file dir))
          paths (reduce-kv (fn [acc k v]
                             (let [p (str dir "/" k ".clj")]
                               (spit p v)
                               (assoc acc p v)))
                           {} contents)
          snap   (snapshot-files (keys paths))
          ;; corrupt every file, then restore from snapshot
          _      (doseq [p (keys paths)] (spit p "CORRUPTED\n"))
          ok?    (restore-files! snap)
          post   (into {} (for [[p _v] paths] [p (slurp p)]))]
      (and ok? (= paths post)))))

(tc/defspec absent-files-stay-absent-after-restore 20
  (prop/for-all [n (gen/choose 1 5)]
    (let [dir (str (System/getProperty "java.io.tmpdir")
                   "/mf-absent-" (System/currentTimeMillis) "-" (rand-int 1e7))
          _   (.mkdirs ^java.io.File (io/file dir))
          paths (mapv #(str dir "/phantom-" % ".clj") (range n))
          snap (snapshot-files paths)
          ;; create the phantom files mid-"txn"
          _    (doseq [p paths] (spit p "appeared"))
          ok?  (restore-files! snap)
          deleted? (every? #(not (.exists ^java.io.File (io/file %))) paths)]
      (and ok? deleted?))))

;; =============================================================================
;; 3. GOLDEN
;; =============================================================================

(deftest golden-daemon-selection-to-scoring-extraction
  (testing "Pinned extraction: move scoring helpers from daemon-selection to daemon-scoring"
    (let [src-ns "hive-mcp.emacs.daemon-selection"
          tgt-ns "hive-mcp.emacs.daemon-scoring"
          {:keys [dir src-file target-file]} (mk-tmp-project src-ns tgt-ns)
          src-body (str
                    "(ns " src-ns ")\n\n"
                    "(defn score-daemon\n"
                    "  \"Compute load score.\"\n"
                    "  [daemon]\n"
                    "  (+ (:clients daemon) (:memory-mb daemon)))\n\n"
                    "(defn rank-daemons [daemons]\n"
                    "  (sort-by score-daemon daemons))\n\n"
                    "(defn select-best [daemons]\n"
                    "  (first (rank-daemons daemons)))\n")]
      (spit src-file src-body)
      (with-stubbed-cut dir
        {:internal [{:from (str src-ns "/rank-daemons")
                     :to   (str src-ns "/score-daemon")}]
         :outbound []
         :inbound  [{:from (str src-ns "/select-best")
                     :to   (str src-ns "/rank-daemons")}]
         :requires-needed   #{}
         :callers-to-update #{src-ns}}
        (fn []
          (let [r (mf/move-forms
                   {:qns       [(str src-ns "/score-daemon")
                                (str src-ns "/rank-daemons")]
                    :target-ns tgt-ns
                    :scope     "mf-golden-daemon"})
                src' (slurp src-file)
                tgt' (slurp target-file)]
            (is (contains? r :ok))
            (is (= 2 (get-in r [:ok :forms-moved])))
            (is (= 1 (get-in r [:ok :re-exports-generated]))
                "one inbound edge -> one re-export of rank-daemons")
            (is (true? (get-in r [:ok :target-created?])))
            ;; Source: score-daemon + rank-daemons removed; select-best stays;
            ;; target :require added; rank-daemons re-export present.
            (is (not (str/includes? src' "(defn score-daemon")))
            (is (not (str/includes? src' "(defn rank-daemons")))
            (is (str/includes? src' "(defn select-best"))
            (is (str/includes? src' tgt-ns))
            (is (str/includes? src' (str "(def rank-daemons " tgt-ns "/rank-daemons)")))
            ;; Target: ns declaration + both moved forms verbatim
            (is (str/starts-with? tgt' (str "(ns " tgt-ns)))
            (is (str/includes? tgt' "(defn score-daemon"))
            (is (str/includes? tgt' "(defn rank-daemons"))
            (is (str/includes? tgt' "Compute load score."))))))))
