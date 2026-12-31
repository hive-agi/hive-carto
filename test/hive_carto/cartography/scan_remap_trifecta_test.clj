;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan-remap-trifecta-test
  "Trifecta for scan.remap/make-path-remapper (L5 path remapper) and the
   FsProbe adapter behind ports/IFileProbe.

   - Unit:        the remap decision table, driven through reify'd port doubles
                  (no filesystem, no with-redefs of privates).
   - Property:    make-path-remapper always returns an ifn?; a present lsp-root
                  forces identity regardless of the other collaborators.
   - Integration: the concrete FsProbe adapter over a real temp project dir."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.java.io :as io]
            [hive-carto.cartography.scan.remap :as remap]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.cartography.scan.adapters :as adapters]))

;; ============================================================================
;; Port test doubles (DIP: depend on the ports, substitute at the seam)
;; ============================================================================

(defn- stub-resolver
  "ILocationResolver double: fixed project-dir + workspace-root."
  [project-dir workspace-root]
  (reify ports/ILocationResolver
    (-project-dir [_ _project-id] project-dir)
    (-workspace-root [_] workspace-root)))

(defn- stub-probe
  "IFileProbe double: existence decided by membership in `present`."
  [present]
  (let [present-set (set present)]
    (reify ports/IFileProbe
      (-exists? [_ path] (contains? present-set path))
      (-project-has-clj-sources? [_ _project-dir] false)
      (-list-source-files [_ _project-dir _exts] [])
      (-list-edn-files [_ _project-dir] []))))

(defn- var-defs-under
  "One var-def whose :file lives under `root`/src, so derive-lsp-file-root
   strips back to `root`."
  [root]
  [{:ns 'demo.core :name 'go :file (str "file://" root "/src/demo/core.clj")}])

;; ============================================================================
;; Unit — remap decision table via reify'd ports (no IO)
;; ============================================================================

(deftest lsp-root-present-yields-identity
  (testing "lsp-root exists on disk -> identity (no remap)"
    (let [f (remap/make-path-remapper
             (stub-resolver nil nil)
             (stub-probe #{"/workspace"})
             "demo" nil (var-defs-under "/workspace"))]
      (is (identical? identity f))
      (is (= "/workspace/src/demo/core.clj"
             (f "/workspace/src/demo/core.clj"))))))

(deftest project-dir-present-prefix-replace
  (testing "lsp-root missing, project-dir present -> replace lsp-root with project-dir"
    (let [f (remap/make-path-remapper
             (stub-resolver nil nil)
             (stub-probe #{"/host/proj"})
             "demo" "/host/proj" (var-defs-under "/workspace"))]
      (is (= "/host/proj/src/demo/core.clj"
             (f "/workspace/src/demo/core.clj"))))))

(deftest resolver-project-dir-prefix-replace
  (testing "lsp-root + project-dir missing, resolver -project-dir supplies actual"
    (let [f (remap/make-path-remapper
             (stub-resolver "/resolved/proj" nil)
             (stub-probe #{})
             "demo" nil (var-defs-under "/workspace"))]
      (is (= "/resolved/proj/src/demo/core.clj"
             (f "/workspace/src/demo/core.clj"))))))

(deftest workspace-mount-rewrite
  (testing "no project-dir/resolver dir, /workspace lsp-root + ws-root -> mount rewrite"
    (let [f (remap/make-path-remapper
             (stub-resolver nil "/host/ws")
             (stub-probe #{})
             "demo" nil (var-defs-under "/workspace"))]
      (is (= "/host/ws/src/demo/core.clj"
             (f "/workspace/src/demo/core.clj"))))))

(deftest unresolvable-yields-identity
  (testing "nothing resolves (non-/workspace lsp-root, no dirs) -> identity"
    (let [f (remap/make-path-remapper
             (stub-resolver nil nil)
             (stub-probe #{})
             "demo" nil (var-defs-under "/nowhere"))]
      (is (identical? identity f)))))

;; ============================================================================
;; Property — invariants over the port doubles
;; ============================================================================

(tc/defspec make-path-remapper-returns-ifn 60
  (prop/for-all [lsp-present?  gen/boolean
                 pdir-present? gen/boolean
                 resolver-dir  (gen/one-of [(gen/return nil) (gen/return "/rz")])
                 ws-root       (gen/one-of [(gen/return nil) (gen/return "/wz")])
                 root          (gen/elements ["/workspace" "/nowhere" "/a/b"])]
    (let [pdir    "/pd"
          present (cond-> #{}
                    lsp-present?  (conj root)
                    pdir-present? (conj pdir))
          f       (remap/make-path-remapper
                   (stub-resolver resolver-dir ws-root)
                   (stub-probe present)
                   "demo"
                   (when pdir-present? pdir)
                   (var-defs-under root))]
      (ifn? f))))

(tc/defspec present-lsp-root-forces-identity 40
  (prop/for-all [root (gen/elements ["/workspace" "/x/y" "/deep/root"])]
    (let [f (remap/make-path-remapper
             (stub-resolver "/whatever" "/ws")
             (stub-probe #{root})
             "demo" "/pd" (var-defs-under root))]
      (identical? identity f))))

;; ============================================================================
;; Integration — the concrete FsProbe adapter over a real temp filesystem
;; ============================================================================

(defn- rm-rf [^java.io.File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)] (rm-rf c)))
  (.delete f))

(defn- temp-dir
  [prefix]
  (.toFile (java.nio.file.Files/createTempDirectory
            prefix
            (make-array java.nio.file.attribute.FileAttribute 0))))

(deftest ^:integration fsprobe-real-filesystem
  (testing "FsProbe -exists? / -project-has-clj-sources? over a real project"
    (let [dir   (temp-dir "carto-fsprobe")
          src   (io/file dir "src" "demo")
          probe (adapters/->FsProbe)]
      (try
        (.mkdirs src)
        (spit (io/file src "core.clj") "(ns demo.core)")
        (is (true? (ports/-exists? probe (.getAbsolutePath dir))))
        (is (false? (ports/-exists? probe (str (.getAbsolutePath dir) "/nope"))))
        (is (false? (ports/-exists? probe nil)))
        (is (true? (ports/-project-has-clj-sources? probe (.getAbsolutePath dir))))
        (finally (rm-rf dir)))))
  (testing "empty dir has no clj sources; nil never throws"
    (let [dir   (temp-dir "carto-fsprobe-empty")
          probe (adapters/->FsProbe)]
      (try
        (is (false? (ports/-project-has-clj-sources? probe (.getAbsolutePath dir))))
        (is (false? (ports/-project-has-clj-sources? probe nil)))
        (finally (rm-rf dir))))))
