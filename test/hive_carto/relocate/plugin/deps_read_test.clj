;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.plugin.deps-read-test
  "Pins what the deps.edn / local.deps.edn probe answers against real
   directory trees: manifests present, absent, malformed or not a map, a repo
   nested under another, a git worktree checkout, and sibling discovery."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.relocate.plugin.deps-read :as dr]
            [hive-carto.relocate.port :as port]))

(def ^:dynamic *root* nil)

(defn- write! [rel content]
  (let [f (io/file *root* rel)]
    (io/make-parents f)
    (spit f content)
    (.getPath f)))

(defn- canon [rel]
  (.getCanonicalPath (io/file *root* rel)))

(defn- delete-tree! [^java.io.File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)] (delete-tree! c)))
  (.delete f))

(use-fixtures :each
  (fn [t]
    (let [root (.toFile (java.nio.file.Files/createTempDirectory
                         "carto-deps-read" (make-array java.nio.file.attribute.FileAttribute 0)))]
      (try (binding [*root* (.getPath root)] (t))
           (finally (delete-tree! root))))))

(defn- declared [rel]
  (port/-declared-deps (dr/->deps-reader) {:repo/root (canon rel)}))

(deftest manifests-present
  (write! "repo/deps.edn"
          (pr-str '{:paths ["src"]
                    :deps {org.clojure/clojure {:mvn/version "1.12.0"}
                           acme/local {:local/root "../lib"}}
                    :aliases {:test {:extra-deps {acme/git {:git/url "https://x/y.git"
                                                            :git/sha "abc"}}}
                              :odd {:extra-deps {acme/odd {:weird true}}}}}))
  (write! "repo/local.deps.edn"
          (pr-str '{:deps {org.clojure/clojure {:mvn/version "1.12.1"}}}))
  (let [committed (canon "repo/deps.edn")
        override  (canon "repo/local.deps.edn")]
    (is (= [{:dep-decl/lib 'acme/git
             :dep-decl/coord {:coord/type :coord/git
                              :coord/value {:git/url "https://x/y.git" :git/sha "abc"}}
             :dep-decl/target :committed :dep-decl/manifest committed :dep-decl/alias :test}
            {:dep-decl/lib 'acme/local
             :dep-decl/coord {:coord/type :coord/local :coord/value (canon "lib")}
             :dep-decl/target :committed :dep-decl/manifest committed :dep-decl/alias nil}
            {:dep-decl/lib 'acme/odd
             :dep-decl/coord {:coord/type :coord/opaque :coord/value "{:weird true}"}
             :dep-decl/target :committed :dep-decl/manifest committed :dep-decl/alias :odd}
            {:dep-decl/lib 'org.clojure/clojure
             :dep-decl/coord {:coord/type :coord/mvn :coord/value "1.12.0"}
             :dep-decl/target :committed :dep-decl/manifest committed :dep-decl/alias nil}
            {:dep-decl/lib 'org.clojure/clojure
             :dep-decl/coord {:coord/type :coord/mvn :coord/value "1.12.1"}
             :dep-decl/target :override :dep-decl/manifest override :dep-decl/alias nil}]
           (declared "repo")))))

(deftest manifests-absent-or-unreadable
  (testing "no manifest at all"
    (write! "empty/README.md" "x")
    (is (= [] (declared "empty"))))
  (testing "a directory that does not exist"
    (is (= [] (port/-declared-deps (dr/->deps-reader)
                                   {:repo/root (str *root* "/nowhere")}))))
  (testing "malformed EDN reads as absent"
    (write! "bad/deps.edn" "{:deps {a/b")
    (is (= [] (declared "bad"))))
  (testing "a manifest that is not a map reads as absent"
    (write! "vec/deps.edn" "[:not :a :map]")
    (is (= [] (declared "vec"))))
  (testing "a deps.edn that is a directory reads as absent"
    (.mkdirs (io/file *root* "dirdeps/deps.edn"))
    (is (= [] (declared "dirdeps")))))

(deftest nested-repo-reads-only-its-own-manifest
  (write! "outer/deps.edn" (pr-str '{:deps {outer/dep {:mvn/version "1"}}}))
  (write! "outer/inner/deps.edn" (pr-str '{:deps {inner/dep {:mvn/version "2"}}}))
  (is (= ['inner/dep] (mapv :dep-decl/lib (declared "outer/inner"))))
  (is (= ['outer/dep] (mapv :dep-decl/lib (declared "outer")))))

(deftest worktree-checkout-resolves-local-roots-against-itself
  (write! "ws/.worktrees/repo/fix/branch/.git" "gitdir: elsewhere")
  (write! "ws/.worktrees/repo/fix/branch/deps.edn"
          (pr-str '{:deps {acme/lib {:local/root "../../../lib"}}}))
  (is (= [{:coord/type :coord/local :coord/value (canon "ws/.worktrees/lib")}]
         (mapv :dep-decl/coord (declared "ws/.worktrees/repo/fix/branch")))))

(deftest sibling-discovery-reads-source-roots
  (write! "src-repo/deps.edn" "{:paths [\"src\"]}")
  (write! "tgt-repo/deps.edn" "{}")
  (write! "a-lib/deps.edn" "{:paths [\"src\" \"resources\"]}")
  (write! "b-local/local.deps.edn" "{}")
  (write! "c-bad/deps.edn" "{:paths [")
  (write! "d-mixed/deps.edn" "{:paths [\"src\" :kw]}")
  (write! "e-none/README.md" "x")
  (is (= [{:repo/id :a-lib   :repo/root (canon "a-lib")   :repo/source-roots ["src" "resources"]}
          {:repo/id :b-local :repo/root (canon "b-local") :repo/source-roots nil}
          {:repo/id :c-bad   :repo/root (canon "c-bad")   :repo/source-roots nil}
          {:repo/id :d-mixed :repo/root (canon "d-mixed") :repo/source-roots nil}]
         (dr/discover-sibling-repos {:repo/root (canon "src-repo")}
                                    {:repo/root (canon "tgt-repo")}))))
