(ns hive-carto.cartography.handlers.resolve-support-test
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.string :as str]
            [hive-carto.cartography.handlers.resolve-support :as rs]
            [clojure.java.io :as io]))

(defn- fixture-root
  "A throwaway hive root: `hive-carto` links to this checkout and `hive-shape`
   is a one-namespace fixture repo, so cross-repo resolution needs no dev layout."
  ^java.io.File []
  (let [no-attrs  (into-array java.nio.file.attribute.FileAttribute [])
        root      (.toFile (java.nio.file.Files/createTempDirectory "rs-hive-root" no-attrs))
        shape-src (io/file root "hive-shape" "src" "hive_shape" "fs" "ops.clj")]
    (java.nio.file.Files/createSymbolicLink
     (.toPath (io/file root "hive-carto"))
     (.toPath (.getCanonicalFile (io/file (System/getProperty "user.dir"))))
     no-attrs)
    (io/make-parents shape-src)
    (spit (io/file root "hive-shape" "deps.edn") "{:paths [\"src\"]}")
    (spit shape-src "(ns hive-shape.fs.ops)\n\n(defn fallback-resolve [qn scope] [qn scope])\n")
    root))

(defn- delete-tree!
  "Delete `f` and, for a real directory, its contents. A symlink is removed
   without being followed."
  [^java.io.File f]
  (when (and (.isDirectory f)
             (not (java.nio.file.Files/isSymbolicLink (.toPath f))))
    (run! delete-tree! (.listFiles f)))
  (.delete f))

(use-fixtures :once
  (fn [f]
    (let [root (fixture-root)]
      (try
        (binding [rs/*hive-root* (.getPath root)] (f))
        (finally (delete-tree! root))))))

(deftest ns-prefix-scope-test
  (is (= "hive-carto" (rs/ns-prefix-scope "hive-carto.foo.bar/baz")))
  (is (= "hive-shape" (rs/ns-prefix-scope "hive-shape.fs.ops/fallback-resolve")))
  (is (nil? (rs/ns-prefix-scope nil))))

(deftest fallback-resolve-any-crosses-scopes
  (testing "resolves a real hive-carto qn WITHOUT a caller scope (leg-2 red case)"
    (let [hit (rs/fallback-resolve-any
               "hive-carto.cartography.handlers.resolve-support/ns-prefix-scope")]
      (is (some? hit))
      (is (some-> (:file hit) (str/ends-with? "cartography/handlers/resolve_support.clj")))
      (is (pos-int? (:line hit)))))
  (testing "resolves a qn from a different repo (hive-shape) cross-scope"
    (let [hit (rs/fallback-resolve-any "hive-shape.fs.ops/fallback-resolve")]
      (is (some? hit))
      (is (some-> (:file hit) (str/ends-with? "hive_shape/fs/ops.clj")))))
  (testing "bogus qn yields nil (no on-disk match)"
    (is (nil? (rs/fallback-resolve-any "no.such.namespace.at.all/nope")))))

(deftest miss-explanation-is-actionable
  (testing "on-disk form -> points at the exact :file + single-file mode"
    (let [msg (rs/miss-explanation
               "hive-carto.cartography.handlers.resolve-support/miss-explanation"
               nil)]
      (is (str/includes? msg "IS in source"))
      (is (str/includes? msg "single-file mode"))
      (is (str/includes? msg "indexed ="))
      (is (str/includes? msg "single-file ="))
      (is (str/includes? msg "fallback ="))
      (is (str/includes? msg "resolve_support.clj"))))
  (testing "genuinely-absent qn -> typo / never-scanned guidance"
    (let [msg (rs/miss-explanation "no.such.namespace.at.all/nope" "hive-carto")]
      (is (str/includes? msg "not found in source"))
      (is (str/includes? msg "typo"))))
  (testing "diag miss-tag + hint are folded into the message"
    (let [msg (rs/miss-explanation
               "no.such.namespace.at.all/nope" "hive-carto"
               {:resolved/miss :resolved/qn-not-indexed
                :resolved/data {:hint "qn not in :carto KG"}})]
      (is (str/includes? msg "qn-not-indexed"))
      (is (str/includes? msg "qn not in :carto KG")))))
