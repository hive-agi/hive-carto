(ns hive-carto.cartography.file-scope-trifecta-test
  "Schema, property and mutation checks for the scope a raw-splice write is
   filed under. The friction: with no scope, a splice of a malli checkout was
   reindexed under the server's own project (hive-mcp), not malli."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-schemas.test :as hst]
            [hive-test.properties :refer [defprop-metamorphic]]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.file-scope :as file-scope]))

(def ^:private candidate-cases
  [{:explicit "malli" :managed "hive-mcp" :git-root "/g" :parent "/g/src"}
   {:explicit "" :managed "hive-shape" :git-root "/g" :parent "/g/src"}
   {:explicit nil :managed nil :git-root "/r/PP/malli" :parent "/r/PP/malli/src/malli"}
   {:managed nil :git-root nil :parent "/tmp/fixture"}
   {:explicit "  " :git-root nil :parent "/tmp/x"}])

(def ^:private CandidateCase (into [:enum] candidate-cases))

(defn- pick-law
  "The most specific present candidate wins; a blank explicit scope is absent."
  [{:keys [explicit managed git-root parent]} out]
  (= out (cond (and explicit (not (str/blank? explicit))) explicit
               managed managed
               git-root git-root
               :else parent)))

(hst/deftrifecta-from-schema pick-scope-contract
  #'file-scope/pick-scope
  {:in CandidateCase
   :out :string
   :rel pick-law
   :contract true
   :num-tests 40
   :seed 0
   :n-cases 5})

(defn- temp-dir ^java.io.File [prefix]
  (.toFile (java.nio.file.Files/createTempDirectory
            prefix (make-array java.nio.file.attribute.FileAttribute 0))))

(defonce ^:private git-repo
  (let [root (temp-dir "file-scope-git")]
    (.mkdirs (io/file root ".git"))
    (.getCanonicalPath root)))

(defn- scope-of-file
  "write-scope of a file at `segments` below the shared temp git repo."
  [{:keys [segments]}]
  (let [f (apply io/file git-repo (conj (vec segments) "core.clj"))]
    (file-scope/write-scope (str f) nil)))

(def ^:private gen-segments
  (gen/vector (gen/elements ["src" "a" "b" "test" "impl"]) 0 4))

(defprop-metamorphic a-file-anywhere-in-a-git-repo-is-filed-under-its-root
  scope-of-file
  #(update % :segments conj "deeper")
  =
  (gen/fmap (fn [s] {:segments s}) gen-segments)
  {:num-tests 40})

(deftest the-git-root-is-the-scope-of-an-unmanaged-repo
  (is (= git-repo (scope-of-file {:segments ["src" "malli"]}))))

(deftest a-file-outside-any-repo-is-filed-under-its-directory
  (let [dir (.getCanonicalPath (temp-dir "file-scope-bare"))
        f   (str (io/file dir "x.rs"))]
    (is (= dir (file-scope/write-scope f nil)))
    (testing "never the server's own project"
      (is (not= (config/resolve-scope-or-pwd nil) (file-scope/write-scope f nil))))))

(deftest an-explicit-scope-wins
  (is (= "/r/PP/malli"
         (file-scope/write-scope (str (io/file git-repo "src" "a.clj")) "/r/PP/malli"))))

(deftest ancestor-dirs-walks-to-the-root
  (is (= ["/a/b/c" "/a/b" "/a" "/"] (file-scope/ancestor-dirs "/a/b/c"))))
