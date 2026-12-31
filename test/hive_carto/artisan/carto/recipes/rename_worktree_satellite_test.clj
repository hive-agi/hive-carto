;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.recipes.rename-worktree-satellite-test
  "rename-symbol (and every satellite-sites consumer) under a linked-worktree
   scope addresses the WORKTREE's copy of each file that declares a contract,
   never the main checkout's path a parent index row carries
.

   The fixture is the on-disk shape git produces for a linked worktree. The
   index is the injected ports (`:resolve-fn`, `:callers-fn`, `:schemas-fn`),
   answering the MAIN checkout's rows the way a parent index does. One
   contract file, `legacy-rel`, exists in main only: the worktree's branch
   deleted it, so under the worktree scope it is not a site at all."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.artisan.carto.recipes.rename :as rename]
            [hive-carto.carto-editing.satellite-sites :as sites])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private qn "demo.core/greet")
(def ^:private caller-qn "demo.use/run")
(def ^:private core-rel "src/demo/core.clj")
(def ^:private schemas-rel "src/demo/schemas.clj")
(def ^:private legacy-rel "src/demo/legacy.clj")
(def ^:private core-source
  (str "(ns demo.core\n  (:require [malli.core :as m]))\n\n"
       "(defn greet [x] (str \"hi \" x))\n\n"
       "(m/=> greet [:=> [:cat :string] :string])\n"))
(def ^:private schemas-source
  (str "(ns demo.schemas\n  (:require [demo.core :as core]\n            [malli.core :as m]))\n\n"
       "(m/=> core/greet [:=> [:cat :string] :string])\n"))
(def ^:private legacy-source
  (str "(ns demo.legacy\n  (:require [demo.core :as core]\n            [malli.core :as m]))\n\n"
       "(m/=> core/greet [:=> [:cat :any] :string])\n"))

(defn- spit-file! [^java.io.File f ^String content]
  (io/make-parents f)
  (spit f content))

(defn- fixture
  "`<tmp>/main` and its linked worktree `<tmp>/wt` (branch feat/x), both
   declaring one project-id and both holding the subject's file (with its own
   satellite) and a sibling contract file. `legacy-rel` is in main only."
  []
  (let [root     (.toFile (Files/createTempDirectory "carto-rn-wt" (into-array FileAttribute [])))
        main     (io/file root "main")
        wt       (io/file root "wt")
        wt-admin (io/file main ".git" "worktrees" "wt1")]
    (spit-file! (io/file main ".git" "HEAD") "ref: refs/heads/main\n")
    (spit-file! (io/file main ".hive-project.edn") (pr-str {:project-id "rn-wt-demo"}))
    (spit-file! (io/file wt-admin "commondir") "../..\n")
    (spit-file! (io/file wt-admin "HEAD") "ref: refs/heads/feat/x\n")
    (spit-file! (io/file wt-admin "gitdir") (str (.getPath (io/file wt ".git")) "\n"))
    (spit-file! (io/file wt ".git") (str "gitdir: " (.getPath wt-admin) "\n"))
    (spit-file! (io/file wt ".hive-project.edn") (pr-str {:project-id "rn-wt-demo"}))
    (doseq [dir [main wt]]
      (spit-file! (io/file dir core-rel) core-source)
      (spit-file! (io/file dir schemas-rel) schemas-source))
    (spit-file! (io/file main legacy-rel) legacy-source)
    {:main (.getCanonicalPath main) :wt (.getCanonicalPath wt)}))

(defn- in [root rel] (str root "/" rel))

(defn- parent-row-schemas
  "`:has-schema` port answering the main checkout's paths, as a parent index
   row does: the subject's own file, the sibling, and the main-only file."
  [main]
  (fn [_] [{:file (in main core-rel)}
           {:file (in main schemas-rel)}
           {:file (in main legacy-rel)}]))

(defn- index-ports
  "The index ports rename-symbol reads, every one answering the main
   checkout's rows the way a parent index does: the subject resolves to main's
   file, `caller-qn` calls it, and its contracts are `parent-row-schemas`."
  [main]
  {:resolve-fn (fn [q _scope]
                 (case q
                   "demo.core/greet" {:qn q :file (in main core-rel) :line 4
                                      :form-text "(defn greet [x] (str \"hi \" x))"}
                   "demo.use/run"    {:qn q :file (in main "src/demo/use.clj") :line 3
                                      :form-text "(defn run [] (core/greet \"a\"))"}
                   nil))
   :callers-fn (fn [_] [{:qn caller-qn}])
   :schemas-fn (parent-row-schemas main)})

(defn- ops [p] (patch/flatten-patch p))

(defn- positional-files
  "The :file of every positional (satellite) replace op in patch `p`."
  [p]
  (into #{}
        (comp (map :target)
              (filter #(= :target/file-position (:adt/variant %)))
              (map :file))
        (ops p)))

(defn- rename-in [scope main]
  (rename/rename-symbol (merge {:qn qn :new-name "hello" :scope scope}
                               (index-ports main))))

(deftest rename-in-worktree-names-only-worktree-files
  (let [{:keys [main wt]} (fixture)
        files (positional-files (rename-in wt main))]
    (testing "the subject's own and the sibling's satellites are rewritten in the worktree"
      (is (= #{(in wt core-rel) (in wt schemas-rel)} files) (pr-str files)))
    (testing "the main-only contract file is not a site under the worktree scope"
      (is (not-any? #(str/starts-with? % (str main "/")) files) (pr-str files)))))

(deftest rename-under-main-keeps-every-main-satellite
  (testing "the main-only file is a site under the main scope; nothing is dropped"
    (let [{:keys [main]} (fixture)
          files (positional-files (rename-in main main))]
      (is (= #{(in main core-rel) (in main schemas-rel) (in main legacy-rel)} files)
          (pr-str files)))))

(deftest rename-reads-callers-through-the-callers-port
  (let [{:keys [main wt]} (fixture)
        caller-op (some #(when (= caller-qn (:qn %)) %) (ops (rename-in wt main)))]
    (is (some? caller-op) "the caller the :callers-fn port names is rewritten")
    (is (str/includes? (str (:new-body caller-op)) "core/hello"))))

(deftest satellite-files-rebases-dedupes-and-bounds
  (let [{:keys [main wt]} (fixture)]
    (testing "the subject's own main-row file is answered with the worktree copy"
      (is (= #{(in wt core-rel)}
             (sites/satellite-files {:qn qn :scope wt :file (in main core-rel)
                                     :schemas-fn (fn [_] [])}))))
    (testing "main's rows and the worktree's own copy of a file collapse to one; main-only drops"
      (is (= #{(in wt core-rel) (in wt schemas-rel)}
             (sites/satellite-files {:qn qn :scope wt :file (in wt core-rel)
                                     :schemas-fn (parent-row-schemas main)}))))
    (testing "under the main scope every main file stays"
      (is (= #{(in main core-rel) (in main schemas-rel) (in main legacy-rel)}
             (sites/satellite-files {:qn qn :scope main :file (in main core-rel)
                                     :schemas-fn (parent-row-schemas main)}))))))

(deftest foreign-sites-judges-the-rebased-own-file
  (testing "with main's row as :file, the subject's own satellite is not foreign"
    (let [{:keys [main wt]} (fixture)
          foreign (sites/foreign-sites {:qn qn :scope wt :file (in main core-rel)
                                        :schemas-fn (parent-row-schemas main)})]
      (is (= [(in wt schemas-rel)] (mapv :file foreign)) (pr-str (mapv :file foreign))))))

(deftest strip-plan-never-writes-main-under-a-worktree-scope
  (let [{:keys [main wt]} (fixture)
        plan (sites/strip-plan {:qn qn :scope wt :file (in main core-rel)
                                :schemas-fn (parent-row-schemas main)})]
    (is (= #{(in wt core-rel) (in wt schemas-rel)} (set (keys plan))) (pr-str (keys plan)))))
