;; A worktree read masks the parent rows it inherits PER FILE, not per qn
;;: a form the worktree deleted from a file
;; it changed must not answer from main's row, with main's body glued to a
;; worktree path and line.
(ns hive-carto.cartography.worktree-file-mask-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.bridges :as bridges]
            [hive-carto.carto-editing.write-diff :as wdiff]
            [hive-carto.cartography.entry-query :as eq]
            [hive-carto.cartography.handlers.resolve-support :as resolve-support]
            [hive-carto.cartography.worktree.file-mask :as fm])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

;; ---------------------------------------------------------------------------
;; Domain
;; ---------------------------------------------------------------------------

(def ^:private mask
  {:pid "acme@feat~x" :main-dir "/main" :worktree-dir "/wt" :delta #{"src/a.clj"}})

(defn- row [pid file qn]
  (cond-> {:id (str pid ":" qn) :project-id pid :tags ["carto" (str "qn:" qn)]}
    file (update :tags conj (str "file:" file))))

(deftest a-parent-row-for-a-delta-file-is-hidden-whatever-its-qn
  (let [gone   (row "acme" "/main/src/a.clj" "a/deleted")
        kept   (row "acme" "/main/src/b.clj" "b/untouched")
        own    (row "acme@feat~x" "/wt/src/a.clj" "a/still-here")
        nofile (row "acme" nil "c/meta")]
    (is (= [kept own nofile] (fm/mask-rows mask [gone kept own nofile]))
        "the deleted form's parent row is masked because its FILE is the worktree's")
    (is (= [gone kept] (fm/mask-rows nil [gone kept])) "no worktree, no mask")))

(deftest an-unknown-delta-still-masks-the-files-the-worktree-indexed
  (let [m    (assoc mask :delta nil)
        gone (row "acme" "/main/src/a.clj" "a/deleted")
        own  (row "acme@feat~x" "/wt/src/a.clj" "a/kept")
        far  (row "acme" "/main/src/b.clj" "b/x")]
    (is (= [own far] (fm/mask-rows m [gone own far])))
    (is (= [gone far] (fm/mask-rows m [gone far]))
        "with neither a delta nor an own row, nothing is hidden")))

(deftest mask-for-names-only-a-worktree
  (let [opts {:worktree-fn  (fn [_] {:scope-id "acme@feat~x" :main-dir "/main" :worktree-dir "/wt"})
              :delta-fn     (fn [_ _] {:changed ["src/a.clj"] :untracked ["src/n.clj"]})
              :canonical-fn identity}]
    (is (nil? (fm/mask-for "acme" opts)))
    (is (nil? (fm/mask-for nil opts)))
    (is (= {:pid "acme@feat~x" :main-dir "/main" :worktree-dir "/wt"
            :delta #{"src/a.clj" "src/n.clj"}}
           (fm/mask-for "acme@feat~x" opts)))
    (is (nil? (:delta (fm/mask-for "acme@feat~x" (assoc opts :delta-fn (constantly nil)))))
        "git that cannot answer is an unknown delta, never an empty one")))

;; ---------------------------------------------------------------------------
;; A real worktree: the resolver behind read-form / write-form
;; ---------------------------------------------------------------------------

(defn- git! [dir & args]
  (let [{:keys [exit err]} (apply sh/sh "git" "-C" (str dir)
                                  "-c" "user.name=t" "-c" "user.email=t@t"
                                  "-c" "commit.gpgsign=false" args)]
    (assert (zero? exit) err)))

(defn- worktree-fixture
  "A main checkout declaring `fm-fixture` with src/a.clj holding `kept` and
   `gone`, and a linked worktree on `feat/x` whose copy of a.clj drops `gone`."
  []
  (let [root (.toFile (Files/createTempDirectory "carto-fm" (into-array FileAttribute [])))
        main (io/file root "main")
        wt   (io/file root "wt")]
    (io/make-parents (io/file main "src" "a.clj"))
    (spit (io/file main ".hive-project.edn") (pr-str {:project-id "fm-fixture"}))
    (spit (io/file main "src" "a.clj") "(ns a)\n\n(defn kept [] 1)\n\n(defn gone [] 2)\n")
    (git! main "init" "-q" "-b" "main")
    (git! main "add" ".")
    (git! main "commit" "-q" "-m" "init")
    (git! main "worktree" "add" "-q" "-b" "feat/x" (.getPath wt))
    (spit (io/file wt "src" "a.clj") "(ns a)\n\n(defn kept [] 1)\n")
    {:main (.getCanonicalPath main) :wt (.getCanonicalPath wt)}))

(defn- facade-stub
  "The :carto facade as a port: every query answers the PARENT's rows for
   src/a.clj, as an index built from main and never told of the deletion."
  [main]
  (fn [_opts]
    [{:id "p-gone" :project-id "fm-fixture"
      :tags ["carto" "ns:a" "qn:a/gone" (str "file:" main "/src/a.clj") "line:5"]}]))

(deftest a-form-deleted-in-the-worktree-does-not-resolve-from-main
  (fm/clear-delta-cache!)
  (let [{:keys [main wt]} (worktree-fixture)
        stub              (facade-stub main)]
    (with-redefs [bridges/try-resolve (fn [sym] (when (= sym eq/facade-sym) stub))]
      (testing "the worktree scope reports the form as gone, naming the parent copy"
        (let [diag (wdiff/resolve-fn-name-to-location* "a/gone" wt)]
          (is (nil? (:resolved/loc diag))
              "never main's body at a worktree path and line")
          (is (= :resolved/worktree-shadowed (:resolved/miss diag)))
          (is (= (str main "/src/a.clj") (get-in diag [:resolved/data :parent-file])))
          (is (re-find #"parent checkout still holds it"
                       (resolve-support/miss-explanation
                        "a/gone" wt {:resolved/miss (:resolved/miss diag)
                                     :resolved/data (:resolved/data diag)})))))
      (testing "the parent scope still answers the form from main"
        (let [loc (:resolved/loc (wdiff/resolve-fn-name-to-location* "a/gone" main))]
          (is (= (str main "/src/a.clj") (:file loc)))
          (is (= 5 (:line loc))))))
    (testing "a delta file is never rebased onto the worktree's different copy"
      (is (= (str main "/src/a.clj") (fm/rebase-into-worktree wt (str main "/src/a.clj")))))))
