(ns hive-carto.cartography.worktree.file-mask-read-count-test
  "`mask-for` describes the worktree it names once, and the scope-addressed
   masks do nothing at all for a scope that cannot name a worktree."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.scope :as scope]
            [hive-carto.cartography.worktree :as wt]
            [hive-carto.cartography.worktree.file-mask :as fm])
  (:import [java.io File]))

(defn- tmp-dir ^File []
  (.getCanonicalFile
   (.toFile (java.nio.file.Files/createTempDirectory
             "carto-fm-reads" (make-array java.nio.file.attribute.FileAttribute 0)))))

(defn- spit-file! [^File f content]
  (io/make-parents f)
  (spit f content))

(defn- delete-tree! [^File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)] (delete-tree! c)))
  (.delete f))

(defn- fs-fixture
  "main checkout at `<root>/main` declaring `pid` and a linked worktree at
   `<root>/wt`, hand-built so no git process runs."
  [root pid]
  (let [main  (io/file root "main")
        wtd   (io/file root "wt")
        admin (io/file main ".git" "worktrees" "wt1")]
    (spit-file! (io/file main ".git" "HEAD") "ref: refs/heads/main\n")
    (spit-file! (io/file main ".hive-project.edn") (pr-str {:project-id pid}))
    (spit-file! (io/file admin "commondir") "../..\n")
    (spit-file! (io/file admin "HEAD") "ref: refs/heads/feat/x\n")
    (spit-file! (io/file admin "gitdir") (str (.getPath (io/file wtd ".git")) "\n"))
    (spit-file! (io/file wtd ".git") (str "gitdir: " (.getPath admin) "\n"))
    (spit-file! (io/file wtd ".hive-project.edn") (pr-str {:project-id pid}))
    (spit-file! (io/file wtd "src" "a.clj") "(ns a)\n")
    {:main main :wt (.getPath wtd)}))

(defmacro ^:private with-fixture [[sym pid] & body]
  `(let [root# (tmp-dir)
         m#    (assoc (fs-fixture root# ~pid)
                      :scope-id (wt/scope-id ~pid "feat/x"))
         ~sym  m#]
     (try
       (scope/cached-project-dir ~pid (constantly (.getPath ^File (:main m#))))
       ~@body
       (finally
         (scope/clear-project-dir-cache!)
         (delete-tree! root#)))))

(defn- counting-describe
  "Run `(f)` with `worktree/describe` wrapped; -> [answer describe-calls]."
  [f]
  (let [calls (atom 0)
        orig  wt/describe]
    (with-redefs [wt/describe (fn [& args] (swap! calls inc) (apply orig args))]
      (let [answer (f)]
        [answer @calls]))))

(deftest mask-for-describes-a-worktree-path-once
  (with-fixture [{:keys [wt]} "fm-reads-pid"]
    (let [[mask calls] (counting-describe #(fm/mask-for wt nil))]
      (is (= "fm-reads-pid@feat~x" (:pid mask)))
      (is (= 1 calls) "one describe, not one per resolver"))))

(deftest mask-for-on-a-worktree-scope-id-reads-no-canonical-id
  (with-fixture [{:keys [scope-id]} "fm-reads-id-pid"]
    (let [canon (atom 0)
          orig  config/canonical-project-id]
      (with-redefs [config/canonical-project-id
                    (fn [& args] (swap! canon inc) (apply orig args))]
        (let [mask (fm/mask-for scope-id nil)]
          (is (= scope-id (:pid mask)))
          (is (zero? @canon) "a worktree scope id needs no canonical-project-id"))))))

(deftest a-bare-project-id-builds-no-mask
  (with-fixture [_ "fm-reads-bare-pid"]
    (with-redefs [config/canonical-project-id
                  (fn [& _] (throw (ex-info "canonical-project-id called" {})))
                  config/worktree-of-scope
                  (fn [& _] (throw (ex-info "worktree-of-scope called" {})))]
      (testing "mask-scope-rows returns the rows untouched"
        (let [rows [{:id "r1" :project-id "fm-reads-bare-pid" :tags ["carto"]}]]
          (is (= rows (fm/mask-scope-rows "fm-reads-bare-pid" rows)))))
      (testing "mask-scope-edge-rows returns the rows untouched"
        (let [rows [{:file "/x/a.clj"}]]
          (is (= rows (fm/mask-scope-edge-rows "fm-reads-bare-pid" rows))))))))
