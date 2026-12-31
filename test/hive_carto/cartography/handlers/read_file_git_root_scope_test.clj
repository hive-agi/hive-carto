(ns hive-carto.cartography.handlers.read-file-git-root-scope-test
  "read-file and the foreign-ops target on a file of an UNMANAGED repo (a
   .git root and no .hive-project.edn), the file two levels down. Before the
   fix both inferred the scope from the file's own directory, which is not an
   indexed scope, and answered 0 forms (an earlier bug report,
   review 2026-10-17: dirge src/extras/entity_db.rs)."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.file-scope :as file-scope]
            [hive-carto.cartography.handlers.foreign-ops :as foreign-ops]
            [hive-carto.cartography.handlers.read-file :as handler]
            [hive-carto.carto-editing.read-file :as rf]))

(defn- temp-dir
  [prefix]
  (.getCanonicalPath
   (.toFile (java.nio.file.Files/createTempDirectory
             prefix (make-array java.nio.file.attribute.FileAttribute 0)))))

(defn- delete-tree!
  [path]
  (doseq [f (reverse (file-seq (java.io.File. ^String path)))]
    (.delete ^java.io.File f)))

(defn- with-unmanaged-repo
  "Call (f root file) over a temp tree: ROOT/.git, ROOT/src/extras/lib.rs."
  [f]
  (let [root (temp-dir "carto-unmanaged-repo")
        dir  (doto (java.io.File. root "src/extras") (.mkdirs))
        file (java.io.File. dir "lib.rs")]
    (try
      (.mkdirs (java.io.File. root ".git"))
      (spit file "// keep this comment\nfn important() {}\n")
      (f root (.getAbsolutePath file))
      (finally (delete-tree! root)))))

(def ^:private entry
  {:id "rust-1" :project-id "root"
   :tags ["carto" "ns:rust.lib" "qn:rust.lib/important"
          "form:function" "vis:public" "line:2"]})

(defn- index-keyed-on
  "A read-file port whose index holds ENTRY under scope ROOT only."
  [root calls]
  (fn [{:keys [file scope mode region] :as request}]
    (swap! calls conj request)
    (rf/build-read-file
     {:file file :scope scope :mode mode :ns "rust.lib"
      :forms (if (= scope root) [entry] []) :region region
      :file-missing? (not (.exists (java.io.File. ^String file)))})))

(deftest owning-scope-of-an-unmanaged-file-is-its-git-root
  (with-unmanaged-repo
    (fn [root file]
      (is (= root (file-scope/owning-scope file))))))

(deftest owning-scope-is-the-production-read-file-port
  (with-unmanaged-repo
    (fn [root file]
      (is (= root ((:file-scope handler/default-ports) file))))))

(deftest read-file-without-scope-answers-the-git-root-and-its-forms
  (with-unmanaged-repo
    (fn [root file]
      (let [calls    (atom [])
            ports    {:file-scope    file-scope/owning-scope
                      :resolve-scope #(or % "server-cwd")
                      :tier-for-path #(when (.endsWith ^String % ".rs") :foreign)
                      :raw-source    rf/raw-source
                      :read-file     (index-keyed-on root calls)}
            payload  (fn [params]
                       (json/read-str (:text (handler/handle-read-file params ports))
                                      :key-fn keyword))
            inferred (payload {:file file :mode "auto"})
            explicit (payload {:file file :mode "auto" :scope "chosen"})]
        (testing "no :scope: the git root is the scope, and its forms answer"
          (is (= root (:scope (first @calls))))
          (is (= 1 (:form-count inferred)))
          (is (= ["rust.lib/important"] (mapv :qn (:forms inferred))))
          (is (= "// keep this comment\nfn important() {}\n" (:text inferred))))
        (testing "an explicit :scope still wins"
          (is (= "chosen" (:scope (second @calls))))
          (is (zero? (:form-count explicit))))))))

(deftest foreign-target-without-scope-locates-under-the-git-root
  (with-unmanaged-repo
    (fn [root file]
      (let [seen (atom nil)]
        (binding [foreign-ops/*locate* (fn [_qn pid] (reset! seen pid) nil)]
          (#'foreign-ops/target {:qn "rust.lib/important" :file file}))
        (is (= root @seen))))))
