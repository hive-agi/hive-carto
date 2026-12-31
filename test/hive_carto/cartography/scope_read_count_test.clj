(ns hive-carto.cartography.scope-read-count-test
  "The scope resolvers read a `.hive-project.edn` through the byte reader
   (`worktree/*read-file*`), once per manifest, and stay small enough per call
   to keep off the request path's allocation budget."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scope :as scope]
            [hive-carto.cartography.worktree :as wt])
  (:import [java.io File]
           [java.lang.management ManagementFactory]))

(defn- temp-dir ^File []
  (.getCanonicalFile
   (.toFile (java.nio.file.Files/createTempDirectory
             "carto-scope-reads" (make-array java.nio.file.attribute.FileAttribute 0)))))

(defn- spit-file! [^File f content]
  (io/make-parents f)
  (spit f content))

(defn- delete-tree! [^File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)] (delete-tree! c)))
  (.delete f))

(defmacro ^:private with-project [[sym] & body]
  `(let [~sym (temp-dir)]
     (try ~@body (finally (delete-tree! ~sym)))))

(defn- project-at
  "A checkout at `<root>/proj` declaring `pid`, with a nested `src/a` dir."
  [^File root pid]
  (let [proj (io/file root "proj")]
    (spit-file! (io/file proj ".hive-project.edn") (pr-str {:project-id pid}))
    (.mkdirs (io/file proj "src" "a"))
    proj))

(defn- reads-of
  "[answer, the files read through the byte reader] of `(f)`."
  [f]
  (let [seen      (atom [])
        read-file wt/*read-file*]
    (binding [wt/*read-file* (fn [^File file]
                               (swap! seen conj (.getName file))
                               (read-file file))]
      (let [answer (f)]
        [answer @seen]))))

(deftest ancestor-project-id-reads-one-manifest-through-the-byte-reader
  (with-project [root]
    (let [proj (project-at root "reads-pid")
          src  (io/file proj "src" "a")
          [pid reads] (reads-of #(scope/ancestor-project-id (.getPath src)))]
      (is (= "reads-pid" pid))
      (is (= [".hive-project.edn"] reads)
          "the manifest is read once, through the seam"))))

(deftest direct-project-id-reads-one-manifest-through-the-byte-reader
  (with-project [root]
    (let [proj (project-at root "reads-direct-pid")
          [pid reads] (reads-of #(scope/direct-project-id (.getPath proj)))]
      (is (= "reads-direct-pid" pid))
      (is (= [".hive-project.edn"] reads)))))

(deftest the-dir-resolvers-read-one-manifest-each-through-the-byte-reader
  (with-project [root]
    (let [proj (project-at root "reads-dir-pid")
          src  (io/file proj "src" "a")
          [dir reads] (reads-of #(scope/ancestor-project-dir (.getPath src)))]
      (is (= (.getCanonicalPath proj) dir))
      (is (= [".hive-project.edn"] reads)))
    (let [proj (project-at root "reads-for-pid")
          src  (io/file proj "src" "a")
          [dir reads] (reads-of #(scope/ancestor-dir-for-pid (.getPath src) "reads-for-pid"))]
      (is (= (.getCanonicalPath proj) dir))
      (is (= [".hive-project.edn"] reads)))))

(deftest a-manifest-change-is-seen-on-the-next-read
  (with-project [root]
    (let [proj     (project-at root "reads-before")
          manifest (io/file proj ".hive-project.edn")
          src      (io/file proj "src" "a")]
      (is (= "reads-before" (scope/ancestor-project-id (.getPath src))))
      (spit-file! manifest (pr-str {:project-id "reads-after"}))
      (.setLastModified manifest (+ 5000 (.lastModified manifest)))
      (is (= "reads-after" (scope/ancestor-project-id (.getPath src))))
      (is (= "reads-after" (scope/direct-project-id (.getPath proj)))))))

(defn- thread-alloc []
  (.getThreadAllocatedBytes
   ^com.sun.management.ThreadMXBean (ManagementFactory/getThreadMXBean)
   (.getId (Thread/currentThread))))

(def ^:private per-call-bound
  "The request path's per-call budget for this lookup (an earlier bug report: under 20 KB per call)."
  (* 20 1024))

(deftest a-manifest-lookup-allocates-under-20k
  (with-project [root]
    (let [proj (project-at root "alloc-pid")
          src  (io/file proj "src" "a")
          path (.getPath src)]
      (dotimes [_ 20] (scope/ancestor-project-id path))
      (let [a0 (thread-alloc)]
        (dotimes [_ 10] (scope/ancestor-project-id path))
        (let [kb (/ (- (thread-alloc) a0) 10 1024.0)]
          (is (< kb 20) (str "ancestor-project-id allocated " kb " KB per call")))))))
