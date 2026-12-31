(ns hive-carto.cartography.worktree.locate-test
  "Finding the worktree of a branch: the answers, and how many files each one
   costs. The fixture is the FILES git writes, hand-built, so no process runs."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.worktree :as wt]
            [hive-carto.cartography.worktree.locate :as locate])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- tmp-dir ^File []
  (.getCanonicalFile
   (.toFile (Files/createTempDirectory "carto-locate" (into-array FileAttribute [])))))

(defn- spit-file! [^File f content]
  (io/make-parents f)
  (spit f content))

(defn- delete-tree! [^File f]
  (run! delete-tree! (.listFiles f))
  (.delete f))

(defn- head! [main worktree-name head]
  (spit-file! (io/file main ".git" "worktrees" worktree-name "HEAD") (str head "\n")))

(defn- add-worktree!
  "Register worktree `worktree-name` of `main` on `branch`, rooted at `dir`."
  [main worktree-name branch dir]
  (let [admin (io/file main ".git" "worktrees" worktree-name)]
    (head! main worktree-name (str "ref: refs/heads/" branch))
    (spit-file! (io/file admin "commondir") "../..\n")
    (spit-file! (io/file admin "gitdir") (str (io/file dir ".git") "\n"))
    (spit-file! (io/file dir ".git") (str "gitdir: " admin "\n"))
    (str dir)))

(defn- checkout!
  "A main checkout at `main` with worktrees w0..w<n-1> on branches b/0..b/<n-1>."
  [main n]
  (spit-file! (io/file main ".git" "HEAD") "ref: refs/heads/main\n")
  (dotimes [i n]
    (add-worktree! main (str "w" i) (str "b/" i) (io/file (str main "-wt") (str "w" i))))
  (str main))

(defn- reads-of
  "[answer, names of the files read] of `(f)`."
  [f]
  (let [seen (atom [])
        read-file wt/*read-file*]
    (binding [wt/*read-file* (fn [^File file]
                               (swap! seen conj (.getName file))
                               (read-file file))]
      (let [answer (f)]
        [answer @seen]))))

(def ^:private worktrees 30)

(deftest a-first-lookup-reads-one-worktree-and-no-more-than-every-head
  (let [main (checkout! (io/file (tmp-dir) "main") worktrees)]
    (doseq [i (range worktrees)
            :let [[answer reads] (reads-of #(locate/locate (atom {}) main (str "b/" i)))]]
      (is (= (str main "-wt/w" i) answer))
      (is (= {"gitdir" 1 ".git" 1} (dissoc (frequencies reads) "HEAD")))
      (is (<= (get (frequencies reads) "HEAD") worktrees)))
    (testing "a branch nobody has costs the HEADs alone"
      (is (= [nil {"HEAD" worktrees}]
             (update (reads-of #(locate/locate (atom {}) main "b/none")) 1 frequencies))))))

(deftest a-remembered-worktree-costs-three-reads
  (let [main  (checkout! (io/file (tmp-dir) "main") worktrees)
        cache (atom {})
        first-answer (locate/locate cache main "b/7")]
    (is (= [first-answer ["HEAD" "gitdir" ".git"]]
           (reads-of #(locate/locate cache main "b/7"))))))

(deftest a-remembered-worktree-answers-only-while-it-is-true
  (let [root  (tmp-dir)
        main  (checkout! (io/file root "main") 3)
        ask   (let [cache (atom {})] #(locate/locate cache main %))
        w1    (ask "b/1")]
    (is (= (str main "-wt/w1") w1))
    (testing "the worktree switched to another branch"
      (head! main "w1" "ref: refs/heads/b/renamed")
      (is (nil? (ask "b/1")))
      (is (= w1 (ask "b/renamed"))))
    (testing "the branch moved to another worktree"
      (head! main "w2" "ref: refs/heads/b/1")
      (is (= (str main "-wt/w2") (ask "b/1"))))
    (testing "the worktree is gone from disk and still registered"
      (delete-tree! (io/file main "../main-wt/w2"))
      (is (nil? (ask "b/1"))))
    (testing "the branch is checked out again elsewhere"
      (is (= (str root "/again") (add-worktree! main "w9" "b/1" (io/file root "again"))))
      (is (= (str root "/again") (ask "b/1"))))
    (testing "it was copied and repaired, so git now registers the copy"
      (is (= (str root "/copy") (add-worktree! main "w9" "b/1" (io/file root "copy"))))
      (is (.isFile (io/file root "again" ".git")) "the original is still there")
      (is (= (str root "/copy") (ask "b/1"))))
    (testing "its directory now belongs to another repository, on the same branch"
      (let [other (checkout! (io/file root "other") 0)]
        (add-worktree! other "w9" "b/1" (io/file root "copy"))
        (is (.isDirectory (io/file main ".git" "worktrees" "w9")) "not pruned here")
        (is (nil? (ask "b/1")))
        (is (= (str root "/copy") (locate/locate (atom {}) other "b/1")))))))

(deftest a-miss-is-looked-up-again
  (let [root  (tmp-dir)
        main  (checkout! (io/file root "main") 1)
        cache (atom {})]
    (is (nil? (locate/locate cache main "b/new")))
    (is (= {} @cache))
    (is (= (add-worktree! main "new" "b/new" (io/file root "new"))
           (locate/locate cache main "b/new")))))

(deftest a-nested-worktree-is-judged-against-every-nested-checkout-each-time
  (let [root  (tmp-dir)
        a     (checkout! (io/file root "a") 0)
        b     (checkout! (io/file root "b") 0)
        cache (atom {})
        in-a  (add-worktree! a "x" "same" (io/file root ".wt" "a"))]
    (is (= in-a (locate/locate cache (str root) "same")))
    (add-worktree! b "x" "same" (io/file root ".wt" "b"))
    (is (nil? (locate/locate cache (str root) "same"))
        "now two nested checkouts have it")))

(deftest a-detached-worktree-is-found-by-its-label
  (let [main (checkout! (io/file (tmp-dir) "main") 2)]
    (head! main "w1" (str/join (repeat 4 "0123456789")))
    (is (= (str main "-wt/w1") (locate/locate (atom {}) main "detached-012345678901")))))

(deftest a-full-cache-starts-over
  (let [main  (checkout! (io/file (tmp-dir) "main") 2)
        cache (atom (into {} (map (fn [i] [["/gone" (str i)] (io/file "/gone")]))
                          (range locate/max-remembered)))]
    (is (= (str main "-wt/w0") (locate/locate cache main "b/0")))
    (is (= [[main "b/0"]] (keys @cache)))
    (locate/locate cache main "b/1")
    (is (= 2 (count @cache)))))

(deftest nothing-to-look-in-is-nil
  (is (nil? (locate/locate-worktree nil "b/1")))
  (is (nil? (locate/locate-worktree "/nonexistent/xyzzy" "b/1")))
  (is (nil? (locate/locate-worktree (str (tmp-dir)) nil))))
