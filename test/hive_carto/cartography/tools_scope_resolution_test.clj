(ns hive-carto.cartography.tools-scope-resolution-test
  "Tests for `derive-scope-from-cwd` walk-up loudness + :strict? opt-out.

   an earlier bug report — silent walk-up surfaced an ancestor
   project unintentionally. Fix: WARN log on walk-up + :strict? opt-out."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.java.io :as io]
            [taoensso.timbre :as log]
            [hive-carto.cartography.tools :as tools]))

(defn- mk-tmpdir!
  ^java.io.File [prefix]
  (let [f (java.io.File/createTempFile prefix "")]
    (.delete f)
    (.mkdirs f)
    f))

(defn- write-edn! [^java.io.File dir pid]
  (spit (io/file dir ".hive-project.edn")
        (pr-str {:project-id pid})))

(defn- capture-warns
  "Run thunk under a timbre appender that captures :warn messages.
   Returns [result captured-msgs]."
  [thunk]
  (let [warns (atom [])
        appender {:enabled?   true
                  :async?     false
                  :min-level  :warn
                  :rate-limit nil
                  :output-fn  :inherit
                  :fn         (fn [data]
                                (when (= :warn (:level data))
                                  (swap! warns conj
                                         (force (:msg_ data)))))}]
    [(log/with-merged-config
       {:appenders {:test-capture appender}}
       (thunk))
     @warns]))

(def derive-scope #'tools/derive-scope-from-cwd)

(def enrich #'tools/enrich-params-scope)

(deftest direct-dir-match-is-quiet
  (testing "When .hive-project.edn lives in start-dir, return pid silently."
    (let [d (mk-tmpdir! "carto-direct")]
      (try
        (write-edn! d "test-direct")
        (let [[pid _warns] (capture-warns
                            #(derive-scope {:directory (.getAbsolutePath d)}))]
          (is (= "test-direct" pid)))
        (finally
          (io/delete-file (io/file d ".hive-project.edn") :silent)
          (.delete d))))))

(deftest walk-up-resolves-but-warns
  (testing "When start-dir lacks .hive-project.edn, walk-up succeeds + WARNs."
    (let [parent (mk-tmpdir! "carto-walkup-parent")
          child  (io/file parent "subdir")]
      (.mkdirs child)
      (try
        (write-edn! parent "test-ancestor")
        (let [[pid warns] (capture-warns
                           #(derive-scope {:directory (.getAbsolutePath child)}))]
          (is (= "test-ancestor" pid))
          (is (some #(re-find #"walked up to ancestor" %) warns)
              (str "Expected walk-up WARN, got: " warns)))
        (finally
          (io/delete-file (io/file parent ".hive-project.edn") :silent)
          (.delete child)
          (.delete parent))))))

(deftest strict-opt-disables-walk-up
  (testing ":strict? true returns nil when no .hive-project.edn at start-dir."
    (let [parent (mk-tmpdir! "carto-strict-parent")
          child  (io/file parent "subdir")]
      (.mkdirs child)
      (try
        (write-edn! parent "should-not-resolve")
        (let [[pid warns] (capture-warns
                           #(derive-scope {:directory (.getAbsolutePath child)
                                     :strict?   true}))]
          (is (nil? pid))
          (is (some #(re-find #":strict\? set" %) warns)
              (str "Expected :strict? WARN, got: " warns)))
        (finally
          (io/delete-file (io/file parent ".hive-project.edn") :silent)
          (.delete child)
          (.delete parent))))))

(deftest strict-still-honors-direct-match
  (testing ":strict? true with direct-dir match returns pid (no warn)."
    (let [d (mk-tmpdir! "carto-strict-direct")]
      (try
        (write-edn! d "direct-strict")
        (let [[pid warns] (capture-warns
                           #(derive-scope {:directory (.getAbsolutePath d)
                                     :strict?   true}))]
          (is (= "direct-strict" pid))
          (is (empty? (filter #(re-find #":strict\?" %) warns))))
        (finally
          (io/delete-file (io/file d ".hive-project.edn") :silent)
          (.delete d))))))

;; -----------------------------------------------------------------------------
;; Index-command scope gate — scan/auto/sync must refuse to silently target the
;; MCP server's cwd. Kanban [CODEBASE-MAP-SCAN-SCOPE].
;; -----------------------------------------------------------------------------

(def explicit-scope? #'tools/explicit-scope?)

(deftest index-command-requires-explicit-scope
  (testing "scan/auto/sync error (not silently scan cwd) when no scope signal"
    (doseq [cmd ["scan" "auto" "sync"]]
      (let [{:keys [text]} (tools/handle-codebase-map {:command cmd})]
        (is (re-find #"refusing to index" text)
            (str cmd " should refuse without explicit scope, got: " text))))))

(deftest explicit-scope-truth-table
  (testing "recognizes :scope / :scopes / :directory; rejects blanks + absence"
    (is (explicit-scope? {:scope "hive-mcp"}))
    (is (explicit-scope? {:scopes ["a" "b"]}))
    (is (explicit-scope? {:directory "/tmp/x"}))
    (is (not (explicit-scope? {})))
    (is (not (explicit-scope? {:scope "   "})))
    (is (not (explicit-scope? {:scope ""})))
    (is (not (explicit-scope? {:scopes []})))
    (is (not (explicit-scope? {:directory ""})))))

(deftest read-command-not-gated
  (testing "non-index commands are not scope-gated — fn errors on qn, not scope"
    (let [{:keys [text]} (tools/handle-codebase-map {:command "fn"})]
      (is (not (re-find #"refusing to index" text)))
      (is (re-find #"qn" text)))))

(deftest file-param-derives-scope-from-its-project-quietly
  (testing "a bare :file (no :directory) resolves to the file's project via its
            parent-dir walk-up, and stays quiet — a file always sits below its root"
    (let [proj (mk-tmpdir! "carto-file-proj")
          sub  (io/file proj "sub")
          _    (.mkdirs sub)
          file (io/file sub "core.clj")]
      (try
        (write-edn! proj "test-file-scope")
        (spit file "(ns sub.core)")
        (let [[pid warns] (capture-warns
                           #(derive-scope {:file (.getAbsolutePath file)}))]
          (is (= "test-file-scope" pid))
          (is (empty? (filter #(re-find #"walked up to ancestor" %) warns))
              (str "file walk-up must be quiet, got: " warns)))
        (finally
          (io/delete-file (io/file proj ".hive-project.edn") :silent)
          (io/delete-file file :silent)
          (.delete sub)
          (.delete proj))))))

(deftest directory-wins-over-file-for-scope
  (testing "when both :directory and :file are given, :directory anchors scope"
    (let [pdir (mk-tmpdir! "carto-dirwins")
          fdir (mk-tmpdir! "carto-dirwins-file")
          file (io/file fdir "x.clj")]
      (try
        (write-edn! pdir "dir-project")
        (write-edn! fdir "file-project")
        (spit file "(ns x)")
        (let [[pid _] (capture-warns
                       #(derive-scope {:directory (.getAbsolutePath pdir)
                                 :file      (.getAbsolutePath file)}))]
          (is (= "dir-project" pid)))
        (finally
          (io/delete-file (io/file pdir ".hive-project.edn") :silent)
          (io/delete-file (io/file fdir ".hive-project.edn") :silent)
          (io/delete-file file :silent)
          (.delete pdir)
          (.delete fdir))))))

(deftest enrich-derives-scope-from-file-and-never-overwrites-explicit
  (testing "enrich-params-scope populates :scope from a bare :file, but an explicit
            :scope is never overwritten"
    (let [proj (mk-tmpdir! "carto-enrich")
          sub  (io/file proj "sub")
          _    (.mkdirs sub)
          file (io/file sub "core.clj")]
      (try
        (write-edn! proj "enrich-proj")
        (spit file "(ns sub.core)")
        (let [fp (.getAbsolutePath file)]
          (is (= "enrich-proj" (:scope (enrich {:file fp}))))
          (is (= "explicit"    (:scope (enrich {:scope "explicit" :file fp})))))
        (finally
          (io/delete-file (io/file proj ".hive-project.edn") :silent)
          (io/delete-file file :silent)
          (.delete sub)
          (.delete proj))))))

(deftest enrich-preserves-an-explicit-directory-as-an-unambiguous-root
  (testing "directory-derived scan scope survives duplicate project IDs"
    (let [proj (mk-tmpdir! "carto-enrich-directory")
          sub  (io/file proj "src")]
      (try
        (write-edn! proj "duplicate-id")
        (.mkdirs sub)
        (is (= (.getCanonicalPath proj)
               (:scope (enrich {:directory (.getAbsolutePath sub)}))))
        (finally
          (io/delete-file (io/file proj ".hive-project.edn") :silent)
          (.delete sub)
          (.delete proj))))))

(deftest enrich-keeps-a-directory-inside-a-linked-worktree-on-the-worktree
  (testing "a bare :directory inside a linked worktree scopes to the worktree, not to the main checkout above it"
    (let [main   (mk-tmpdir! "carto-enrich-wt-main")
          wt     (io/file main ".claude" "worktrees" "topic")
          src    (io/file wt "src")
          sub    (io/file wt "sub")
          subsrc (io/file sub "src")]
      (try
        (write-edn! main "wt-parent")
        (.mkdirs (io/file main ".git"))
        (.mkdirs src)
        (.mkdirs subsrc)
        (spit (io/file wt ".git")
              (str "gitdir: " (.getPath main) "/.git/worktrees/topic\n"))
        (is (= (.getCanonicalPath wt)
               (:scope (enrich {:directory (.getAbsolutePath src)})))
            "the worktree root wins over the ancestor manifest above it")
        (write-edn! sub "wt-sub")
        (is (= (.getCanonicalPath sub)
               (:scope (enrich {:directory (.getAbsolutePath subsrc)})))
            "a manifest root BELOW the worktree root is the nearer root and wins")
        (finally
          (doseq [^java.io.File f (reverse (file-seq main))]
            (.delete f)))))))

(deftest enrich-scopes-a-manifest-less-directory-to-itself
  (testing "an explicit :directory with no manifest anywhere above it becomes
            a path-keyed scope instead of falling through to the server cwd"
    (let [d   (mk-tmpdir! "carto-enrich-no-manifest")
          sub (io/file d "src")]
      (try
        (.mkdirs sub)
        (is (= (.getCanonicalPath d)
               (:scope (enrich {:directory (.getAbsolutePath d)}))))
        (is (= (.getCanonicalPath sub)
               (:scope (enrich {:directory (.getAbsolutePath sub)})))
            "no root above it, so the directory is its own root")
        (finally
          (.delete sub)
          (.delete d))))))

(deftest enrich-stamps-scope-provenance
  (testing "a scope the caller named is stamped :explicit"
    (doseq [params [{:scope "named"}
                    {:scopes ["a" "b"]}
                    {:directory "/tmp"}
                    {:paths ["/tmp/x.clj"]}]]
      (is (= :explicit (:scope-source (enrich params))) (pr-str params))))
  (testing "a scope nobody named, with no caller cwd, is stamped :server-cwd, so
            a handler can report that the project it searched was a guess"
    (is (= :server-cwd (:scope-source (enrich {:command "structural-grep"
                                                     :name-pattern "x"}))))))
