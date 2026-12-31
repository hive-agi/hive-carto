(ns hive-carto.cartography.handlers.core-test
  "Regression tests for `handle-sync`.

  Context: earlier the carto-propagation path was updating the stored
  file-hash entries (used by `query-stale`) as part of its async snippet
  refresh. That caused a false-negative: a carto mutation + `handle-sync`
  immediately after would see stored == current and report 'Everything
  up to date', even though the user intended to force-rescan that file.

  Fix is two-pronged:
    1. Propagation no longer owns hashes (see carto_editing/propagation.clj).
    2. `handle-sync` accepts a `:paths` escape hatch to force-rescan the
       listed files regardless of the hash-delta query result.

  These tests exercise (2) and lock down (1)'s behavioural contract."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.data.json :as json]
            [hive-carto.cartography.handlers.core :as core]
            [hive-carto.cartography.query :as query]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.reconcile.entries :as reconcile.entries]
            [hive-carto.cartography.handlers.scan-state :as scan-state]
            [hive-carto.cartography.handlers.scope-expand :as scope-expand])
  (:import (java.io File)))

(defn- parse-result
  "Unwraps the `text-result` envelope produced by `handle-sync`.
   Shape: {:type \"text\" :text <json-string>}"
  [r]
  (when-let [t (:text r)]
    (json/read-str t :key-fn keyword)))

(defn- make-tempfile
  "Creates a tempfile with content; returns absolute path."
  ^String [content]
  (let [f (File/createTempFile "carto-sync-test-" ".clj")]
    (.deleteOnExit f)
    (spit f content)
    (.getAbsolutePath f)))

(defn- make-scoped-tempfile
  "Creates a canonical temp scope directory holding one .clj file with
   `content`; returns {:scope <dir> :file <abs path>}. A forced :paths entry
   must lie under the scope root to be rescanned (sync drops paths outside
   it, an earlier bug report), so :paths tests name the temp dir as
   their scope."
  [content]
  (let [dir (doto (File/createTempFile "carto-sync-scope-" "")
              (.delete) (.mkdirs) (.deleteOnExit))
        f   (File. dir "probe.clj")]
    (.deleteOnExit f)
    (spit f content)
    {:scope (.getCanonicalPath dir)
     :file  (.getCanonicalPath f)}))

;; Never let lifecycle tests persist scan-state into the shared :carto KG slot:
;; run-scopes!/finalize-scope! run the real persist path; only scan-project! is
;; stubbed per-test. This fixture no-ops the persist seam and resets the atom.
(use-fixtures :each
  (fn isolate-shared-scan-state [t]
    (with-redefs [scan-state/persist-state! (fn [_project-id state-map] {:ok state-map})]
      ;; The workspace fan-out tests below must never reach the host project
      ;; tree: scan-project-tree! on a temp fixture replaces the GLOBAL tree
      ;; for every later test. The disk walk
      ;; alone answers their descendants.
      (binding [scope-expand/*project-tree-resolver* (constantly nil)]
        (reset! core/scan-state {})
        (try (t) (finally (reset! core/scan-state {})))))))

;; ---------------------------------------------------------------------------
;; 1. Baseline: hash-delta detection still works (no :paths passed)
;; ---------------------------------------------------------------------------

(deftest handle-sync-detects-hash-delta
  (testing "handle-sync syncs files flagged as stale by query-stale"
    (let [f          (make-tempfile "(ns foo) (defn a [] 1)")
          stored     {f "old-hash"}
          stale-resp {:stored-hashes stored
                      :stale-files   [{:file f :change :modified}]}
          scan-calls (atom [])
          store-calls (atom [])]
      (with-redefs [query/query-stale      (fn [_] stale-resp)
                    scan/scan-files!       (fn [opts]
                                             (swap! scan-calls conj opts)
                                             {:snippets 1
                                              :certified-files (set (:files opts))})
                    scan/file-content-hash (fn [_] "new-hash")
                    scan/store-hashes!     (fn [hashes project-id]
                                             (swap! store-calls conj
                                                    {:hashes hashes
                                                     :project-id project-id}))]
        (let [result (parse-result (core/handle-sync {:scope "test"}))]
          (is (= 1 (:synced-files result)))
          (is (zero? (:forced-paths result)))
          (is (= 1 (count @scan-calls)))
          (is (= [f] (:files (first @scan-calls))))
          (is (= {f "new-hash"} (:hashes (first @store-calls))))
          (is (= "test" (:project-id (first @store-calls)))))))))

(deftest handle-sync-withholds-the-hash-of-an-uncertified-file
  (testing "a rescan that did not prove the file indexed leaves its old hash
            standing, so the next sync still sees the file as changed"
    (let [f          (make-tempfile "(ns foo) (defn a [] 1)")
          stale-resp {:stored-hashes {f "old-hash"}
                      :stale-files   [{:file f :change :modified}]}
          store-calls (atom [])]
      (with-redefs [query/query-stale      (fn [_] stale-resp)
                    ;; the silent-failure shape: the rescan ran and returned,
                    ;; but certified nothing.
                    scan/scan-files!       (fn [_] {:snippets 0 :certified-files #{}})
                    scan/file-content-hash (fn [_] "new-hash")
                    scan/store-hashes!     (fn [hashes project-id]
                                             (swap! store-calls conj
                                                    {:hashes hashes
                                                     :project-id project-id}))]
        (let [result (parse-result (core/handle-sync {:scope "test"}))]
          (is (= 1 (:synced-files result)))
          (is (= 1 (:uncertified result))
              "the response says how many changed files earned no hash")
          (is (= {f "old-hash"} (:hashes (first @store-calls)))
              "the previous hash is carried forward, NOT overwritten"))))))

;; ---------------------------------------------------------------------------
;; 2. :paths escape hatch forces re-scan on otherwise-clean files
;; ---------------------------------------------------------------------------

(deftest handle-sync-force-rescans-via-paths
  (testing ":paths forces re-scan even when query-stale reports no delta"
    (let [{f :file scope :scope} (make-scoped-tempfile "(ns foo)")
          stale-resp  {:stored-hashes {} :stale-files []}
          scan-calls  (atom [])
          store-calls (atom [])]
      (with-redefs [query/query-stale      (fn [_] stale-resp)
                    scan/scan-files!       (fn [opts]
                                             (swap! scan-calls conj opts)
                                             {:snippets 1
                                              :certified-files (set (:files opts))})
                    scan/file-content-hash (fn [_] "forced-hash")
                    scan/store-hashes!     (fn [hashes project-id]
                                             (swap! store-calls conj
                                                    {:hashes hashes
                                                     :project-id project-id}))]
        (let [result (parse-result (core/handle-sync {:scope scope
                                                      :paths [f]}))]
          (is (= 1 (:synced-files result)))
          (is (= 1 (:forced-paths result)))
          (is (= 1 (count @scan-calls)))
          (is (= [f] (:files (first @scan-calls))))
          (is (= {f "forced-hash"} (:hashes (first @store-calls)))))))))

(deftest handle-sync-cold-baseline-escalates-to-full-scan
  (testing "with zero tracked hashes neither :deleted nor :added is computable,
            so no-changes is unknown — sync escalates instead of reporting
            clean. Reporting clean makes the scope permanently un-healable:
            the fs walk only runs inside the tracked branch."
    (let [scan-calls (atom [])]
      (with-redefs [query/query-stale  (fn [_] {:stored-hashes   {}
                                                :stale-files     []
                                                :total-tracked   0
                                                :changed-count   0
                                                :added-detection :no-baseline})
                    scan/scan-project! (fn [opts]
                                         (swap! scan-calls conj opts)
                                         {:files 16 :snippets 162 :edges 9})]
        (let [result (parse-result (core/handle-sync {:scope "test"}))]
          (is (= "full-scan" (:escalated result)))
          (is (= "cold-baseline" (:reason result)))
          (is (= 16 (:files result)))
          (is (= 162 (:snippets result)))
          (is (= 1 (count @scan-calls)))
          (is (not= "Everything up to date — no changes detected"
                    (:message result))))))))

;; ---------------------------------------------------------------------------
;; 3. Regression: user's exact scenario — mutate, sync, sync again
;; ---------------------------------------------------------------------------

(deftest handle-sync-mutation-then-sync-twice
  (testing "after a mutation + force-sync, a second bare sync reports clean"
    (let [{f :file scope :scope} (make-scoped-tempfile "(ns foo) (defn a [] 1)")
          ;; Sync #1: caller knows it just mutated f, passes :paths
          stale-pre      {:stored-hashes {}               :stale-files []}
          ;; Sync #2: no :paths, and stored hash now matches current
          stale-post     {:stored-hashes {f "hash-after"} :stale-files []}
          state          (atom :pre)
          scan-calls     (atom [])
          stored-hashes  (atom {})]
      (with-redefs [query/query-stale      (fn [_]
                                             (case @state
                                               :pre  stale-pre
                                               :post stale-post))
                    scan/scan-files!       (fn [opts]
                                             (swap! scan-calls conj opts)
                                             {:snippets 1
                                              :certified-files (set (:files opts))})
                    scan/file-content-hash (fn [_] "hash-after")
                    scan/store-hashes!     (fn [hashes _]
                                             (reset! stored-hashes hashes))]
        ;; --- Sync #1 (mutation just happened, force-rescan via :paths) ---
        (let [r1 (parse-result (core/handle-sync {:scope scope
                                                  :paths [f]}))]
          (is (= 1 (:synced-files r1)))
          (is (= 1 (:forced-paths r1)))
          (is (= {f "hash-after"} @stored-hashes)))

        ;; Simulate transition: stored hash now reflects post-mutation state
        (reset! state :post)

        ;; --- Sync #2 (bare — nothing else changed) ---
        (let [r2 (parse-result (core/handle-sync {:scope scope}))]
          (is (zero? (:changed r2)) "no new changes detected")
          (is (= "Everything up to date — no changes detected" (:message r2)))
          (is (= 1 (count @scan-calls)) "scan-files! called exactly once across both syncs"))))))

;; ---------------------------------------------------------------------------
;; 4. :paths entries that don't exist on disk are silently filtered
;; ---------------------------------------------------------------------------

(deftest handle-sync-paths-filters-missing-files
  (testing "non-existent :paths entries are filtered, not passed to scan"
    (let [{real-f :file scope :scope} (make-scoped-tempfile "(ns foo)")
          missing    (str scope "/does-not-exist-carto-sync-test.clj")
          outside    "/tmp/does-not-exist-carto-sync-test.clj"
          scan-calls (atom [])]
      (with-redefs [query/query-stale      (fn [_] {:stored-hashes {} :stale-files []})
                    scan/scan-files!       (fn [opts]
                                             (swap! scan-calls conj opts)
                                             {:snippets 1
                                              :certified-files (set (:files opts))})
                    scan/file-content-hash (fn [_] "h")
                    scan/store-hashes!     (fn [_ _] nil)]
        (let [result (parse-result (core/handle-sync {:scope scope
                                                      :paths [real-f missing outside ""]}))]
          (is (= 1 (:synced-files result)))
          (is (= 1 (:forced-paths result)))
          (is (= [real-f] (:files (first @scan-calls)))
              "missing, out-of-root and blank paths dropped"))))))

;; ---------------------------------------------------------------------------
;; 5. handle-scan :scopes — multi-project dispatch with per-scope isolation
;;
;; Locks the contract for an earlier bug report: a single
;; `scan` invocation spans sibling projects (hive-knowledge + hive-agent
;; + hive-dsl + hive-events + hive-test), scopes run serially in one
;; future with per-scope error isolation, and each scope gets its own
;; scan-state slot so `status` remains pollable per-scope.
;; ---------------------------------------------------------------------------

;; The handler's async :future is a nuisance for deterministic testing
;; — `with-redefs` restores scan/scan-project! on exit, which can race
;; the future's iteration. We sidestep that by testing the two concerns
;; separately:
;;
;;   (a) handle-scan's *planning* response (which scopes are scheduled)
;;   (b) run-scopes!' *execution* loop (error isolation, state transitions)
;;
;; Both are exposed by handlers/core — `run-scopes!` is public precisely
;; so tests can drive the per-scope lifecycle synchronously.

(deftest handle-scan-response-lists-scheduled-scopes
  (testing ":scopes response echoes the de-duped, blank-stripped scope list"
    (reset! core/scan-state {})
    ;; Stub run-scopes! to no-op so the async future does nothing — we're
    ;; only asserting on the immediate response shape here. (The execution
    ;; contract is tested separately via `run-scopes!` directly.)
    (with-redefs [core/run-scopes! (fn [_] nil)]
      (let [resp (parse-result
                   (core/handle-scan {:scopes ["hive-knowledge" ""
                                               "hive-knowledge"  ;; dupe
                                               "hive-agent"     "  "]}))]
        (is (= "started" (:status resp)))
        (is (= ["hive-knowledge" "hive-agent"] (:scopes resp))
            "blanks and dupes stripped in the scheduled list")))))

(deftest handle-scan-response-legacy-single-scope
  (testing ":scope alone returns the single-scope response shape"
    (reset! core/scan-state {})
    (with-redefs [core/run-scopes! (fn [_] nil)]
      (let [resp (parse-result (core/handle-scan {:scope "hive-knowledge"}))]
        (is (= "started" (:status resp)))
        (is (= "hive-knowledge" (:scope resp)))
        (is (nil? (:scopes resp)))))))

(deftest run-scopes-per-scope-error-isolation
  (testing "run-scopes! finalizes every scope — a mid-batch failure does NOT abort"
    (let [scope-calls (atom [])
          scopes      ["hive-knowledge" "hive-agent" "hive-dsl"
                       "hive-events"    "hive-test"]]
      (reset! core/scan-state {})
      (with-redefs [scan/scan-project! (fn [{:keys [scope]}]
                                         (swap! scope-calls conj scope)
                                         (case scope
                                           "hive-dsl" (throw (ex-info "lsp down" {}))
                                           {:snippets 3 :edges 2 :files 1
                                            :errors []}))]
        ;; Drive the lifecycle synchronously — no future, no race.
        ;; :force? bypasses the pre-scan delta gate: this test asserts the
        ;; error-isolation loop, and an up-to-date scope would otherwise be
        ;; legitimately skipped before scan-project! is ever reached.
        (core/run-scopes! scopes {:force? true})
        ;; scan-project! fired once per scope, in order
        (is (= scopes @scope-calls))
        ;; Every scope has a terminal state (no :running left behind)
        (is (= :done  (get-in @core/scan-state ["hive-knowledge" :status])))
        (is (= :done  (get-in @core/scan-state ["hive-agent"     :status])))
        (is (= :error (get-in @core/scan-state ["hive-dsl"       :status])))
        (is (= :done  (get-in @core/scan-state ["hive-events"    :status])))
        (is (= :done  (get-in @core/scan-state ["hive-test"      :status])))
        ;; The failed scope captures the error message
        (is (= "lsp down" (get-in @core/scan-state ["hive-dsl" :error])))))))

(deftest run-scopes-marks-errors-for-scan-project-returning-errors
  (testing "run-scopes! treats (seq :errors) result as :error status (not exception)"
    (reset! core/scan-state {})
    (with-redefs [scan/scan-project! (fn [_] {:snippets 0 :edges 0 :files 0
                                              :errors ["lsp sidecar down"]})]
      (core/run-scopes! ["hive-agent"])
      (is (= :error (get-in @core/scan-state ["hive-agent" :status])))
      (is (= ["lsp sidecar down"]
             (get-in @core/scan-state ["hive-agent" :result :errors]))))))

(deftest run-scopes-never-writes-to-shared-kg-store
  (testing "the :each isolation fixture keeps run-scopes! off the shared :carto KG persist seam"
    ;; Tripwire at the LOWEST persist seam: persist-state! consults kg-stub to
    ;; reach the shared :carto slot, and persist-state!* writes via (:add! stub).
    ;; The :each fixture no-ops persist-state! ABOVE this seam, so with the fix
    ;; in place kg-stub is never consulted and no row is written. Remove the
    ;; fixture and run-scopes!'s real persist path lands here, tripping the
    ;; assertion. This is a namespace-wide tripwire: it catches ANY lifecycle
    ;; path that reaches the real persist, not just the two known offenders.
    ;; The stub swallows the write, so no observation ever touches disk.
    (let [kg-writes (atom [])
          pid       "carto-store-isolation-regression/pid"]
      (with-redefs [scan-state/kg-stub (fn [] {:query   (fn [_] [])
                                               :add!    (fn [entry]
                                                          (swap! kg-writes conj entry)
                                                          "spy-id")
                                               :delete! (fn [_] nil)})
                    scan/scan-project! (fn [_] {:snippets 3 :edges 2 :files 1
                                                :errors []})]
        (core/run-scopes! [pid])
        (is (= :done (get-in @core/scan-state [pid :status]))
            "lifecycle still reaches a terminal :done state")
        (is (empty? @kg-writes)
            "no scan-state row may be written to the shared :carto KG slot")))))

;; ---------------------------------------------------------------------------
;; Workspace-scope expansion
;;
;; A scope whose .hive-project.edn declares `:type :workspace` has no top-level
;; src/ — children own source roots. handle-scan must fan out to descendants
;; rather than dispatch scan-project! at the workspace root (where LSP path
;; resolution emits ghost paths and produces 0-form scans).
;; ---------------------------------------------------------------------------

(defn- make-workspace-fixture
  "Create a temp directory tree mirroring a workspace + 2 child projects.
   Returns the workspace root path. Children: child-a, child-b each with
   their own .hive-project.edn."
  ^String []
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                       "carto-ws-fixture-"
                       (make-array java.nio.file.attribute.FileAttribute 0)))
        ws-edn (java.io.File. root ".hive-project.edn")
        child-a (doto (java.io.File. root "child-a") (.mkdirs))
        child-b (doto (java.io.File. root "child-b") (.mkdirs))
        a-edn  (java.io.File. child-a ".hive-project.edn")
        b-edn  (java.io.File. child-b ".hive-project.edn")
        ws-id (str "ws-test-" (.getName root))]
    (spit ws-edn (pr-str {:project-id ws-id :type :workspace}))
    ;; Both children declare :language :clojure so the clj-only fan-out gate
    ;; (clojure-scope?) keeps them — see workspace-scope-expands-to-descendants.
    (spit a-edn (pr-str {:project-id (str ws-id "-child-a") :parent ws-id :language :clojure}))
    (spit b-edn (pr-str {:project-id (str ws-id "-child-b") :parent ws-id :language :clojure}))
    (.getAbsolutePath root)))

(defn- make-mixed-workspace-fixture
  "Workspace with one Clojure child (:language :clojure) and one Python child
   (:language :python). Returns [ws-root-path clj-child-id-suffix]. Used to
   prove the fan-out gate prunes non-Clojure descendants."
  ^String []
  (let [root    (.toFile (java.nio.file.Files/createTempDirectory
                          "carto-mixed-fixture-"
                          (make-array java.nio.file.attribute.FileAttribute 0)))
        ws-edn  (java.io.File. root ".hive-project.edn")
        clj-dir (doto (java.io.File. root "child-clj") (.mkdirs))
        py-dir  (doto (java.io.File. root "child-py")  (.mkdirs))
        ws-id   (str "ws-mixed-" (.getName root))]
    (spit ws-edn (pr-str {:project-id ws-id :type :workspace}))
    (spit (java.io.File. clj-dir ".hive-project.edn")
          (pr-str {:project-id (str ws-id "-child-clj") :parent ws-id :language :clojure}))
    (spit (java.io.File. py-dir ".hive-project.edn")
          (pr-str {:project-id (str ws-id "-child-py") :parent ws-id :language :python}))
    (.getAbsolutePath root)))

(deftest workspace-scope-expands-to-descendants
  (testing "workspace-typed scope fans out to descendant project-ids"
    (let [ws       (make-workspace-fixture)
          expand   (resolve 'hive-carto.cartography.handlers.scope-expand/expand-workspace-scope)
          result   (set (expand ws))]
      (is (= 2 (count result))
          (str "expected 2 descendants, got " (count result) ": " result))
      (is (every? #(re-find #"-child-[ab]$" %) result)
          (str "expansion should contain child project-ids, got " result))
      (is (not-any? #(= ws %) result)
          "workspace path itself should NOT be in the expansion"))))

(deftest workspace-fanout-skips-non-clojure-descendants
  (testing "workspace fan-out keeps Clojure children and prunes the Python one"
    (let [ws     (make-mixed-workspace-fixture)
          expand (resolve 'hive-carto.cartography.handlers.scope-expand/expand-workspace-scope)
          result (set (expand ws))]
      (is (= 1 (count result))
          (str "expected only the Clojure child, got " result))
      (is (every? #(re-find #"-child-clj$" %) result)
          (str "expansion must contain only the Clojure child, got " result))
      (is (not-any? #(re-find #"-child-py$" %) result)
          (str "Python child must be pruned from the fan-out, got " result)))))

(defn- make-umbrella-fixture
  "Container root declared in hive-mcp's vocabulary (`:project-type :umbrella`,
   no `:type` key) plus one Clojure child. The shape /home/charlie/PP/captioning
   and tlearning carry — an earlier bug report."
  ^String []
  (let [root    (.toFile (java.nio.file.Files/createTempDirectory
                          "carto-umbrella-fixture-"
                          (make-array java.nio.file.attribute.FileAttribute 0)))
        child   (doto (java.io.File. root "child-clj") (.mkdirs))
        root-id (str "umb-test-" (.getName root))]
    (spit (java.io.File. root ".hive-project.edn")
          (pr-str {:project-id root-id :project-type :umbrella}))
    (spit (java.io.File. child ".hive-project.edn")
          (pr-str {:project-id (str root-id "-child-clj")
                   :parent-id  root-id
                   :language   :clojure}))
    (.getAbsolutePath root)))

(deftest umbrella-project-type-expands-like-a-workspace
  (testing ":project-type :umbrella is the same container fact as :type :workspace"
    (let [umb    (make-umbrella-fixture)
          expand (resolve 'hive-carto.cartography.handlers.scope-expand/expand-workspace-scope)
          result (set (expand umb))]
      (is (not (contains? result umb))
          (str "an umbrella root must fan out, not scan itself, got " result))
      (is (= 1 (count result))
          (str "expected the one Clojure child, got " result))
      (is (every? #(re-find #"-child-clj$" %) result)
          (str "expansion must name the child project-id, got " result)))))

(deftest container-scope-config-reads-both-vocabularies
  (let [container? (resolve 'hive-carto.cartography.handlers.scope-expand/container-scope-config?)]
    (is (true? (container? {:type :workspace})))
    (is (true? (container? {:project-type :umbrella})))
    (is (false? (container? {:project-type :application}))
        "a leaf project-type is not a container")
    (is (false? (container? {:type :library})))
    (is (false? (container? nil)))))

(deftest non-workspace-scope-passes-through
  (testing "abs path of a non-workspace project is returned unchanged"
    (let [tmpdir (.toFile (java.nio.file.Files/createTempDirectory
                           "carto-nonws-fixture-"
                           (make-array java.nio.file.attribute.FileAttribute 0)))
          edn    (java.io.File. tmpdir ".hive-project.edn")
          path   (.getAbsolutePath tmpdir)
          expand (resolve 'hive-carto.cartography.handlers.scope-expand/expand-workspace-scope)]
      (spit edn (pr-str {:project-id "leaf-test"}))
      (is (= [path] (expand path))
          "non-workspace abs path must pass through unchanged"))))

(deftest project-id-scope-passes-through
  (testing "bare project-id scope (not an abs path) passes through unchanged"
    (let [expand (resolve 'hive-carto.cartography.handlers.scope-expand/expand-workspace-scope)]
      ;; project-ids that don't resolve to a workspace dir must round-trip.
      (is (= ["hive-mcp"] (expand "hive-mcp"))))))

;; ---------------------------------------------------------------------------
;; handle-status must be TOTAL — a persisted terminal state with a nil
;; :started-at must render without NPE. See [[carto-status-view-total]].
;; ---------------------------------------------------------------------------

(deftest handle-status-done-with-nil-started-at-does-not-throw
  (testing "a :done state whose :started-at is nil renders without throwing"
    (let [pid      "carto-status-regression/nil-started-at"
          crashing {:status      :done
                    :started-at  nil
                    :finished-at 1783110549966
                    :result      {:snippets 225 :files 22 :edges 2322}}]
      (reset! core/scan-state {pid crashing})
      (let [resp (parse-result (core/handle-status {:scope pid}))]
        (is (= "status" (:command resp)))
        (is (= "done" (:status resp)))
        (is (= pid (:scope resp)))
        (is (string? (:message resp))
            "a done state must still carry a completion message")
        (is (not (contains? resp :elapsed-ms))
            "elapsed must be omitted, not fabricated, when started-at is unknown")
        (is (= {:snippets 225 :files 22 :edges 2322} (:result resp)))))))

(defn- manifest-dir
  "Temp project dir whose `.hive-project.edn` declares `pid`; canonical path."
  ^String [pid]
  (let [dir (doto (File/createTempFile "carto-status-scope-" "") .delete .mkdirs)]
    (spit (File. dir ".hive-project.edn") (pr-str {:project-id pid}))
    (.deleteOnExit (File. dir ".hive-project.edn"))
    (.deleteOnExit dir)
    (.getCanonicalPath dir)))

(deftest handle-status-abs-path-finds-the-row-under-the-canonical-project-id
  (testing "a scan dispatched with an absolute path persists under the canonical
            project-id; status asked with that same path must find it"
    (let [pid  (str "carto-status-abs-" (System/nanoTime))
          path (manifest-dir pid)
          done {:status :done :started-at 1 :finished-at 2
                :result {:snippets 365 :files 2}}]
      (reset! core/scan-state {pid done})
      (let [resp (parse-result (core/handle-status {:scope path}))]
        (is (= "done" (:status resp)))
        (is (= pid (:scope resp)))
        (is (= {:snippets 365 :files 2} (:result resp)))))))

(deftest handle-status-prefers-the-freshest-spelling
  (testing "a stale row under the raw path does not shadow a newer canonical row"
    (let [pid  (str "carto-status-fresh-" (System/nanoTime))
          path (manifest-dir pid)]
      (reset! core/scan-state {path {:status :done :started-at 1 :finished-at 2
                                     :result {:snippets 1}}
                               pid  {:status :done :started-at 10 :finished-at 20
                                     :result {:snippets 2}}})
      (let [resp (parse-result (core/handle-status {:scope path}))]
        (is (= pid (:scope resp)))
        (is (= {:snippets 2} (:result resp)))))))

(deftest handle-status-fanned-out-hydrates-children-from-the-store
  (testing "after a JVM restart a child's row lives only in the store; the
            fan-out view must hydrate it, not report the child idle"
    (let [parent "carto-status-fan/parent"
          child  "carto-status-fan/child"
          stored {:status :done :started-at 1 :finished-at 2 :result {:snippets 3}}]
      (reset! core/scan-state {parent {:status :fanned-out :children [child]
                                       :scheduled-at 1 :finished-at 2}})
      (with-redefs [scan-state/hydrate-state!
                    (fn [pid] (or (get @core/scan-state pid)
                                  (when (= pid child) stored)))]
        (let [resp (parse-result (core/handle-status {:scope parent}))]
          (is (= "fanned-out" (:status resp)))
          (is (= {:done 1} (:children-summary resp)))
          (is (= "done" (-> resp :children first :status))))))))

(deftest handle-status-unscanned-abs-path-stays-idle
  (testing "UNKNOWN stays distinct from fresh"
    (let [path (manifest-dir (str "carto-status-none-" (System/nanoTime)))
          resp (parse-result (core/handle-status {:scope path}))]
      (is (= "idle" (:status resp)))
      (is (= path (:scope resp))))))

(deftest handle-sync-delete-only-retracts-file-snippets
  (testing "A deleted file is reconciled without scheduling a rescan."
    (let [deleted-file   "/src/demo/deleted.clj"
          surviving-file "/src/demo/live.clj"
          stale-resp     {:stored-hashes {deleted-file "gone-hash"
                                          surviving-file "live-hash"}
                          :stale-files [{:file deleted-file :change :deleted}]}
          scan-calls     (atom [])
          store-calls    (atom [])
          deleted-ids    (atom [])
          rows           (atom [{:id "gone-a"
                                 :tags ["carto" "ns:demo.deleted" "qn:demo.deleted/a"]}
                                {:id "gone-b"
                                 :tags ["carto" "ns:demo.deleted" "qn:demo.deleted/b"]}
                                {:id "live"
                                 :tags ["carto" "ns:demo.live" "qn:demo.live/keep"]}])
          bridges        {:query-by-tags (fn [tags _]
                                           (filterv #(every? (set (:tags %)) tags)
                                                    @rows))
                          :delete!       (fn [id]
                                           (swap! deleted-ids conj id)
                                           (swap! rows (fn [entries]
                                                         (vec (remove #(= id (:id %))
                                                                      entries)))))
                          :file->ns      (fn [file]
                                           (when (= deleted-file file)
                                             "demo.deleted"))}]
      (with-redefs [scan/sync-source-paths!           (fn [& _] {:changed? false})
                    query/query-stale                 (fn [_] stale-resp)
                    scan/scan-files!                  (fn [opts]
                                                        (swap! scan-calls conj opts)
                                                        {:snippets 0})
                    scan/store-hashes!                (fn [hashes project-id]
                                                        (swap! store-calls conj
                                                               {:hashes hashes
                                                                :project-id project-id}))
                    reconcile.entries/snippet-bridges (fn [] bridges)]
        (let [result (parse-result (core/handle-sync {:scope "test"}))]
          (is (zero? (:synced-files result)) "delete-only sync does not scan")
          (is (empty? @scan-calls) "scan-files! is not called")
          (is (= [{:hashes {surviving-file "live-hash"}
                   :project-id "test"}]
                 @store-calls)
              "deleted file hash is removed before persistence")
          (is (= #{"gone-a" "gone-b"} (set @deleted-ids))
              "both stale snippets are removed through the real bridge path")
          (is (= ["live"] (mapv :id @rows)) "unrelated snippets remain")
          (is (= 1 (:deleted result)))
          (is (= 2 (:retracted result)))
          )
        )
      )
    )
  )