(ns hive-carto.cartography.scan-test
  "Unit tests for pure helpers in cartography.scan.

   Tests private fns via #'var syntax: sha256, form->signature, file-uri->path."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.string :as str]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.collect :as collect]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-carto.cartography.scan.result :as scan-result]
            [hive-carto.cartography.scan.diagnostics :as diagnostics]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.cartography.scan.remap :as remap]
            [hive-carto.cartography.reconcile :as reconcile]
            [hive-carto.cartography.reconcile.edges :as reconcile-edges]
            [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.scan.reap :as reap]))

;; --- Private var refs ---

(def ^:private sha256
  #'digest/sha256)

(def ^:private form->signature
  #'digest/form->signature)

(def ^:private file-uri->path
  #'hive-carto.cartography.scan/file-uri->path)

(def ^:private make-path-remapper
  #'hive-carto.cartography.scan/make-path-remapper)

(deftest forms->entries-emits-local-name-tag
  (let [entries (collect/forms->entries [{:name "dev-helper" :type :defn :line 4}]
                                         "/tmp/p/dev/demo/scratch.clj"
                                         "demo.scratch")
        tags    (:tags (get entries "demo.scratch/dev-helper"))]
    (is (contains? (set tags) "name:dev-helper"))))

;; ============================================================
;; sha256
;; ============================================================

(deftest sha256-deterministic
  (testing "Same input always produces same hash"
    (let [input "hello world"
          h1    (sha256 input)
          h2    (sha256 input)]
      (is (= h1 h2) "sha256 must be deterministic")))

  (testing "Returns 64-char lowercase hex string"
    (let [h (sha256 "test")]
      (is (= 64 (count h)))
      (is (re-matches #"[0-9a-f]{64}" h))))

  (testing "Known SHA-256 vector"
    ;; echo -n "" | sha256sum → e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855
    (is (= "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
           (sha256 ""))))

  (testing "Different inputs produce different hashes"
    (is (not= (sha256 "a") (sha256 "b")))))

;; ============================================================
;; form->signature
;; ============================================================

(deftest form->signature-with-body
  (testing "Form with body-str returns non-blank string"
    (let [form {:name "my-fn"
                :type :defn
                :body-str "(defn my-fn [x] (+ x 1))"
                :arities [["x"]]}
          sig  (form->signature form)]
      (is (string? sig))
      (is (not (str/blank? sig))))))

(deftest form->signature-without-body
  (testing "Form without body-str returns formatted fallback"
    (let [sig (form->signature {:name "helper" :type :defn :arities [["a" "b"]]})]
      (is (string? sig))
      (is (str/includes? sig "defn"))
      (is (str/includes? sig "helper"))))

  (testing "Form with nil type defaults to :def"
    (let [sig (form->signature {:name "x" :type nil :arities []})]
      (is (str/includes? sig "def"))
      (is (str/includes? sig "x"))))

  (testing "Form with no arities omits arglist"
    (let [sig (form->signature {:name "const" :type :def :arities []})]
      (is (= "(def const)" sig)))))

(deftest form->signature-blank-compression
  (testing "When aggressive-filter returns blank, falls back to formatted sig"
    ;; A trivial body that aggressive-filter strips completely
    (let [form {:name "tiny" :type :defn :body-str "" :arities [["x"]]}
          sig  (form->signature form)]
      (is (string? sig))
      (is (not (str/blank? sig)))
      ;; Should contain the function name in fallback
      (is (str/includes? sig "tiny")))))

;; ============================================================
;; file-uri->path
;; ============================================================

(deftest make-path-remapper-prefers-project-dir
  (testing "nested absolute scope remaps sidecar paths to the resolved project-dir
            when the sidecar's own root is absent on disk"
    (let [d (java.nio.file.Files/createTempDirectory
             "carto-remap-test"
             (into-array java.nio.file.attribute.FileAttribute []))
          root (.toString d)
          lsp-root (str "/carto-remap-absent-" (random-uuid))
          remap (make-path-remapper "hive-knowledge" root
                                    [{:file (str "file://" lsp-root "/src/demo/core.clj")}])]
      (try
        (is (= (str root "/test/demo/core_test.clj")
               (remap (str lsp-root "/test/demo/core_test.clj"))))
        (finally
          (.delete (.toFile d)))))))

(deftest make-path-remapper-explicit-dir-beats-ambient-workspace-root
  (testing "probe inconclusive: the caller's on-disk project-dir wins over the ambient LSP workspace mount"
    (let [resolver (reify ports/ILocationResolver
                     (-project-dir [_ _project-id] "/ambient/hcr")
                     (-workspace-root [_] "/ambient/ws"))
          probe    (reify ports/IFileProbe
                     (-exists? [_ path] (= path "/scoped/project"))
                     (-project-has-clj-sources? [_ _project-dir] false)
                     (-list-source-files [_ _project-dir _exts] [])
                     (-list-edn-files [_ _project-dir] []))
          remap-fn (remap/make-path-remapper
                    resolver probe "demo" "/scoped/project"
                    [{:file "file:///workspace/src/demo/core.clj"}])]
      (is (= "/scoped/project/test/demo/core_test.clj"
             (remap-fn "/workspace/test/demo/core_test.clj")))
      (is (= "/scoped/project/src/demo/core.clj"
             (remap-fn "/workspace/src/demo/core.clj"))))))

(deftest file-uri->path-strips-prefix
  (testing "Strips file:// prefix from URI"
    (is (= "/home/user/project/src/core.clj"
           (file-uri->path "file:///home/user/project/src/core.clj"))))

  (testing "Passes through paths without file:// prefix"
    (is (= "/already/a/path.clj"
           (file-uri->path "/already/a/path.clj"))))

  (testing "Handles nil by converting to string"
    (is (string? (file-uri->path nil))))

  (testing "Handles non-string input via str coercion"
    (is (= "42" (file-uri->path 42))))

  (testing "Handles file:// with Windows-style path"
    (is (= "/C:/Users/dev/project/foo.clj"
           (file-uri->path "file:///C:/Users/dev/project/foo.clj"))))

  (testing "Does not strip partial match (file:/)"
    (is (= "file:/not-a-uri/foo.clj"
           (file-uri->path "file:/not-a-uri/foo.clj")))))

;; ============================================================
;; silent-failure-error — sanity invariant for silent 0-form scans
;; ============================================================

(deftest silent-failure-error-fires-on-files-with-zero-forms
  (testing "Non-empty codebase with 0 forms indexed returns an error string"
    (let [err (scan/silent-failure-error {:files 737 :forms 0})]
      (is (string? err))
      (is (str/includes? err "737"))
      (is (str/includes? err "0 forms"))))

  (testing "Rescan variant has :kind-specific message"
    (let [err (scan/silent-failure-error {:files 3 :forms 0 :kind :rescan})]
      (is (string? err))
      (is (str/includes? err "rescan")))))

(deftest silent-failure-error-silent-on-genuinely-empty-projects
  (testing "0 files AND 0 forms is NOT an error (empty / non-clj project)"
    (is (nil? (scan/silent-failure-error {:files 0 :forms 0}))))

  (testing "Missing keys default to 0 and do not falsely trigger"
    (is (nil? (scan/silent-failure-error {})))))

(deftest silent-failure-error-silent-on-successful-scans
  (testing "Files resolved AND forms indexed is not an error"
    (is (nil? (scan/silent-failure-error {:files 737 :forms 12000}))))

  (testing "Even a single indexed form clears the invariant"
    (is (nil? (scan/silent-failure-error {:files 737 :forms 1})))))

(deftest zero-file-scan-refusal-names-the-project-root-scope
  (let [facts {:kind :scan
               :files 0
               :forms 0
               :disk-clj? true
               :requested-scope "/work/hive-carto/src/hive_carto/candidate"
               :project-dir "/work/hive-carto/src/hive_carto/candidate"
               :project-root-scope "hive-carto"}
        direct (scan/silent-failure-error facts)
        routed (-> (scan-result/assemble-diagnostics
                    (assoc facts :core-r {} :split-cljel? false))
                   :errors first)]
    (doseq [err [direct routed]]
      (is (str/includes? err "Narrow directory scans are unsupported"))
      (is (str/includes? err "/work/hive-carto/src/hive_carto/candidate"))
      (is (str/includes? err "carto scan :scope hive-carto")))))

;; ============================================================
;; perfile-parse-warnings — one unreadable file degrades, never scope-errors
;; ============================================================

(deftest perfile-parse-warnings-routes-every-file-to-warnings
  (testing "every per-file parser reply is a :warning and :errors stays empty —
            a lone unreadable .clj must not escalate the whole scope to :error"
    (let [{:keys [errors warnings]}
          (diagnostics/perfile-parse-warnings
           ["src/a.clj: Invalid symbol: a/b/c"
            "src/b.cljc: EOF while reading"
            "outline/c.cljel: elisp-only construct"
            "cfg/d.edn: malformed edn"])]
      (is (= [] errors) "no per-file gap escalates to a scope error")
      (is (= 4 (count warnings)))
      (is (some #(str/includes? % "a/b/c") warnings)
          "the .clj reader rejection is carried as a warning, not dropped"))))

(deftest assemble-diagnostics-keeps-a-clj-read-error-off-the-scope-error
  (testing "a .clj per-file collect-error routes to :warnings so finalize-scope!
            reports :done, not :error, when everything else indexed cleanly"
    (let [{:keys [errors warnings]}
          (scan-result/assemble-diagnostics
           {:kind :scan :files 40 :forms 1200 :edges 300
            :core-r {:collect-errors ["src/rough.clj: Invalid symbol: a/b/c"]}
            :split-cljel? true})]
      (is (empty? errors) "the scope is not errored by one unreadable file")
      (is (some #(str/includes? % "a/b/c") warnings)
          "the failure is visible as a degradation warning"))))

(deftest silent-edges-warning-fires-on-forms-with-zero-edges
  (testing "Forms indexed but zero edges returns a warning string"
    (let [w (scan/silent-edges-warning {:forms 100 :edges 0})]
      (is (string? w))
      (is (str/includes? w "100"))
      (is (str/includes? w "0 call/proto/macroexp edges"))))

  (testing "Rescan kind tailors the message"
    (let [w (scan/silent-edges-warning {:forms 50 :edges 0 :kind :rescan})]
      (is (string? w))
      (is (str/includes? w "rescan")))))

(deftest silent-edges-warning-silent-on-edge-bearing-or-empty-scans
  (testing "Forms with non-zero edges is healthy → nil"
    (is (nil? (scan/silent-edges-warning {:forms 100 :edges 5}))))

  (testing "Empty project (forms=0) does NOT warn — distinct from edge gap"
    (is (nil? (scan/silent-edges-warning {:forms 0 :edges 0}))))

  (testing "Missing keys default to 0 and do not falsely trigger"
    (is (nil? (scan/silent-edges-warning {})))))

;; -----------------------------------------------------------------------------
;; silent-edges-warning — sub-classification (ENGINE-L1.2b sibling)
;;
;; The pre-fix message blamed LSP for every edges=0 outcome; the
;; 2026-05-19 :carto incident proved that wording wrong (LSP cache was
;; healthy, the failure was downstream in the KG slot circuit breaker).
;; These tests pin the three branches so the message stays operator-
;; actionable.
;; -----------------------------------------------------------------------------

(deftest silent-edges-warning-lsp-empty-branch
  (testing ":call-graph-input-size 0 → fires LSP-empty branch"
    (let [w (scan/silent-edges-warning
              {:forms 100 :edges 0
               :collected-edges 0
               :call-graph-input-size 0})]
      (is (string? w))
      (is (str/includes? w "LSP call-graph was empty"))
      (is (str/includes? w "stale sidecar cache")))))

(deftest silent-edges-warning-kg-write-zero-branch
  (testing "collected-edges>0 but edges=0 → fires KG-write-failed branch"
    (let [w (scan/silent-edges-warning
              {:forms 357 :edges 0
               :collected-edges 1234
               :call-graph-input-size 5000})]
      (is (string? w))
      (is (str/includes? w "1234 edges"))
      (is (str/includes? w "circuit-breaker"))
      (is (str/includes? w ":storage/wal-corrupt")))))

(deftest silent-edges-warning-ambiguous-branch
  (testing "no collected-edges plumbing → falls back to ambiguous wording"
    (let [w (scan/silent-edges-warning {:forms 100 :edges 0})]
      (is (string? w))
      (is (str/includes? w "Likely causes")))))

;; -----------------------------------------------------------------------------
;; reap-deleted-files! — the EXTERNAL-delete reap (card 20260718200046)
;;
;; A file whose whole namespace vanished contributes no keep-qns, so the
;; keep-set reconcile can never see its ns. The reap is keyed off the hash
;; pass's proven-missing set instead — and must fire for nothing else.
;; -----------------------------------------------------------------------------

(deftest reap-deleted-files-sweeps-rows-then-their-edges
  (testing "the proven-gone paths are swept, and the ids that sweep retracted
            are chained into the incident-edge retraction"
    (let [swept (atom [])
          edges (atom [])
          r     (scan/reap-deleted-files!
                 "fixture-scope"
                 {:added 0 :updated 3 :deleted 1 :preserved 7
                  :deleted-paths #{"/repo/src/demo/gone.clj"}}
                 {:sweep-fn (fn [pid paths]
                              (swap! swept conj {:pid pid :paths (set paths)})
                              {:retracted 2 :retracted-ids ["gone-a" "gone-b"]})
                  :edges-fn (fn [pid ids]
                              (swap! edges conj {:pid pid :ids (vec ids)})
                              {:retracted 5})})]
      (is (= [{:pid "fixture-scope" :paths #{"/repo/src/demo/gone.clj"}}] @swept))
      (is (= [{:pid "fixture-scope" :ids ["gone-a" "gone-b"]}] @edges))
      (is (= {:deleted-files 1 :retracted 2 :edges-retracted 5} r)))))

(deftest reap-deleted-files-touches-nothing-without-a-proven-deletion
  (testing "NO-NUKE: a summary naming no proven-gone file never retracts —
            a scan that merely did not reach a file must not reap it"
    (let [fired (atom 0)
          deps  {:sweep-fn (fn [& _] (swap! fired inc)
                             {:retracted 9 :retracted-ids ["x"]})
                 :edges-fn (fn [& _] (swap! fired inc) {:retracted 9})}]
      (doseq [summary [{:deleted-paths #{}}
                       {:added 0 :updated 4 :deleted 0 :preserved 12}
                       nil]]
        (is (= {:deleted-files 0 :retracted 0 :edges-retracted 0}
               (scan/reap-deleted-files! "fixture-scope" summary deps))
            (str "no reap for " (pr-str summary))))
      (is (zero? @fired) "not one retraction fired")))

  (testing "a sweep that retracted no row leaves the edge store alone"
    (let [edges (atom 0)
          r     (scan/reap-deleted-files!
                 "fixture-scope"
                 {:deleted-paths #{"/repo/src/demo/gone.clj"}}
                 {:sweep-fn (fn [_ _] {:retracted 0 :retracted-ids []})
                  :edges-fn (fn [& _] (swap! edges inc) {:retracted 3})})]
      (is (zero? @edges))
      (is (= {:deleted-files 1 :retracted 0 :edges-retracted 0} r))))

  (testing "a throwing sweep is contained, and blocks the edge retraction"
    (let [edges (atom 0)
          r     (scan/reap-deleted-files!
                 "fixture-scope"
                 {:deleted-paths #{"/repo/src/demo/gone.clj"}}
                 {:sweep-fn (fn [_ _] (throw (ex-info "store down" {})))
                  :edges-fn (fn [& _] (swap! edges inc) {:retracted 3})})]
      (is (zero? @edges))
      (is (= {:deleted-files 1 :retracted 0 :edges-retracted 0} r)))))

(deftest scan-project-reaps-the-files-its-hash-pass-proved-gone
  (testing "wiring: a full scan hands store-hashes!'s :deleted-paths to the
            snippet sweep and the edge sweep, and reports the counts"
    (let [swept  (atom [])
          edges  (atom [])
          result (with-redefs
                   [carto-config/resolve-scan-scope
                    (fn [_] {:project-id  "reap-wiring-scope"
                             :project-dir "/tmp/carto-reap-wiring-nonexistent"})
                    scan/sync-source-paths!         (fn [& _] {:changed? false})
                    scan/resolve-lsp-data-timeboxed (fn [_] {:var-defs   []
                                                             :call-graph []
                                                             :ns-graph   []})
                    scan/store-hashes!
                    (fn [_ _] {:added 0 :updated 0 :deleted 1 :preserved 0
                               :deleted-paths #{"/repo/src/demo/gone.clj"}})
                    reconcile/sweep-deleted-files!
                    (fn [pid paths]
                      (swap! swept conj {:pid pid :paths (set paths)})
                      {:retracted 2 :retracted-ids ["gone-a" "gone-b"]})
                    reconcile-edges/retract-node-edges!
                    (fn [pid ids]
                      (swap! edges conj {:pid pid :ids (vec ids)})
                      {:retracted 5})]
                   (scan/scan-project! {:scope "reap-wiring-scope"}))]
      (is (= [{:pid "reap-wiring-scope" :paths #{"/repo/src/demo/gone.clj"}}]
             @swept))
      (is (= [{:pid "reap-wiring-scope" :ids ["gone-a" "gone-b"]}] @edges))
      (is (= 1 (:deleted-files result)))
      (is (= 2 (:deleted-retracted result)))
      (is (= 5 (:deleted-edges-retracted result))))))

;; -----------------------------------------------------------------------------
;; reap-orphan-files! — the SECOND vanish universe
;;
;; reap-deleted-files! reaps from the HASH store's path set. A file indexed
;; without ever getting a hash row is not in that set at any force level, so
;; its form rows outlive every rescan. This reap's universe is the index's own
;; file set, which is the set actually being cleaned.
;; -----------------------------------------------------------------------------

(deftest orphan-files-names-only-what-the-probe-refutes
  (testing "a definite NO is the only thing that marks a file gone — true and a
            THROWING probe both count as present"
    (is (= ["/repo/gone.clj"]
           (scan/orphan-files ["/repo/here.clj" "/repo/gone.clj" "/repo/boom.clj"]
                              (fn [fp]
                                (case fp
                                  "/repo/here.clj" true
                                  "/repo/gone.clj" false
                                  (throw (ex-info "probe blew up" {:fp fp})))))))))

(deftest reap-orphan-files-reaps-a-file-the-hash-store-never-knew
  (testing "the ghost is enumerated from the INDEX, swept, and the ids the
            sweep retracted are chained into the incident-edge retraction"
    (let [swept (atom [])
          edges (atom [])
          r     (scan/reap-orphan-files!
                 "fixture-scope"
                 {:list-fn  (fn [pid] (is (= "fixture-scope" pid))
                              ["/repo/src/demo/kept.clj" "/repo/src/demo/ghost.clj"])
                  :exists?  (fn [fp] (= fp "/repo/src/demo/kept.clj"))
                  :sweep-fn (fn [pid paths]
                              (swap! swept conj {:pid pid :paths (vec paths)})
                              {:retracted 7 :retracted-ids ["g1" "g2"]})
                  :edges-fn (fn [pid ids]
                              (swap! edges conj {:pid pid :ids (vec ids)})
                              {:retracted 4})})]
      (is (= [{:pid "fixture-scope" :paths ["/repo/src/demo/ghost.clj"]}] @swept)
          "only the refuted path is swept")
      (is (= [{:pid "fixture-scope" :ids ["g1" "g2"]}] @edges))
      (is (= {:orphan-files 1 :retracted 7 :edges-retracted 4} r)))))

(deftest reap-worktree-files-reaps-rows-resident-in-a-linked-worktree
  (testing "a row whose file lives inside one of the project's worktrees is
            swept although the file exists; the main checkout's rows stay"
    (let [swept (atom [])
          edges (atom [])
          r     (scan/reap-worktree-files!
                 "fixture-scope" "/repo"
                 {:list-fn  (fn [pid] (is (= "fixture-scope" pid))
                              ["/repo/src/demo/real.clj"
                               "/repo/.claude/worktrees/wf-1/src/demo/real.clj"])
                  :roots-fn (fn [dir] (is (= "/repo" dir))
                              ["/repo/.claude/worktrees/wf-1"])
                  :sweep-fn (fn [pid paths]
                              (swap! swept conj {:pid pid :paths (vec paths)})
                              {:retracted 3 :retracted-ids ["w1"]})
                  :edges-fn (fn [pid ids]
                              (swap! edges conj {:pid pid :ids (vec ids)})
                              {:retracted 2})})]
      (is (= [{:pid "fixture-scope"
               :paths ["/repo/.claude/worktrees/wf-1/src/demo/real.clj"]}]
             @swept)
          "only the worktree-resident path is swept")
      (is (= [{:pid "fixture-scope" :ids ["w1"]}] @edges))
      (is (= {:worktree-files 1 :retracted 3 :edges-retracted 2} r))))
  (testing "no worktrees: nothing enumerated, nothing swept"
    (let [listed (atom 0)
          r      (scan/reap-worktree-files!
                  "fixture-scope" "/repo"
                  {:list-fn  (fn [_] (swap! listed inc) [])
                   :roots-fn (fn [_] [])
                   :sweep-fn (fn [& _] (throw (ex-info "must not sweep" {})))
                   :edges-fn (fn [& _] (throw (ex-info "must not retract" {})))})]
      (is (= {:worktree-files 0 :retracted 0 :edges-retracted 0} r))
      (is (zero? @listed) "an empty root set short-circuits before the index is read"))))

(deftest reap-orphan-files-touches-nothing-when-the-index-agrees-with-disk
  (testing "NO-NUKE: every indexed file still on disk means no retraction fires"
    (let [fired (atom 0)]
      (is (= {:orphan-files 0 :retracted 0 :edges-retracted 0}
             (scan/reap-orphan-files!
              "fixture-scope"
              {:list-fn  (fn [_] ["/repo/a.clj" "/repo/b.clj"])
               :exists?  (fn [_] true)
               :sweep-fn (fn [& _] (swap! fired inc) {:retracted 9 :retracted-ids ["x"]})
               :edges-fn (fn [& _] (swap! fired inc) {:retracted 9})})))
      (is (zero? @fired) "not one retraction fired")))

  (testing "a throwing enumeration is contained and reaps nothing"
    (let [fired (atom 0)]
      (is (= {:orphan-files 0 :retracted 0 :edges-retracted 0}
             (scan/reap-orphan-files!
              "fixture-scope"
              {:list-fn  (fn [_] (throw (ex-info "store down" {})))
               :exists?  (fn [_] false)
               :sweep-fn (fn [& _] (swap! fired inc) {:retracted 9 :retracted-ids ["x"]})
               :edges-fn (fn [& _] (swap! fired inc) {:retracted 9})})))
      (is (zero? @fired))))

  (testing "a sweep that retracted no row leaves the edge store alone"
    (let [edges (atom 0)]
      (is (= {:orphan-files 1 :retracted 0 :edges-retracted 0}
             (scan/reap-orphan-files!
              "fixture-scope"
              {:list-fn  (fn [_] ["/repo/ghost.clj"])
               :exists?  (fn [_] false)
               :sweep-fn (fn [_ _] {:retracted 0 :retracted-ids []})
               :edges-fn (fn [& _] (swap! edges inc) {:retracted 3})})))
      (is (zero? @edges)))))

(deftest reap-vanished-files-sums-retractions-and-keeps-the-universes-apart
  (testing "one summary, but a caller can still tell WHICH universe found the
            file — a single :files number could not, and the two passes have
            different remedies"
    (with-redefs [reap/reap-deleted-files!
                  (fn [_ _] {:deleted-files 2 :retracted 3 :edges-retracted 5})
                  reap/reap-orphan-files!
                  (fn [_] {:orphan-files 1 :retracted 7 :edges-retracted 4})]
      (is (= {:deleted-files 2 :orphan-files 1 :retracted 10 :edges-retracted 9}
             (scan/reap-vanished-files! "fixture-scope" {:deleted-paths #{}})))))

  (testing "a pass that found nothing contributes zeroes, never nils"
    (with-redefs [reap/reap-deleted-files!
                  (fn [_ _] {:deleted-files 0 :retracted 0 :edges-retracted 0})
                  reap/reap-orphan-files!
                  (fn [_] {:orphan-files 0 :retracted 0 :edges-retracted 0})]
      (is (= {:deleted-files 0 :orphan-files 0 :retracted 0 :edges-retracted 0}
             (scan/reap-vanished-files! "fixture-scope" nil))))))
