;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scope-universe-trifecta-test
  "Trifectas (golden + property + mutation) over the CARTO-SCAN-UNIVERSE
   boundary that is decidable from values: the universe projections, the
   retirement decision, and the reap and wire shapes over injected
   collaborators. The store-backed boundary (reads, staleness, the sync
   itself) is covered in `scope-universe-test` against a port-installed
   fixture.

   A mutant that decorates the real function calls the ORIGINAL fn object,
   captured below before any mutation can swap the var root."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :as trifecta]
            [hive-carto.cartography.entry-query :as eq]
            [hive-carto.cartography.scan.discovery :as discovery]
            [hive-carto.cartography.scan.tags :as tags]
            [hive-carto.cartography.scan.universe :as universe]
            [hive-carto.cartography.worktree.retired :as retired]
            [hive-carto.cartography.worktree-enter :as wt-enter]
            [hive-carto.cartography.handlers.scan-state-store :as sss]
            [hive-carto.cartography.handlers.sync :as sync]
            [hive-carto.cartography.reconcile.entries :as reconcile-entries]
            [hive-carto.cartography.worktree.registry :as wt-registry]
            [hive-dsl.result :as r]
            [clojure.test :refer [deftest is]]))

(def ^:private original
  "The production fns the decorating mutants wrap, captured unmutated."
  {:retract-files!      universe/retract-files!
   :reap-foreign-files! universe/reap-foreign-files!
   :reap-plan           universe/reap-plan
   :declared-qns        universe/declared-qns
   :resident-rows       universe/resident-rows
   :retired-scopes      retired/retired-scopes
   :verdict             retired/verdict
   :scan-state-worktree retired/scan-state-worktree
   :reap-retired*       wt-enter/reap-retired*
   :parse-porcelain     wt-registry/parse-porcelain
   :universe-reaped?    sync/universe-reaped?
   :handle-sync-now*    sync/handle-sync-now*})

;; =============================================================================
;; discovery/foreign-paths: the complement of the universe inside the root
;; =============================================================================

(trifecta/deftrifecta foreign-path-projection
  hive-carto.cartography.scan.discovery/foreign-paths
  {:golden-path "test/golden/universe-foreign-paths.edn"
   :apply?      true
   :cases       {:nested-checkout ["/r" ["/r/src/a.clj" "/r/wt/src/a.clj"] #{"/r/src/a.clj"}]
                 :outside-root    ["/r" ["/elsewhere/a.clj" "/r/src/a.clj"] #{"/r/src/a.clj"}]
                 :sibling-prefix  ["/r" ["/r2/src/a.clj"] #{}]
                 :trailing-slash  ["/r/" ["/r/ignored/a.clj"] #{}]
                 :sorted-distinct ["/r" ["/r/b.clj" nil "/r/a.clj" "/r/b.clj"] #{}]}
   :gen         (gen/tuple (gen/return "/r")
                           (gen/vector (gen/elements ["/r/a.clj" "/r/n/b.clj" "/x/c.clj" "/r2/d.clj" nil]))
                           (gen/fmap set (gen/vector (gen/elements ["/r/a.clj" "/r/n/b.clj"]))))
   :pred        (fn [out]
                  (and (vector? out)
                       (= out (vec (sort (distinct out))))
                       (every? #(str/starts-with? % "/r/") out)))
   :num-tests   100
   :mutations   [[:every-candidate (fn [_ paths _] (vec (filter string? paths)))]
                 [:ignores-the-root (fn [_ paths owned]
                                      (vec (sort (distinct (remove (set owned) (filter string? paths))))))]
                 [:nothing (constantly [])]]})

;; =============================================================================
;; worktree.retired: what a scan-state row recorded, and which scopes retire
;; =============================================================================

(def ^:private gone-worktree
  {:parent-id    "p"
   :scope-id     "p@feat~gone"
   :branch       "feat/gone"
   :main-dir     "/nonexistent/m"
   :worktree-dir "/nonexistent/m/.claude/worktrees/gone"})

(def ^:private live-worktree
  {:parent-id    "p"
   :scope-id     "p@feat~live"
   :branch       "feat/live"
   :main-dir     "/nonexistent/m"
   :worktree-dir "/nonexistent/m/.claude/worktrees/live"})

(def ^:private finished-delta
  {:status :done :result {:snippets 1 :worktree (assoc gone-worktree :strategy :delta)}})

(trifecta/deftrifecta scan-state-worktree-projection
  hive-carto.cartography.worktree.retired/scan-state-worktree
  {:golden-path "test/golden/universe-scan-state-worktree.edn"
   :cases       {:finished-delta     finished-delta
                 :plain-scope        {:status :done :result {:snippets 9}}
                 :unfinished         {:status :running :started-at 1}
                 ;; CARTO-WT-RETIRE-ON-SCAN: the worktree a delta scan recorded
                 ;; when it STARTED is proof even though it never finished
                 :started-unfinished {:status :running :started-at 1 :worktree live-worktree}
                 :started-then-error {:status :error :error "killed" :worktree live-worktree}
                 :start-not-a-wt-id  {:status :running :worktree (assoc live-worktree :scope-id "p")}
                 :not-a-worktree-id  (assoc-in finished-delta [:result :worktree :scope-id] "p")
                 :no-directory       (update-in finished-delta [:result :worktree] dissoc :worktree-dir)}
   :gen         (gen/elements [finished-delta {:status :done :result {:snippets 9}} {:status :queued} nil
                               {:status :running :worktree live-worktree}])
   :pred        #(or (nil? %) (map? %))
   :num-tests   50
   :mutations   [[:any-recorded-map (fn [state] (get-in state [:result :worktree]))]
                 [:finished-only (fn [state] ((:scan-state-worktree original)
                                              (dissoc state :worktree)))]
                 [:never (constantly nil)]]})

(def ^:private retire-ctx
  {:parent-id "p" :main-dir "/nonexistent/m" :live-scope-ids #{"p@feat~live"}})

(defn- candidate [k worktree verdict]
  {:key k :worktree worktree :verdict verdict})

(trifecta/deftrifecta porcelain-registry
  hive-carto.cartography.worktree.registry/parse-porcelain
  {:golden-path "test/golden/universe-porcelain.edn"
   :cases       {:main-and-prunable (str "worktree /m\nHEAD 00\nbranch refs/heads/master\n\n"
                                         "worktree /m/.claude/worktrees/live\nHEAD 00\nbranch refs/heads/feat/live\n"
                                         "prunable gitdir file points to non-existent location\n\n")
                 :locked-detached   "worktree /m\nbare\n\nworktree /w\nHEAD 11\ndetached\nlocked\n"
                 :locked-reason     "worktree /w\nbranch refs/heads/x\nlocked on usb\n"
                 :empty             ""
                 :garbage           "nothing here\n"}
   :gen         (gen/fmap (fn [rows]
                            (apply str (map (fn [[p b l pr]]
                                              (str "worktree /" p "\n"
                                                   (when b (str "branch refs/heads/" b "\n"))
                                                   (when l "locked\n") (when pr "prunable x\n") "\n"))
                                            rows)))
                          (gen/vector (gen/tuple gen/string-alphanumeric
                                                 (gen/one-of [(gen/return nil) gen/string-alphanumeric])
                                                 gen/boolean gen/boolean)))
   :pred        (fn [out] (and (vector? out) (every? #(string? (:path %)) out)))
   :num-tests   200
   :mutations   [[:never-prunable (fn [t] (mapv #(assoc % :prunable? false) ((:parse-porcelain original) t)))]
                 [:full-ref (fn [t] (mapv #(update % :branch (fn [b] (some->> b (str "refs/heads/"))))
                                          ((:parse-porcelain original) t)))]
                 [:main-dropped (fn [t] (vec (rest ((:parse-porcelain original) t))))]]})

(trifecta/deftrifecta retired-scope-decision
  hive-carto.cartography.worktree.retired/retired-scopes
  {:golden-path "test/golden/universe-retired-scopes.edn"
   :apply?      true
   :cases       {:removed-checkout [retire-ctx [(candidate "p@feat~gone" gone-worktree :retirable)
                                                (candidate (:worktree-dir gone-worktree) gone-worktree :retirable)]]
                 :still-registered [retire-ctx [(candidate "k" gone-worktree :deferred)]]
                 :renamed          [retire-ctx [(candidate "k" gone-worktree :renamed)]]
                 :git-unknown      [retire-ctx [(candidate "k" gone-worktree :unknown)]]
                 :checked-out-live [retire-ctx [(candidate "k" (assoc gone-worktree :scope-id "p@feat~live") :retirable)]]
                 :another-clone    [retire-ctx [(candidate "k" (assoc gone-worktree :main-dir "/clone") :retirable)]]
                 :another-project  [retire-ctx [(candidate "k" (assoc gone-worktree :parent-id "q" :scope-id "q@feat~gone") :retirable)]]}
   :gen         (gen/tuple (gen/return retire-ctx)
                           (gen/vector (gen/fmap (fn [[k w v]] (candidate k w v))
                                                 (gen/tuple gen/string-alphanumeric
                                                            (gen/elements [gone-worktree live-worktree])
                                                            (gen/elements [:retirable :deferred :renamed :live :unknown])))))
   :pred        (fn [{:keys [retirable deferred renamed]}]
                  (and (vector? retirable) (vector? deferred) (vector? renamed)
                       (not-any? #(= "p@feat~live" (:scope-id %)) retirable)))
   :num-tests   200
   :mutations   [[:retire-the-deferred
                  (fn [ctx cs] ((:retired-scopes original) ctx (map #(update % :verdict {:deferred :retirable} (:verdict %)) cs)))]
                 [:ignore-the-clone
                  (fn [ctx cs] ((:retired-scopes original) ctx (map #(assoc-in % [:worktree :main-dir] (:main-dir ctx)) cs)))]
                 [:retire-nothing (constantly {:retirable [] :deferred [] :renamed []})]]})

(trifecta/deftrifecta git-verdict
  hive-carto.cartography.worktree.retired/verdict
  {:golden-path "test/golden/universe-git-verdict.edn"
   :apply?      true
   :cases       {:pruned               [gone-worktree [] false false]
                 :admin-present-no-dir [gone-worktree [] true false]
                 :prunable             [gone-worktree [{:path (:worktree-dir gone-worktree) :branch "feat/gone"
                                                        :locked? false :prunable? true}] true false]
                 :locked               [gone-worktree [{:path (:worktree-dir gone-worktree) :branch "feat/gone"
                                                        :locked? true :prunable? false}] true false]
                 :live                 [gone-worktree [{:path (:worktree-dir gone-worktree) :branch "feat/gone"
                                                        :locked? false :prunable? false}] true true]
                 :renamed              [gone-worktree [{:path (:worktree-dir gone-worktree) :branch "feat/other"
                                                        :locked? false :prunable? false}] true true]
                 :admin-unknown        [gone-worktree [] nil false]
                 :git-unanswered       [gone-worktree nil false false]}
   :gen         (gen/tuple (gen/return gone-worktree)
                           (gen/one-of [(gen/return nil)
                                        (gen/vector (gen/hash-map :path (gen/elements [(:worktree-dir gone-worktree) "/x"])
                                                                  :branch (gen/elements ["feat/gone" "feat/other" nil])
                                                                  :locked? gen/boolean :prunable? gen/boolean))])
                           (gen/elements [true false nil])
                           (gen/elements [true false nil]))
   :pred        #(contains? #{:retirable :deferred :renamed :live :unknown} %)
   :num-tests   200
   :mutations   [[:disk-probe-only (fn [_ registered _ exists?]
                                     (cond (nil? registered) :unknown (false? exists?) :retirable :else :live))]
                 [:ignores-the-admin-entry (fn [w registered _ exists?]
                                             ((:verdict original) w registered false exists?))]
                 [:prunable-retires (fn [w registered admin? exists?]
                                      (if (some :prunable? registered)
                                        :retirable
                                        ((:verdict original) w registered admin? exists?)))]]})

;; =============================================================================
;; scan.universe: the read projection and the reap, over injected collaborators
;; =============================================================================

(defn- under-src
  "A universe that admits only `<root>/src/**`."
  [_root paths]
  (set (filter #(str/starts-with? % "/r/src/") paths)))

(def ^:private row
  {:own         {:id "own" :project-id "p" :tags ["file:/r/src/a.clj" "ns:demo.a" "qn:demo.a/own"]}
   :parent-copy {:id "parent-copy" :project-id "p" :tags ["file:/r/wt/src/a.clj" "ns:demo.a" "qn:demo.a/gone"]}
   ;; a nested copy re-minted the id of a form the owned /r/src/a.clj declares
   :shared      {:id "shared" :project-id "p" :tags ["file:/r/wt/src/a.clj" "ns:demo.a" "qn:demo.a/f"]}
   :wt-own      {:id "wt-own" :project-id "p@x" :tags ["file:/r/wt/src/a.clj" "ns:demo.a" "qn:demo.a/f"]}
   :ownerless   {:id "ownerless" :tags ["file:/r/wt/src/b.clj"]}
   :metadata    {:id "metadata" :project-id "p" :tags ["kind:meta"]}
   :elsewhere   {:id "elsewhere" :project-id "p" :tags ["file:/x/c.clj"]}})

(defn- owner-a
  "The owned file /r/src/a.clj declares demo.a/f (and demo.a/own)."
  [nsn]
  (get {"demo.a" {:file "/r/src/a.clj" :qns #{"demo.a/f" "demo.a/own"}}} nsn))

(trifecta/deftrifecta resident-row-projection
  hive-carto.cartography.scan.universe/resident-rows
  {:golden-path "test/golden/universe-resident-rows.edn"
   :apply?      true
   :xf          (partial mapv :id)
   :cases       {:parent-read    [(mapv row [:own :parent-copy :shared :metadata :elsewhere])
                                  {:pid "p" :parent "p" :root "/r" :universe-fn under-src :owner-fn owner-a}]
                 :worktree-read  [(mapv row [:wt-own :own :parent-copy :shared :ownerless])
                                  {:pid "p@x" :parent "p" :root "/r" :own-root "/r/wt"
                                   :universe-fn under-src :owner-fn owner-a}]
                 :owner-unknown  [(mapv row [:own :shared])
                                  {:pid "p" :parent "p" :root "/r" :universe-fn under-src
                                   :owner-fn (fn [_] (throw (ex-info "outline down" {})))}]
                 :unplaced       [(mapv row [:own :parent-copy])
                                  {:pid "p" :parent "p" :root nil :universe-fn under-src :owner-fn owner-a}]
                 :collector-down [(mapv row [:own :parent-copy])
                                  {:pid "p" :parent "p" :root "/r" :owner-fn owner-a
                                   :universe-fn (fn [& _] (throw (ex-info "git is gone" {})))}]}
   :gen         (gen/tuple (gen/fmap #(mapv row %) (gen/vector (gen/elements (keys row))))
                           (gen/return {:pid "p" :parent "p" :root "/r" :universe-fn under-src :owner-fn owner-a}))
   :pred        vector?
   :num-tests   100
   :mutations   [[:no-mask (fn [rows _] rows)]
                 [:masks-the-readers-own-rows
                  (fn [rows opts] ((:resident-rows original) rows (assoc opts :pid (:parent opts))))]
                 [:masks-declared-qns
                  (fn [rows opts] ((:resident-rows original) rows (assoc opts :owner-fn (constantly nil))))]
                 [:masks-everything (fn [_ _] [])]]})

(defn- snippet-bridges
  "Reconcile bridges over an in-memory row set: two rows per file of ns
   `demo.a` (qns `demo.a/f` and `demo.a/g`), `file->ns` answering `demo.a`
   for every path. Deletes are recorded nowhere; the sweep answers the ids it
   chose, which is what the edge retraction is chained off."
  []
  (let [rows (fn [f] [{:id (str f "#f") :tags ["carto" "ns:demo.a" "qn:demo.a/f" (str "file:" f)]}
                      {:id (str f "#g") :tags ["carto" "ns:demo.a" "qn:demo.a/g" (str "file:" f)]}])]
    {:query-by-tags (fn [_tags _pid] (mapcat rows ["/r/a.clj" "/r/b.clj"]))
     :delete!       (fn [_id] true)
     :file->ns      (constantly "demo.a")}))

(defn- recording-retract-deps
  "Fresh collaborators for `retract-files!`: the PRODUCTION file-keyed sweep
   (`reconcile.entries/retract-file-snippets!`) over `snippet-bridges`, an
   edge retraction counting the ids it is handed, and a hash store holding
   /r/a.clj in both tiers plus an unrelated /r/keep.clj."
  []
  {:sweep-fn (fn [pid file->keep]
               (reconcile-entries/retract-file-snippets! pid file->keep (snippet-bridges)))
   :edges-fn (fn [_pid ids] {:retracted (count ids)})
   :store    {:query   (fn [[_ tier]]
                         (if (= tier tags/perfile-hash-tag)
                           [{:id "clj-a" :tags ["carto" tier "file:/r/a.clj"]}
                            {:id "clj-keep" :tags ["carto" tier "file:/r/keep.clj"]}]
                           [{:id "poly-a" :tags ["carto" tier "file:/r/a.clj"]}]))
              :delete! (fn [_id] true)}})

(trifecta/deftrifecta retract-files-boundary
  hive-carto.cartography.scan.universe/retract-files!
  {:golden-path "test/golden/universe-retract-files.edn"
   :apply?      true
   :cases       {:two-files    ["p" ["/r/a.clj" "/r/b.clj"] (recording-retract-deps)]
                 :no-files     ["p" [] (recording-retract-deps)]
                 :duplicates   ["p" ["/r/a.clj" nil "/r/a.clj"] (recording-retract-deps)]
                 :keeps-owned  ["p" {"/r/a.clj" #{"demo.a/f"}} (recording-retract-deps)]
                 :keep-nothing ["p" {"/r/a.clj" #{}} (recording-retract-deps)]
                 :no-store     ["p" ["/r/a.clj"] (assoc (recording-retract-deps) :store nil)]
                 :sweep-down   ["p" ["/r/a.clj"] (assoc (recording-retract-deps)
                                                        :sweep-fn (fn [& _] (throw (ex-info "store down" {}))))]}
   :gen         (gen/fmap (fn [[paths keeps]]
                            ["p" (zipmap paths (map set keeps)) (recording-retract-deps)])
                          (gen/tuple (gen/vector (gen/elements ["/r/a.clj" "/r/b.clj"]))
                                     (gen/vector (gen/vector (gen/elements ["demo.a/f" "demo.a/g" "demo.b/h"])))))
   :pred        (fn [out] (and (map? out) (every? nat-int? (vals out))))
   :num-tests   100
   :mutations   [[:ignores-the-keep (fn [pid files deps]
                                      ((:retract-files! original) pid
                                       (if (map? files) (vec (keys files)) files) deps))]
                 [:keeps-hash-rows (fn [pid paths deps]
                                     (assoc ((:retract-files! original) pid paths deps) :hash-rows 0))]
                 [:keeps-edges (fn [pid paths deps]
                                 ((:retract-files! original) pid paths (assoc deps :edges-fn (constantly {}))))]
                 [:nothing (constantly {:files 0 :retracted 0 :edges-retracted 0 :hash-rows 0})]]})

(def ^:private reap-deps
  ;; /r/wt/a.clj is a nested copy of the owned /r/src/a.clj (ns demo.a, which
  ;; declares demo.a/f); /r/ignored/b.clj declares demo.b, which no owned file
  ;; does. The retract answers how many files it was handed and how many qns
  ;; it was told to keep, so a lost keep set shows in the golden.
  {:universe-fn under-src
   :members-fn  (constantly [])
   :ns-fn       {"/r/wt/a.clj" "demo.a" "/r/ignored/b.clj" "demo.b" "/r/src/a.clj" "demo.a"}
   :owner-fn    (fn [_root nsn] (get {"demo.a" {:file "/r/src/a.clj" :qns #{"demo.a/f"}}} nsn))
   :retract-fn  (fn [_pid file->keep]
                  {:retracted       (count file->keep)
                   :edges-retracted (reduce + 0 (map count (vals file->keep)))
                   :hash-rows       (count file->keep)})})

(def ^:private reap-candidates
  ["/r/src/a.clj" "/r/wt/a.clj" "/r/ignored/b.clj" "/elsewhere/c.clj"])

(trifecta/deftrifecta reap-foreign-boundary
  hive-carto.cartography.scan.universe/reap-foreign-files!
  {:golden-path "test/golden/universe-reap-foreign-files.edn"
   :apply?      true
   :cases       {:nested-and-ignored [ "p" "/r" reap-candidates reap-deps]
                 :member-left-alone  ["p" "/r" reap-candidates
                                      (assoc reap-deps :members-fn
                                             (constantly [{:dir "/r/wt" :project-id "member"}]))]
                 :undecidable        ["p" "/r" reap-candidates
                                      (assoc reap-deps :universe-fn
                                             (fn [& _] (throw (ex-info "git is gone" {}))))]
                 :owner-unreadable   ["p" "/r" reap-candidates
                                      (assoc reap-deps :owner-fn
                                             (constantly {:file "/r/src/a.clj" :qns nil}))]
                 :owner-outside      ["p" "/r" reap-candidates
                                      (assoc reap-deps :owner-fn
                                             (constantly {:file "/r/wt/a.clj" :qns #{"demo.a/f"}}))]
                 :no-project-dir     ["p" nil reap-candidates reap-deps]
                 :nothing-foreign    ["p" "/r" ["/r/src/a.clj"] reap-deps]}
   :gen         (gen/fmap (fn [cands] ["p" "/r" cands reap-deps])
                          (gen/vector (gen/elements reap-candidates)))
   :pred        (fn [out] (and (map? out)
                               (every? nat-int? (vals (dissoc out :rescan)))
                               (every? #(str/starts-with? % "/r/src/") (:rescan out))))
   :num-tests   100
   :mutations   [[:members-not-excluded
                  (fn [pid dir cands deps]
                    ((:reap-foreign-files! original) pid dir cands (assoc deps :members-fn (constantly []))))]
                 [:universe-ignored
                  (fn [pid dir cands deps]
                    ((:reap-foreign-files! original) pid dir cands (assoc deps :universe-fn (constantly #{}))))]
                 [:owners-ignored
                  (fn [pid dir cands deps]
                    ((:reap-foreign-files! original) pid dir cands (assoc deps :owner-fn (constantly nil))))]
                 [:no-rescan
                  (fn [pid dir cands deps]
                    (assoc ((:reap-foreign-files! original) pid dir cands deps) :rescan []))]
                 [:nothing (constantly {:foreign-files 0 :retracted 0 :edges-retracted 0 :hash-rows 0
                                        :rescan [] :deferred 0})]]})

(trifecta/deftrifecta reap-plan-decision
  hive-carto.cartography.scan.universe/reap-plan
  {:golden-path "test/golden/universe-reap-plan.edn"
   :apply?      true
   :cases       {:shared-row   [["/r/wt/a.clj"] {"/r/wt/a.clj" "demo.a"}
                                {"demo.a" {:file "/r/src/a.clj" :qns #{"demo.a/f"}}}]
                 :unowned-ns   [["/r/x/b.clj"] {"/r/x/b.clj" "demo.b"}
                                {"demo.a" {:file "/r/src/a.clj" :qns #{"demo.a/f"}}}]
                 :no-ns        [["/r/x/c.txt"] {} {}]
                 :unreadable   [["/r/wt/a.clj"] {"/r/wt/a.clj" "demo.a"}
                                {"demo.a" {:file "/r/src/a.clj" :qns nil}}]
                 :empty-outline [["/r/wt/a.clj"] {"/r/wt/a.clj" "demo.a"}
                                 {"demo.a" {:file "/r/src/a.clj" :qns #{}}}]
                 :two-copies   [["/r/wt/a.clj" "/r/wt2/a.clj" nil "/r/wt/a.clj"]
                                {"/r/wt/a.clj" "demo.a" "/r/wt2/a.clj" "demo.a"}
                                {"demo.a" {:file "/r/src/a.clj" :qns #{"demo.a/f" "demo.a/g"}}}]}
   :gen         (gen/let [paths (gen/vector (gen/fmap #(str "/r/" %) gen/string-alphanumeric) 0 5)
                          nss   (gen/vector (gen/elements ["demo.a" "demo.b" nil]) 5)
                          qns   (gen/one-of [(gen/return nil)
                                             (gen/set (gen/elements ["demo.a/f" "demo.a/g"]))])]
                  [paths
                   (into {} (keep (fn [[p n]] (when n [p n]))) (map vector paths nss))
                   {"demo.a" {:file "/r/src/a.clj" :qns qns}}])
   :pred        (fn [{:keys [keep rescan deferred]}]
                  (and (map? keep) (vector? rescan) (vector? deferred)
                       (empty? (filter (set deferred) (keys keep)))))
   :num-tests   200
   :mutations   [[:sweep-everything (fn [foreign _ _]
                                      {:keep (zipmap (filter string? foreign) (repeat #{}))
                                       :rescan [] :deferred []})]
                 [:unknown-swept (fn [foreign file-ns owners]
                                   ((:reap-plan original) foreign file-ns
                                    (update-vals owners #(update % :qns (fnil identity #{})))))]
                 [:keep-without-rescan (fn [foreign file-ns owners]
                                         (assoc ((:reap-plan original) foreign file-ns owners) :rescan []))]]})

(trifecta/deftrifecta declared-qn-set
  hive-carto.cartography.scan.universe/declared-qns
  {:golden-path "test/golden/universe-declared-qns.edn"
   :cases       {:outline   {:ns "demo.a" :forms [{:name "demo.a" :type :ns} {:name "f" :type :defn}
                                                  {:name "^:x g" :type :defn} {:name "" :type :def}]}
                 :no-forms  {:ns "demo.a" :forms []}
                 :error     {:error "unreadable"}
                 :no-ns     {:forms [{:name "f" :type :defn}]}
                 :absent    nil}
   :gen         (gen/let [nsn   (gen/elements ["demo.a" "" nil])
                          names (gen/vector (gen/elements ["f" "g" "" "a b" nil]))]
                  {:ns nsn :forms (mapv (fn [n] {:name n :type :defn}) names)})
   :pred        #(or (nil? %) (set? %))
   :num-tests   200
   :mutations   [[:unknown-is-empty (fn [o] (or ((:declared-qns original) o) #{}))]
                 [:bare-names (fn [o] (some->> ((:declared-qns original) o)
                                                (into #{} (map #(subs % (inc (str/index-of % "/")))))))]
                 [:nothing (constantly #{})]]})

;; =============================================================================
;; worktree-enter/reap-retired*: the retirement, over injected collaborators
;; =============================================================================

(defn- stub-registry
  "A registry port answering git's registry as values: `listed` for
   `git worktree list`, `admin` for the admin entries; nil = git failed."
  [listed admin]
  (reify wt-registry/IWorktreeRegistry
    (registered-worktrees [_ _] (if listed (r/ok listed) (r/err :worktree/registry-unavailable {})))
    (admin-worktree-dirs [_ _] (if admin (r/ok admin) (r/err :worktree/registry-unavailable {})))))

(defn- retire-port
  "Collaborators for `reap-retired*`: scan-state remembering the removed
   worktree under both spellings, the live one, and a plain scope; git
   registering only the live worktree (the removed one's admin entry is
   pruned); a copy that succeeds."
  [overrides]
  (merge {:scan-states-fn    (fn []
                               [[(:worktree-dir gone-worktree) {:status :done :result {:worktree gone-worktree}}]
                                ["p@feat~gone" {:status :done :result {:worktree gone-worktree}}]
                                [(:worktree-dir live-worktree) {:status :done :result {:worktree live-worktree}}]
                                ["p" {:status :done :result {:snippets 3}}]])
          :live-worktrees-fn (fn [_main] [{:dir (:worktree-dir live-worktree) :branch "feat/live"}])
          :dir-exists?       (fn [dir] (= dir (:worktree-dir live-worktree)))
          :registry          (stub-registry [{:path (:worktree-dir live-worktree) :branch "feat/live"
                                              :locked? false :prunable? false}]
                                            #{(:worktree-dir live-worktree)})
          :archive-fn        (fn [scope _] (r/ok {:file (str "/archive/" scope ".edn")}))
          :purge-fn          (fn [_scope] {:carto-entries 2 :kg-edges 1})
          :clear-state-fn    (fn [_key] {:cleared true})}
         overrides))

(def ^:private retire-request {:main-dir "/nonexistent/m" :parent-id "p"})

(def ^:private act (assoc retire-request :i-mean-it true))

(trifecta/deftrifecta retire-worktree-scopes
  hive-carto.cartography.worktree-enter/reap-retired*
  {:golden-path "test/golden/universe-reap-retired.edn"
   :apply?      true
   :cases       {:dry-run-by-default  [(retire-port {}) retire-request]
                 :truthy-not-true     [(retire-port {}) (assoc retire-request :i-mean-it "yes")]
                 :retires-the-removed [(retire-port {}) act]
                 :admin-still-there   [(retire-port {:registry (stub-registry
                                                                [{:path (:worktree-dir live-worktree) :branch "feat/live"
                                                                  :locked? false :prunable? false}]
                                                                #{(:worktree-dir live-worktree) (:worktree-dir gone-worktree)})})
                                       act]
                 :git-unanswered      [(retire-port {:registry (stub-registry nil nil)}) act]
                 :archive-fails       [(retire-port {:archive-fn (fn [_ _] (r/err :worktree/archive-write-failed {}))}) act]
                 :archive-throws      [(retire-port {:archive-fn (fn [_ _] (throw (ex-info "disk full" {})))}) act]
                 :no-scan-state-seam  [(dissoc (retire-port {}) :scan-states-fn) act]
                 :blank-main-dir      [(retire-port {}) (assoc act :main-dir "")]
                 :purge-fails         [(retire-port {:purge-fn (fn [_] (throw (ex-info "kg down" {})))}) act]}
   :gen         (gen/fmap (fn [[admin? listed? i-mean-it]]
                            [(retire-port {:registry (stub-registry (when listed? [])
                                                                    (if admin? #{(:worktree-dir gone-worktree)} #{}))})
                             (assoc retire-request :i-mean-it i-mean-it)])
                          (gen/tuple gen/boolean gen/boolean (gen/elements [true false nil "true"])))
   :pred        (fn [out] (and (vector? (:retired-scopes out)) (map? (:archives out))
                               (every? #(contains? (:archives out) %) (:retired-scopes out))))
   :num-tests   100
   :mutations   [[:purges-without-copy
                  (fn [ctx req] ((:reap-retired* original) (assoc ctx :archive-fn (fn [_ _] (r/ok {:file nil}))) req))]
                 [:purges-when-copy-fails
                  (fn [ctx req] ((:reap-retired* original) (assoc ctx :archive-fn (fn [_ _] (r/ok {:file "x"}))) req))]
                 [:acts-on-truthy (fn [ctx req] ((:reap-retired* original) ctx (update req :i-mean-it boolean)))]
                 [:ignores-the-admin-entry
                  (fn [ctx req] ((:reap-retired* original)
                                 (update ctx :registry (fn [g] (stub-registry (:ok (wt-registry/registered-worktrees g "m")) #{})))
                                 req))]]})

(deftest a-branch-git-still-registers-keeps-its-scope-live
  ;; M2 witness (review rv-scan-universe-2). Branch feat moved from worktree
  ;; A to worktree B; B is unmounted (registered, admin entry present, dir
  ;; missing) and A was pruned. On 1d1eee7 the live ids came from the dirs
  ;; on disk, so B's branch was not live, p@feat read as retirable through
  ;; A's remembered scan-state, and worktree-reap purged B's live scope.
  (let [a       "/nonexistent/m/.claude/worktrees/a"
        b       "/nonexistent/m/.claude/worktrees/b"
        old-a   {:parent-id "p" :scope-id "p@feat" :branch "feat"
                 :main-dir "/nonexistent/m" :worktree-dir a}
        purged  (atom [])
        ctx     (retire-port {:scan-states-fn    (fn [] [[a {:status :done :result {:worktree old-a}}]])
                              :live-worktrees-fn (constantly [])
                              :dir-exists?       (constantly false)
                              :registry          (stub-registry [{:path b :branch "feat"
                                                                  :locked? false :prunable? false}]
                                                                #{b})
                              :purge-fn          (fn [scope] (swap! purged conj scope) {:carto-entries 1})})
        report  (wt-enter/retire-candidates* ctx retire-request)
        done    (wt-enter/reap-retired* ctx act)]
    (is (not-any? #{"p@feat"} (map :scope-id (:retire-candidates report)))
        "a branch git still registers is live, wherever its directory is")
    (is (= [] (:retired-scopes done)))
    (is (= [] @purged) "B's live scope is never purged")))

(deftest a-registered-detached-head-keeps-an-unmounted-scope-live
  (let [a "/nonexistent/m/.claude/worktrees/old"
        b "/nonexistent/m/.claude/worktrees/new"
        sha "0123456789abcdef0123456789abcdef01234567"
        scope "p@detached-0123456789ab"
        old-a {:parent-id "p" :scope-id scope :branch "detached-0123456789ab"
               :main-dir "/nonexistent/m" :worktree-dir a}
        purged (atom [])
        ctx (retire-port {:scan-states-fn (fn [] [[a {:status :done :result {:worktree old-a}}]])
                          :dir-exists? (constantly false)
                          :registry (stub-registry [{:path b :branch nil :head sha
                                                     :locked? false :prunable? false}] #{b})
                          :purge-fn (fn [id] (swap! purged conj id) {:carto-entries 1})})]
    (is (empty? (:retire-candidates (wt-enter/retire-candidates* ctx retire-request))))
    (is (empty? (:retired-scopes (wt-enter/reap-retired* ctx act))))
    (is (empty? @purged))))

(deftest an-unprovable-registered-detached-head-defers-retirement
  (let [a "/nonexistent/m/.claude/worktrees/old"
        b "/nonexistent/m/.claude/worktrees/new"
        old-a {:parent-id "p" :scope-id "p@detached-0123456789ab"
               :branch "detached-0123456789ab" :main-dir "/nonexistent/m" :worktree-dir a}
        ctx (retire-port {:scan-states-fn (fn [] [[a {:status :done :result {:worktree old-a}}]])
                          :dir-exists? (constantly false)
                          :registry (stub-registry [{:path b :branch nil :head nil
                                                     :locked? false :prunable? false}] #{b})})
        report (wt-enter/retire-candidates* ctx retire-request)]
    (is (empty? (:retire-candidates report)))
    (is (= :worktree/detached-head-unknown (:error report)))))

(deftest an-ignored-dialect-declares-no-protected-qns
  (let [foreign "/r/nested/demo/core.cljs"
        owned-clj "/r/src/demo/core.clj"
        ignored-cljs "/r/src/demo/core.cljs"
        removed (atom nil)
        owner {:file owned-clj :files [owned-clj ignored-cljs]
               :qns #{"demo.core/kept" "demo.core/ignored"}
               :qns-by-file {owned-clj #{"demo.core/kept"}
                             ignored-cljs #{"demo.core/ignored"}}}]
    (universe/reap-foreign-files! "p" "/r" [foreign]
      {:universe-fn (fn [_ paths] (set (filter #{owned-clj} paths)))
       :members-fn (constantly [])
       :ns-fn (constantly "demo.core")
       :owner-fn (fn [_ _] owner)
       :retract-fn (fn [_ keep] (reset! removed keep) {})})
    (is (= {foreign #{"demo.core/kept"}} @removed))
    (is (= [] (universe/resident-rows
               [{:id "ignored" :tags ["ns:demo.core" "qn:demo.core/ignored"
                                      (str "file:" foreign)]}]
               {:pid "p" :root "/r"
                :universe-fn (fn [_ paths] (set (filter #{owned-clj} paths)))
                :owner-fn (fn [_] owner)})))))

(deftest an-unreadable-eligible-dialect-defers-a-foreign-reap
  (let [foreign "/r/nested/demo/core.cljs"
        owned "/r/src/demo/core.clj"
        removed (atom nil)
        result (universe/reap-foreign-files! "p" "/r" [foreign]
                 {:universe-fn (fn [_ paths] (set (filter #{owned} paths)))
                  :members-fn (constantly [])
                  :ns-fn (constantly "demo.core")
                  :owner-fn (fn [_ _] {:file owned :files [owned]
                                      :qns #{"demo.core/kept"} :qns-by-file {owned nil}})
                  :retract-fn (fn [_ keep] (reset! removed keep) {})})]
    (is (= 1 (:deferred result)))
    (is (nil? @removed))))

(deftest sync-docstring-describes-report-only-retirement
  (let [description (:doc (meta #'sync/sync-scope!*))]
    (is (str/includes? description "a main checkout reports worktree scopes"))
    (is (not (str/includes? description "a main checkout retires the worktree scopes")))
    (is (str/includes? description ":retire-candidates :retire-deferred :retire-renamed"))))

(deftest a-stale-disk-branch-does-not-keep-a-pruned-scope-live
  (let [a "/nonexistent/m/.claude/worktrees/a"
        old-a {:parent-id "p" :scope-id "p@feat" :branch "feat"
               :main-dir "/nonexistent/m" :worktree-dir a}
        ctx (retire-port {:scan-states-fn (fn [] [[a {:status :done :result {:worktree old-a}}]])
                          :live-worktrees-fn (constantly [{:dir a :branch "feat"}])
                          :dir-exists? (constantly false)
                          :registry (stub-registry [] #{})})
        report (wt-enter/retire-candidates* ctx retire-request)]
    (is (= ["p@feat"] (mapv :scope-id (:retire-candidates report)))
        "only git's registered branches constitute a live scope")))

;; =============================================================================
;; scan-state-store/read-scan-states: the registry a retirement reads
;; =============================================================================

(defn- rows-query
  "A stub :carto-slot query answering scan-state [pid content] tuples."
  [rows]
  (fn [_query] rows))

(trifecta/deftrifecta remembered-scan-state-rows
  hive-carto.cartography.handlers.scan-state-store/read-scan-states
  {:golden-path "test/golden/universe-read-scan-states.edn"
   :cases       {:mixed-rows (rows-query [["/w/live" "{:status :done}"]
                                          ["broken" "{:status"]
                                          ["vector" "[1 2]"]
                                          [:not-a-string "{:status :done}"]])
                 :store-down (fn [_] (throw (ex-info "kg down" {})))
                 :empty      (rows-query [])}
   :gen         (gen/elements [(rows-query []) (rows-query [["k" "{:a 1}"]]) (rows-query [["k" "nope"]])])
   :pred        map?
   :num-tests   50
   :mutations   [[:keeps-unreadable (fn [query-fn] (into {} (query-fn nil)))]
                 [:nothing (constantly {})]]})

;; =============================================================================
;; handlers.sync: the wire, and when hygiene is worth reporting
;; =============================================================================

(def ^:private clean-universe
  {:foreign-files 0 :retracted 0 :edges-retracted 0 :hash-rows 0
   :rescan [] :deferred 0
   :retire-candidates [] :retire-deferred [] :retire-renamed []})

(trifecta/deftrifecta universe-reaped-decision
  hive-carto.cartography.handlers.sync/universe-reaped?
  {:golden-path "test/golden/universe-reaped.edn"
   :cases       {:clean      clean-universe
                 :absent     nil
                 :foreign    (assoc clean-universe :foreign-files 2)
                 :rescan     (assoc clean-universe :rescan ["/r/src/a.clj"])
                 :deferred   (assoc clean-universe :deferred 1)
                 :candidate  (assoc clean-universe :retire-candidates ["p@feat~gone"])
                 :git-defers (assoc clean-universe :retire-deferred ["p@feat~live"])
                 :renamed    (assoc clean-universe :retire-renamed ["p@feat~old"])
                 :failed     (assoc clean-universe :error :retire-report-failed)}
   :gen         (gen/one-of [(gen/fmap #(assoc clean-universe :foreign-files %) gen/nat)
                             (gen/fmap #(assoc clean-universe :deferred %) gen/nat)
                             (gen/fmap #(assoc clean-universe :rescan %) (gen/vector gen/string-alphanumeric 0 2))
                             (gen/fmap #(assoc clean-universe :retire-deferred %) (gen/vector gen/string-alphanumeric 0 2))])
   :pred        boolean?
   :num-tests   50
   :mutations   [[:always (constantly true)]
                 [:never (constantly false)]
                 [:ignores-the-deferred (fn [u] ((:universe-reaped? original) (assoc u :retire-deferred [])))]]})

(defn- stub-sync
  "Sync deps whose `:sync!` answers `route-map`: the documented seam that
   lets the wire shaping run without a store."
  [route-map]
  {:sync! (fn [_ _] route-map)})

(def ^:private wire-params {:scope "/nonexistent/sync-wire"})

(defn- read-wire [result]
  (json/read-str (:text result) :key-fn keyword))

(trifecta/deftrifecta sync-wire-universe
  hive-carto.cartography.handlers.sync/handle-sync-now*
  {:golden-path "test/golden/universe-sync-wire.edn"
   :apply?      true
   :xf          read-wire
   :cases       {:clean-no-changes    [(stub-sync {:route :no-changes :message "up to date" :baseline 3
                                                   :universe clean-universe})
                                       wire-params]
                 :reaped-no-changes   [(stub-sync {:route :no-changes :message "up to date" :baseline 3
                                                   :universe (assoc clean-universe :foreign-files 2
                                                                    :retracted 2 :hash-rows 2)})
                                       wire-params]
                 :retired-incremental [(stub-sync {:route :incremental :synced-files 1 :deleted 0
                                                   :retracted 0 :edges-retracted 0 :snippets 4
                                                   :forced-paths 0 :uncertified 0 :message "synced"
                                                   :universe (assoc clean-universe
                                                                    :retired-scopes ["p@feat~gone"]
                                                                    :cleared-states 2 :retired-rows 2)})
                                       wire-params]}
   :gen         (gen/return [(stub-sync {:route :no-changes :message "m" :baseline 1 :universe clean-universe})
                             wire-params])
   :pred        (fn [result] (= "sync" (:command (read-wire result))))
   :num-tests   20
   :mutations   [[:never-reports
                  (fn [deps params]
                    ((:handle-sync-now* original)
                     (update deps :sync! (fn [s] (fn [d p] (dissoc (s d p) :universe))))
                     params))]
                 [:always-reports
                  (fn [deps params]
                    ((:handle-sync-now* original)
                     (update deps :sync! (fn [s] (fn [d p] (update (s d p) :universe assoc :error :forced))))
                     params))]]})

;; =============================================================================
;; entry-query/inherited-rows: the index as stored, with worktree inheritance
;; =============================================================================

(defn- echo-scope
  "A stub facade answering one row named after each scope it was asked for,
   in the order asked: a `:project-ids` OR-filter answers every spelling."
  [opts]
  (mapv (fn [s] {:id s :content? (boolean (:include-content? opts))})
        (or (seq (:project-ids opts)) [(:project-id opts)])))

(trifecta/deftrifecta inherited-row-read
  hive-carto.cartography.entry-query/inherited-rows
  {:golden-path "test/golden/universe-inherited-rows.edn"
   :apply?      true
   :cases       {:plain-scope    [["carto"] "p" {:query-fn echo-scope}]
                 :worktree-scope [["carto"] "p@feat~x" {:query-fn echo-scope}]
                 :facade-down    [["carto"] "p" {:query-fn (fn [_] (throw (ex-info "store down" {})))}]}
   :gen         (gen/tuple (gen/return ["carto"])
                           (gen/elements ["p" "p@feat~x" "q@main"])
                           (gen/return {:query-fn echo-scope}))
   :pred        #(or (nil? %) (seq %))
   :num-tests   50
   :mutations   [[:no-inheritance (fn [tags pid opts]
                                    (eq/query-entries tags (merge {:project-id pid} opts)))]
                 [:nothing (constantly [])]]})
