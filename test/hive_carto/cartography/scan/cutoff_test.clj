;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.cutoff-test
  "CWF-2: scan-files! early cutoff, HIGH-durability project prep cached by
   config hash, and no workspace project-tree walk inside a KG pass. Every
   collaborator is a recording port; no with-redefs."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.scope-expand :as scope-expand]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.cutoff :as cutoff]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.cartography.scan.scope-prep :as scope-prep]
            [hive-carto.cartography.scope-roots :as scope-roots]
            [hive-carto.cartography.scan.incremental-analysis :as ia]
            [hive-carto.cartography.scan.macro-semantics :as macro-semantics]
            [hive-carto.cartography.purge :as purge]
            [hive-carto.cartography.handlers.admin :as admin]
            [hive-carto.cartography.test-support.universe-fixture :as fx]
            [hive-weave.gate :as gate]
            [hive-carto.cartography.scan.parallel :as parallel]
            [hive-carto.cartography.scan.snippet-fanout :as snippet-fanout]
            [hive-carto.cartography.scan.adapters :as adapters]
            [hive-carto.cartography.scope :as carto-scope]))

(use-fixtures :each (fn [t] (scope-prep/reset-for-test!) (scope-roots/reset-for-test!) (t)))

(def ^:private pid "cutoff-fixture")

(defn- source [n] (apply str "(ns cut.fixture)\n\n"
                         (for [i (range n)] (str "(defn f" i " [x] " (if (pos? i) (str "(f" (dec i) " x)") "x") ")\n\n"))))

(defn- temp-dir []
  (str (java.nio.file.Files/createTempDirectory "cwf2-cutoff-" (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- recorder [] (atom {:kondo 0 :edges 0 :embeds 0 :deps 0 :grammars 0 :sync 0}))

(defn- ports-for [rec dir checkpoint]
  (cond->
   {:scope-resolver-fn (fn [_] {:project-id pid :project-dir dir})
    :lsp-data-fn (fn [{:keys [files]}]
                   (swap! rec update :kondo inc)
                   {:var-defs (vec (for [f files i (range 30)]
                                     {:ns 'cut.fixture :name (symbol (str "f" i)) :file (str "file://" f)}))
                    :call-graph []})
    :remap-fn (fn [_ _ _] identity)
    :call-site-usages-fn (constantly [])
    :outline-provider (reify ports/IOutlineProvider
                        (-outline [_ _] {:forms []}))
    :embed-fn (fn [entries _] (swap! rec update :embeds + (count entries))
                (into {} (map (fn [[k _]] [k (str k)])) entries))
    :edge-writer-fn (fn [edges _] (swap! rec update :edges inc)
                      {:committed (count edges) :requested (count edges)})
    :transactor-present-fn (constantly true)
    :snippet-resolver-fn (fn [_ _] {})
    :file-probe (reify ports/IFileProbe
                  (-exists? [_ p] (.exists (java.io.File. (str p))))
                  (-project-has-clj-sources? [_ _] true)
                  (-list-source-files [_ _ _] [])
                  (-list-edn-files [_ _] []))
    :source-path-sync (reify ports/ISourcePathSync
                        (-sync-source-paths! [_ _ _] (swap! rec update :sync inc) {}))
    :dependency-entries-fn (fn [_] (swap! rec update :deps inc) {})
    :register-grammars-fn (fn [_] (swap! rec update :grammars inc) nil)
    :reconcile-fn (constantly 0)}
    checkpoint (assoc :projection-checkpoint checkpoint)))

(defn- pass! [rec dir checkpoint file]
  (scan/scan-files! {:scope pid :files [file] :ports (ports-for rec dir checkpoint)}))

(deftest cutoff-is-pure
  (is (cutoff/cutoff? {"a" "h"} {"a" {:sha "h" :stamp 1}} 1))
  (is (not (cutoff/cutoff? {"a" "h"} {"a" {:sha "g" :stamp 1}} 1)))
  (is (not (cutoff/cutoff? {"a" "h"} {"a" {:sha "h" :stamp 1}} 2))
      "the same bytes under another stamp (config, code, grammars) project again")
  (is (not (cutoff/cutoff? {"a" nil} {"a" nil} 1)) "an unreadable file never cuts off")
  (is (not (cutoff/cutoff? {} {} 1)) "no files, no cutoff"))

(deftest an-unchanged-file-runs-no-kondo-and-no-edge-transact
  (let [dir (temp-dir) file (str dir "/fixture.clj") cp (cutoff/memory-checkpoint) rec (recorder)]
    (spit file (source 30))
    (let [first-pass (pass! rec dir cp file)]
      (is (= #{file} (:certified-files first-pass)) "the first pass projects and certifies")
      (is (= 1 (:kondo @rec))))
    (let [before @rec
          again (pass! rec dir cp file)]
      (is (= :unchanged (:skipped again)))
      (is (= #{file} (:certified-files again)) "a skipped pass still certifies, so the commit settles")
      (is (= (:kondo before) (:kondo @rec)) "no kondo run")
      (is (= (:edges before) (:edges @rec)) "no edge transact")
      (is (= (:embeds before) (:embeds @rec)) "no embed"))))

(deftest a-real-change-still-projects
  (let [dir (temp-dir) file (str dir "/fixture.clj") cp (cutoff/memory-checkpoint) rec (recorder)]
    (spit file (source 30))
    (pass! rec dir cp file)
    (spit file (str ";; header\n" (source 30)))
    (let [r (pass! rec dir cp file)]
      (is (nil? (:skipped r)))
      (is (= 2 (:kondo @rec)) "the changed bytes are analysed")
      (is (= #{file} (:certified-files r))))
    (testing "and the new bytes become the checkpoint"
      (is (= :unchanged (:skipped (pass! rec dir cp file)))))))

(deftest no-checkpoint-port-means-no-cutoff
  (let [dir (temp-dir) file (str dir "/fixture.clj") rec (recorder)]
    (spit file (source 3))
    (pass! rec dir nil file)
    (pass! rec dir nil file)
    (is (= 2 (:kondo @rec)))))

(deftest force-reprojects-unchanged-bytes
  (let [dir (temp-dir) file (str dir "/fixture.clj") cp (cutoff/memory-checkpoint) rec (recorder)]
    (spit file (source 3))
    (pass! rec dir cp file)
    (let [forced (scan/scan-files! {:scope pid :files [file] :force? true
                                    :ports (ports-for rec dir cp)})]
      (is (nil? (:skipped forced)) "the repair path is never cut off")
      (is (= 2 (:kondo @rec)) "the unchanged file was analysed again")
      (is (= #{file} (:certified-files forced))))))

(deftest a-config-change-reprojects-unchanged-bytes
  (let [dir (temp-dir) file (str dir "/fixture.clj") cp (cutoff/memory-checkpoint) rec (recorder)]
    (spit (str dir "/deps.edn") "{:paths [\"src\"]}")
    (spit file (source 3))
    (pass! rec dir cp file)
    (is (= :unchanged (:skipped (pass! rec dir cp file))) "same bytes, same config: cut off")
    (spit (str dir "/deps.edn") "{:paths [\"src\"] :deps {new/macro-lib {:mvn/version \"1\"}}}")
    (let [r (pass! rec dir cp file)]
      (is (nil? (:skipped r)) "a deps.edn change makes the unchanged bytes project again")
      (is (= 2 (:kondo @rec)))
      (is (= 2 (:grammars @rec)) "and the HIGH prep (grammars) ran again"))))

(deftest a-new-kg-store-reprojects-everything
  (testing "the checkpoint shares the KG store's lifetime: a reset, restore or
            reopen of the store (a new identity) vouches for nothing"
    (let [dir (temp-dir) file (str dir "/fixture.clj") rec (recorder)
          store (atom (Object.))
          cp (cutoff/lifetime-checkpoint #(System/identityHashCode @store))]
      (spit file (source 3))
      (pass! rec dir cp file)
      (is (= :unchanged (:skipped (pass! rec dir cp file))))
      (reset! store (Object.))
      (is (nil? (:skipped (pass! rec dir cp file))) "reprojected into the new store")
      (is (= 2 (:kondo @rec)))
      (is (= :unchanged (:skipped (pass! rec dir cp file))) "and checkpointed there")))
  (testing "no store, no cutoff"
    (let [dir (temp-dir) file (str dir "/fixture.clj") rec (recorder)
          cp (cutoff/lifetime-checkpoint (constantly nil))]
      (spit file (source 3))
      (pass! rec dir cp file)
      (pass! rec dir cp file)
      (is (= 2 (:kondo @rec))))))

(deftest a-grammar-registry-change-reprojects-and-reregisters
  (let [dir (temp-dir) file (str dir "/fixture.clj") cp (cutoff/memory-checkpoint) rec (recorder)
        head 'cwf2.fixture/defthing
        ledger @#'macro-semantics/installed]
    (try
      (spit file (source 3))
      (pass! rec dir cp file)
      (is (= :unchanged (:skipped (pass! rec dir cp file))))
      (is (= 1 (:grammars @rec)))
      (testing "carto's grammar ledger changes (an install, a reload of its ns)"
        (swap! ledger assoc head :project)
        (is (nil? (:skipped (pass! rec dir cp file))) "the unchanged file reprojects")
        (is (= 2 (:grammars @rec)) "and the registration prep runs again")
        (is (= :unchanged (:skipped (pass! rec dir cp file))) "then it settles"))
      (testing "the ledger is reset under the cache"
        (swap! ledger dissoc head)
        (is (nil? (:skipped (pass! rec dir cp file))))
        (is (= 3 (:grammars @rec))))
      (finally (swap! ledger dissoc head)))))

(deftest purge-then-rescan-reprojects
  (fx/with-universe-fixture
    (fn []
      (let [{scope :pid} fx/*fx*
            dir  (temp-dir) file (str dir "/fixture.clj") rec (recorder)
            cp   cutoff/default-checkpoint
            pass #(scan/scan-files! {:scope scope :files [file]
                                     :ports (assoc (ports-for rec dir cp) :scope-resolver-fn
                                                   (fn [_] {:project-id scope :project-dir dir}))})]
        (spit file (source 3))
        (testing "purge-scope! drops the production checkpoints of the scope it
                  empties, so the rescan of an unchanged file projects in full"
          (pass)
          (is (= :unchanged (:skipped (pass))) "the live store vouches for the projection")
          (purge/purge-scope! scope :i-mean-it true)
          (is (nil? (:skipped (pass))) "after the purge the unchanged file reprojects")
          (is (= 2 (:kondo @rec))))
        (testing "reset-scope drops them too"
          (is (= :unchanged (:skipped (pass))))
          (admin/handle-reset-scope {:scope scope})
          (is (nil? (:skipped (pass))))
          (is (= 3 (:kondo @rec))))
        (cutoff/forget-project! scope)))))

(deftest project-prep-runs-once-until-the-config-changes
  (let [dir (temp-dir) file (str dir "/fixture.clj") rec (recorder)
        ports (ports-for rec dir nil)
        pass! (fn [& _] (scan/scan-files! {:scope pid :files [file] :ports ports}))]
    (spit (str dir "/deps.edn") "{:paths [\"src\"]}")
    (spit file (source 3))
    (dotimes [i 10]
      (spit file (str ";; rev " i "\n" (source 3)))
      (pass!))
    (is (= 10 (:kondo @rec)) "every source revision is analysed")
    (is (= 1 (:deps @rec) (:grammars @rec) (:sync @rec)) "HIGH prep ran once across 10 passes")
    (spit (str dir "/deps.edn") "{:paths [\"src\" \"dev\"] :aliases {}}")
    (pass!)
    (is (= 2 (:deps @rec) (:grammars @rec) (:sync @rec)) "a config change revalidates it")))

(deftest prep-cache-follows-the-store-it-fills
  (let [dir (temp-dir) runs (atom 0) f #(swap! runs inc)]
    (testing "a token change (registry generation, sidecar dump) redoes the prep"
      (scope-prep/once! :t dir [:p 1] f)
      (scope-prep/once! :t dir [:p 1] f)
      (is (= 1 @runs))
      (scope-prep/once! :t dir [:p 2] f)
      (is (= 2 @runs)))
    (testing "forget-dir! (a full scan, a purge) drops the dir's answers"
      (scope-prep/forget-dir! dir)
      (scope-prep/once! :t dir [:p 2] f)
      (is (= 3 @runs)))
    (testing "a provider unequal across calls cannot grow the cache without bound"
      (dotimes [_ 600] (scope-prep/once! :t dir (fn []) (constantly 0)))
      (is (<= (count @@#'scope-prep/cache) 256))))
  (testing "the production providers are equal across calls, so the cache hits"
    (is (= (@#'scan/default-seams) (@#'scan/default-seams)))
    (is (= (adapters/resolve-source-path-sync) (adapters/resolve-source-path-sync)))
    (is (= (macro-semantics/generation) (macro-semantics/generation)))))

(deftest a-kg-pass-never-walks-the-project-tree
  (let [scans (atom 0)
        ensure! (fn [& _] (swap! scans inc) {:ok :rescanned})]
    (testing "outside a pass the declared repair runs"
      (config/scope->project-dir "cwf2-unknown-pid" {:ensure-tree! ensure!})
      (is (= 1 @scans)))
    (testing "inside a pass it is declined, counted, and resolution falls back"
      (binding [scope-roots/*tree-repair?* false]
        (is (string? (config/scope->project-dir "cwf2-unknown-pid" {:ensure-tree! ensure!})))
        (is (= :project-tree/repair-deferred
               (:error (scope-expand/ensure-project-tree-fresh! "/tmp" (constantly false) "k")))))
      (is (= 1 @scans) "no rescan ran")
      (is (= 2 (scope-roots/misses))))
    (testing "a seeded root answers before any tree lookup"
      (let [dir (temp-dir)]
        (scope-roots/seed! "cwf2-seeded" dir)
        (is (= dir (config/scope->project-dir "cwf2-seeded" {:ensure-tree! ensure!})))
        (spit (str dir "/.hive-project.edn") "{:project-id \"cwf2-seeded\"}")
        (is (nil? (scope-roots/known-dir "cwf2-seeded")) "a config change drops the seed")))))

(deftest a-seed-from-a-duplicate-id-clone-never-reroutes-the-pwd-project
  (let [cwd     (System/getProperty "user.dir")
        cwd-pid (carto-scope/ancestor-project-id cwd)
        cwd-dir (carto-scope/ancestor-project-dir cwd)
        clone-b (temp-dir)]
    (is (some? cwd-pid) "the test JVM runs inside a project (A)")
    (scope-roots/seed! cwd-pid clone-b)
    (is (= clone-b (scope-roots/known-dir cwd-pid)) "clone B of the same id was seeded last")
    (is (= cwd-dir (config/scope->project-dir cwd-pid {}))
        "pwd-in-A still resolves to A: the seed never outranks the pwd project")
    (testing "nor the tree lookup"
      (let [other (temp-dir)]
        (is (= other (config/scope->project-dir
                      "cwf2-dup-id" {:project-by-id (constantly {:project/path other})})))
        (scope-roots/seed! "cwf2-dup-id" clone-b)
        (is (= other (config/scope->project-dir
                      "cwf2-dup-id" {:project-by-id (constantly {:project/path other})})))))
    (testing "but inside a KG pass it answers where the tree walk would have run"
      (binding [scope-roots/*tree-repair?* false]
        (is (= clone-b (config/scope->project-dir "cwf2-dup-id" {:ensure-tree! (fn [& _] (throw (ex-info "walked" {})))})))))))

(deftest each-pass-counts-only-its-own-misses
  (let [start (java.util.concurrent.CountDownLatch. 1)
        run   (fn [n]
                (future
                  (scope-roots/in-kg-pass*
                   (fn [misses]
                     (.await start)
                     (dotimes [_ n] (scope-roots/note-miss!) (Thread/sleep 2))
                     (misses)))))
        a (run 3) b (run 7)]
    (.countDown start)
    (is (= 3 @a) "pass A sees its 3, not B's")
    (is (= 7 @b))))

(deftest the-pass-flags-reach-every-executor-the-pass-uses
  (let [seen (fn [] [scope-roots/*tree-repair?* (some? scope-roots/*pass-misses*)])
        g    (gate/gate {:name "cwf2-test-fanout" :permits 4 :timeout-ms 5000})]
    (scope-roots/in-kg-pass*
     (fn [misses]
       (testing "collect parse pool (scan.parallel, platform threads)"
         (is (every? #{[false true]} (parallel/bounded-pmap 4 (fn [_] (seen)) (range 32)))))
       (testing "snippet-id fan-out (hive-weave bounded-pmap, virtual threads)"
         (is (every? #{[false true]} ((snippet-fanout/gated-fan-out g) (fn [_] (seen)) (range 32)))))
       (testing "kondo chunks (hive-weave bounded-pmap behind the kondo gate)"
         (let [flags (atom [])]
           ((ia/chunked-kondo (fn [_] (swap! flags conj (seen)) {:var-defs []}) 4 1 g)
            {:files (mapv str (range 8))})
           (is (= 8 (count @flags)))
           (is (every? #{[false true]} @flags))))
       (testing "a declined repair on a pool thread is counted for this pass"
         (parallel/bounded-pmap 4 (fn [_] (scope-roots/note-miss!)) (range 20))
         (is (= 20 (misses))))))
    (is (= [true false] (seen)) "and nothing leaks past the pass")))

(deftest scan-scope-resolves-once-per-config-hash
  (let [dir (temp-dir) calls (atom 0)
        resolve (fn [s] (swap! calls inc) {:project-id "p" :project-dir dir :scope s})]
    (dotimes [_ 5] (scope-roots/cached-scan-scope dir resolve))
    (is (= 1 @calls))
    (is (= dir (scope-roots/known-dir "p")))
    (spit (str dir "/deps.edn") "{}")
    (scope-roots/cached-scan-scope dir resolve)
    (is (= 2 @calls))))

(deftest a-20-file-batch-overlaps-its-analysis
  (let [in-flight (atom 0) peak (atom 0) seen (atom [])
        kondo (fn [{:keys [files]}]
                (let [n (swap! in-flight inc)]
                  (swap! peak max n)
                  (Thread/sleep 50)
                  (swap! in-flight dec)
                  (swap! seen into files)
                  {:var-defs (mapv (fn [f] {:ns 'x :name (symbol f)}) files) :call-graph [] :ns-graph []}))
        files (mapv #(str "/f" % ".clj") (range 20))
        r ((ia/chunked-kondo kondo 4 4) {:files files})]
    (is (> @peak 1) "chunks ran concurrently")
    (is (= (set files) (set @seen)) "every file analysed once")
    (is (= 20 (count (:var-defs r))) "results merged")
    (testing "a chunk error is the answer"
      (is (= :boom (:error ((ia/chunked-kondo (fn [{:keys [files]}]
                                                (if (some #{"/f0.clj"} files) {:error :boom} {:var-defs []}))
                                              4 4)
                            {:files files})))))
    (testing "one chunk runs inline"
      (is (= 2 (count (:var-defs ((ia/chunked-kondo kondo 4 4) {:files (subvec files 0 2)}))))))))

(deftest concurrent-passes-share-one-kondo-gate
  (let [g         (gate/gate {:name "cwf2-test-kondo" :permits 2 :timeout-ms 10000})
        in-flight (atom 0) peak (atom 0)
        kondo     (fn [{:keys [files]}]
                    (swap! peak max (swap! in-flight inc))
                    (Thread/sleep 40)
                    (swap! in-flight dec)
                    {:var-defs (mapv (fn [f] {:ns 'x :name (symbol f)}) files) :call-graph [] :ns-graph []})
        files     (mapv #(str "/g" % ".clj") (range 16))
        pass      (ia/chunked-kondo kondo 8 2 g)
        results   (mapv deref (mapv (fn [_] (future (pass {:files files}))) (range 4)))]
    (is (<= @peak 2) "4 passes x 8 chunks never ran more chunks at once than the gate admits")
    (is (> @peak 1) "and the chunks still overlapped")
    (is (every? #(= 16 (count (:var-defs %))) results))
    (testing "one chunk still takes a permit"
      (is (= 1 (count (:var-defs ((ia/chunked-kondo kondo 8 2 g) {:files ["/one.clj"]}))))))
    (testing "the production gate is process-wide and sized from config"
      (is (identical? (ia/default-kondo-gate) (ia/default-kondo-gate)))
      (is (pos? (:permits (ia/default-kondo-gate)))))))
