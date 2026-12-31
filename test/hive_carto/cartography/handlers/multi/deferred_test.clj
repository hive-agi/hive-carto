;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.multi.deferred-test
  "A write batch runs ONE post-write pass at its end, over every file it
   touched, and answers each row from that pass. Real raw-splice handlers
   run behind the batch; the post-write ports are bindings that record what
   they were asked. Nothing is redefined."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-test.isolation :as iso]
            [hive-weave.pool :as pool]
            [hive-weave.safe :as safe]
            [hive-carto.artisan.action-algebra.store :as store]
            [hive-carto.carto-editing.post-write :as post-write]
            [hive-carto.carto-editing.projection-lock :as plock]
            [hive-carto.carto-editing.write-stage :as stage]
            [hive-carto.cartography.handlers.multi-ops :as multi-ops]
            [hive-carto.cartography.handlers.multi.deferred :as deferred]
            [hive-carto.cartography.handlers.multi.fake :as fake]
            [hive-carto.cartography.handlers.multi.pipeline :as pipeline]
            [hive-carto.cartography.handlers.multi.ports :as ports]
            [hive-carto.cartography.handlers.raw-splice :as raw-splice]
            [hive-carto.cartography.test-support.carto-isolation]
            [hive-carto.cartography.test-support.post-write :as pw]
            [hive-carto.carto-editing.post-write-exec :as exec]
            [hive-carto.cartography.handlers.refactor-tx :as rtx]
            [hive-carto.cartography.handlers.text-tx :as text-tx]
            [hive-carto.carto-editing.edit-outcome :as outcome]))

(use-fixtures :each (iso/with-isolations :carto) pw/with-post-write-store)

(defn- scratch-files!
  "N small Clojure files in a fresh directory. -> [abs-path ...]"
  [n]
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                      "carto-batch-"
                      (make-array java.nio.file.attribute.FileAttribute 0)))]
    (vec (for [i (range n)]
           (let [f (io/file dir (str "b" i ".clj"))]
             (spit f (str "(ns batch.b" i ")\n\n(defn f [] " i ")\n"))
             (.getCanonicalPath f))))))

(def ^:private raw-splice-dispatcher
  "Routes raw-splice to the real handler; raw-splice is a write."
  (multi-ops/fn-dispatcher
   {:dispatch  (fn [params] (raw-splice/handle-raw-splice (dissoc params :command)))
    :resolve   #{"raw-splice"}
    :mutating? #{"raw-splice"}}))

(defn- header-ops
  "One header-prepend raw-splice per file."
  [files]
  (mapv (fn [f] {:command "raw-splice" :file f :apply? true
                 :start-line 1 :start-col 1 :end-line 1 :end-col 1
                 :new-text ";; HEADER\n"})
        files))

(defn- run-batch [files]
  (fake/payload (multi-ops/run raw-splice-dispatcher
                               {:scope "batch-test" :ops (header-ops files)})))

(defn- recording-ports
  "Post-write ports that record every call and answer success."
  [calls]
  {#'post-write/*reindex-file!* (fn [{:keys [file] :as e}]
                                  (swap! calls conj [:index file])
                                  (pw/index-stub e))
   #'post-write/*reproject-kg!* (fn [files _scope]
                                  (swap! calls conj [:kg (vec files)])
                                  {:snippets (count files) :edges 0 :errors []})})

(deftest one-pass-covers-every-touched-file
  (let [files (scratch-files! 4)
        calls (atom [])
        res   (with-bindings (recording-ports calls) (run-batch files))]
    (testing "every write landed and journaled"
      (is (= 4 (:ok res)))
      (is (every? #(str/starts-with? (slurp %) ";; HEADER\n") files)))
    (testing "ONE KG pass, over exactly the union of touched files"
      (is (= [[:kg files]] (filter (comp #{:kg} first) @calls))))
    (testing "every touched file was indexed once"
      (is (= (set files) (set (map second (filter (comp #{:index} first) @calls)))))
      (is (= 4 (count (filter (comp #{:index} first) @calls)))))
    (testing "each row carries the batch pass's verdict"
      (is (every? #(true? (get-in % [:result :reindexed?])) (:results res)))
      (is (every? #(true? (get-in % [:result :batch-pass])) (:results res)))
      (is (not-any? #(get-in % [:result :reindex-pending]) (:results res))))
    (testing "the pass settled before the batch answered: no commit is owed"
      (is (empty? (store/commits-owing-reprojection))))))

(deftest the-kg-pass-projects-the-bytes-on-disk-after-the-batch
  ;; The KG port records the hash of every file at the moment it projects it;
  ;; once the batch answered, those must be the files' hashes on disk, and two
  ;; writes to ONE file must both be reflected in its single projection.
  (let [[a b] (scratch-files! 2)
        projected (atom {})
        ops (conj (header-ops [a b])
                  {:command "raw-splice" :file a :apply? true
                   :start-line 1 :start-col 1 :end-line 1 :end-col 1
                   :new-text ";; SECOND\n"})
        res (binding [post-write/*reproject-kg!*
                      (fn [files _scope]
                        (swap! projected merge (plock/disk-hashes files))
                        {:snippets (count files) :edges 0 :errors []})]
              (fake/payload (multi-ops/run raw-splice-dispatcher
                                           {:scope "batch-test" :ops ops})))]
    (is (= 3 (:ok res)))
    (is (str/starts-with? (slurp a) ";; SECOND\n;; HEADER\n"))
    (is (= (plock/disk-hashes [a b]) @projected)
        "every touched file was projected exactly as it stands on disk")
    (is (every? #(true? (get-in % [:result :reindexed?])) (:results res)))
    (is (empty? (store/commits-owing-reprojection)))))

(deftest a-failed-pass-degrades-rows-and-never-un-lands-writes
  (let [files (scratch-files! 2)
        res   (binding [post-write/*reproject-kg!* (fn [_ _] {:errors ["lsp down"]})]
                (run-batch files))]
    (is (= 2 (:ok res)) "a landed, journaled write is ok whatever its index did")
    (is (every? #(str/starts-with? (slurp %) ";; HEADER\n") files))
    (doseq [row (:results res)]
      (is (false? (get-in row [:result :reindexed?])))
      (is (str/includes? (get-in row [:result :reindex-error]) "lsp down"))
      (is (str/includes? (get-in row [:result :next]) "carto sync")))
    (is (= 2 (count (store/commits-owing-reprojection))) "both commits stay owed")))

(deftest a-read-only-batch-runs-without-a-batch-pass
  (let [log    (atom [])
        stages (atom [])
        res    (binding [stage/*record!* (fn [[_ s] _ _] (swap! stages conj s))]
                 (fake/payload (multi-ops/run (fake/dispatcher log) {:ops ["patterns-list"]})))]
    (is (= 1 (:ok res)))
    (is (not-any? #{:batch-pass} @stages) "nothing was deferred, so nothing is flushed")
    (is (not-any? #(get-in % [:result :batch-pass]) (:results res)))))

(deftest a-read-after-writes-sees-them-settled
  ;; Writes then a read of another command: the deferred pass is flushed
  ;; BEFORE the read is dispatched, so the read answers from the new index.
  (let [files (scratch-files! 2)
        calls (atom [])
        seen  (atom nil)
        disp  (multi-ops/fn-dispatcher
               {:dispatch  (fn [{:keys [command] :as params}]
                             (if (= "read-probe" command)
                               (do (reset! seen (vec @calls))
                                   {:type "text" :text "{\"read\":true}"})
                               (raw-splice/handle-raw-splice (dissoc params :command))))
                :resolve   #{"raw-splice" "read-probe"}
                :mutating? #{"raw-splice"}})
        res   (with-bindings (recording-ports calls)
                (fake/payload (multi-ops/run disp {:scope "batch-test"
                                                   :ops (conj (header-ops files) "read-probe")})))]
    (is (= 3 (:ok res)))
    (is (= [[:kg files]] (filter (comp #{:kg} first) @seen))
        "the one KG pass over both writes ran before the read was dispatched")
    (is (every? #(true? (get-in % [:result :reindexed?])) (take 2 (:results res))))))

(deftest the-execute-seam-restores-per-op-passes
  (let [files (scratch-files! 2)
        calls (atom [])
        res   (with-bindings (assoc (recording-ports calls)
                                    #'pipeline/*execute* ports/execute)
                (let [res (run-batch files)] (pw/await-passes!) res))]
    (is (= 2 (:ok res)))
    (is (= 2 (count (filter (comp #{:kg} first) @calls))) "one KG pass per write")
    (is (not-any? #(get-in % [:result :batch-pass]) (:results res)))))

(deftest a-row-with-no-outcome-for-its-file-is-never-indexed
  (let [row {:i 0 :command "raw-splice" :ok? true
             :result {:ok? true :applied? true :reindexed? false :file "/tmp/x.clj"
                      :reindex-pending true :reindex-reason post-write/deferred-reason}}
        settled (deferred/settle-row {} row)]
    (is (false? (get-in settled [:result :reindexed?])))
    (is (= "the batch pass did not report this file"
           (get-in settled [:result :reindex-error])))))

(deftest write-stages-are-recorded-through-the-metrics-port
  (let [files (scratch-files! 2)
        rows  (atom [])]
    (binding [stage/*record!* (fn [k _nanos outcome] (swap! rows conj [k outcome]))]
      (run-batch files))
    (let [seen (set (map (comp second first) @rows))]
      (is (every? seen [:dispatch :decode :lock :snapshot :write :journal :verdict
                        :reindex :kg-pass :batch-pass]))
      (is (every? (comp #{:carto/write-stage} ffirst) @rows))
      (is (every? stage/stages seen) "the stage set is closed")
      (is (not (contains? stage/stages :settle))
          "no :settle write stage by design: the settle is the KG stage :settle-record")
      (is (not (contains? seen :settle))))))

(defn- receipt [file] {:file file :scope "batch-test" :commit-id nil})

(defn- kg-calls [calls] (filterv (comp #{:kg} first) @calls))
(defn- index-calls [calls] (filterv (comp #{:index} first) @calls))

(deftest a-file-written-twice-in-one-batch-is-passed-exactly-once
  (let [[a b] (scratch-files! 2)
        calls (atom [])
        ops   (conj (header-ops [a b a]) (first (header-ops [b])))
        res   (with-bindings (recording-ports calls)
                (fake/payload (multi-ops/run raw-splice-dispatcher
                                             {:scope "batch-test" :ops ops})))]
    (is (= 4 (:ok res)))
    (is (= [[:kg [a b]]] (kg-calls calls)) "one KG pass, each file named once")
    (is (= {a 1 b 1} (frequencies (map second (index-calls calls))))
        "each file indexed exactly once")
    (is (every? #(true? (get-in % [:result :reindexed?])) (:results res)))))

(deftest a-pass-past-the-batch-deadline-answers-its-rows-pending-one-by-one
  (let [files   (scratch-files! 3)
        release (promise)
        t0      (System/currentTimeMillis)
        res     (binding [deferred/*batch-ms*         1500
                          post-write/*reproject-kg!*  (fn [fs _] @release
                                                        {:snippets (count fs) :edges 0 :errors []})]
                  (run-batch files))
        took    (- (System/currentTimeMillis) t0)]
    (deliver release true)
    (pw/await-passes!)
    (is (< took 1500) "the flush is bounded by the batch's remaining time")
    (is (= 3 (:ok res) (count (:results res))) "every row is answered; none dropped")
    (doseq [row (:results res)]
      (is (true? (get-in row [:result :applied?])))
      (is (true? (get-in row [:result :reindex-pending])))
      (is (str/includes? (get-in row [:result :reindex-reason]) "batch reindex deadline")))))

(deftest held-passes-never-degrade-the-batch-rows
  ;; The former 2-thread, 16-slot executor rejected the 19th pass. Test
  ;; executor capacity, not contention for the index gate or projection locks.
  (let [files (scratch-files! 2)
        batch-stripes (set (map vector (plock/stripe-plan files)))
        held-files (->> (range (* 2 plock/stripe-count))
                        (map #(str (first files) "-held-" %))
                        (group-by #(plock/stripe-plan [%]))
                        (remove (comp batch-stripes key))
                        (map (comp first val))
                        (take 18)
                        set)
        not-entered (atom held-files)
        all-entered (promise)
        release (promise)]
    (is (= 18 (count held-files)))
    (binding [exec/*gates* (exec/make-gates {:kg-permits 1 :journal-permits 1
                                           :index-permits 32 :gate-timeout-ms 20000})
              post-write/*reindex-file!* (fn [{:keys [file] :as e}]
                                           (when (held-files file)
                                             (when (empty? (swap! not-entered disj file))
                                               (deliver all-entered true))
                                             @release)
                                           (pw/index-stub e))]
      (try
        ;; Submit without waiting for each intentionally blocked pass. Its
        ;; caller timing out is not evidence that it reached the index leg.
        (binding [post-write/*reindex-timeout-ms* 1]
          (doseq [file held-files]
            (post-write/await-pass! (receipt file))))
        ;; The timeout is only a watchdog for regressions that prevent entry.
        (when (is (true? (deref all-entered 30000 nil)) "all 18 entered their index leg")
          ;; The batch joins its own pass before projecting the rows;
          ;; none of the held passes is released until after those assertions.
          (let [res (run-batch files)]
            (is (= 2 (:ok res) (count (:results res))))
            (is (every? #(str/starts-with? (slurp %) ";; HEADER\n") files))
            (doseq [row (:results res)]
              (is (true? (get-in row [:result :reindexed?])) (pr-str row))
              (is (nil? (get-in row [:result :reindex-error]))))
            (is (empty? (store/commits-owing-reprojection)) "both commits settled")))
        (finally
          (deliver release true)
          ;; Join the actual tasks before the fixture tears down its store.
          (doseq [task @post-write/*post-write-tasks*] @task))))))

(deftest a-throw-from-the-batch-body-still-flushes-what-it-deferred
  (let [[a] (scratch-files! 1)
        calls (atom [])]
    (with-bindings (recording-ports calls)
      (is (thrown-with-msg? AssertionError #"body broke"
            (post-write/with-deferred-passes
              (fn [_flush!]
                (is (= post-write/deferred-outcome (post-write/await-pass! (receipt a))))
                (throw (AssertionError. "body broke")))))))
    (is (= [[:kg [a]]] (kg-calls calls)) "the deferred pass ran on the way out")))

(deftest a-defer-after-the-batch-closed-runs-its-own-pass
  (let [[a b] (scratch-files! 2)
        calls (atom [])]
    (with-bindings (recording-ports calls)
      (let [{batch :value} (post-write/with-deferred-passes
                             (fn [_] (post-write/await-pass! (receipt a)) post-write/*batch*))]
        (is (false? (post-write/batch-open? batch)))
        (let [late (binding [post-write/*batch* batch]
                     (post-write/await-pass! (receipt b)))]
          (is (= :indexed (:reindex late)) "run inline, not dropped into the closed batch")
          (pw/await-passes!)
          (is (= [[:kg [a]] [:kg [b]]] (kg-calls calls))))))))

(deftest a-nested-batch-joins-the-outer-one
  (let [[a b] (scratch-files! 2)
        calls (atom [])]
    (with-bindings (recording-ports calls)
      (let [{:keys [outcomes]}
            (post-write/with-deferred-passes
              (fn [_]
                (post-write/await-pass! (receipt a))
                (post-write/with-deferred-passes
                  (fn [_] (post-write/await-pass! (receipt b))))
                (is (empty? (kg-calls calls)) "the inner exit flushes nothing")))]
        (is (= [[:kg [a b]]] (kg-calls calls)) "one pass, at the outer exit")
        (is (= #{a b} (set (keys outcomes))))
        (is (every? #(= :indexed (:reindex %)) (vals outcomes)))))))

(def ^:private hop-pool
  (pool/make-pool {:name "deferred-test-hop" :size 2 :queue-capacity 8 :rejection :abort}))

(deftest a-deferral-crosses-the-dispatch-thread-hop
  ;; Production dispatch runs each op on the carto handler executor through
  ;; safe-future-call; the batch binding must reach that thread.
  (let [files (scratch-files! 3)
        calls (atom [])
        disp  (multi-ops/fn-dispatcher
               {:dispatch  (fn [params]
                             (:ok (safe/safe-future-call
                                   {:timeout-ms 10000 :pool hop-pool}
                                   #(raw-splice/handle-raw-splice (dissoc params :command)))))
                :resolve   #{"raw-splice"}
                :mutating? #{"raw-splice"}})
        res   (with-bindings (recording-ports calls)
                (fake/payload (multi-ops/run disp {:scope "batch-test" :ops (header-ops files)})))]
    (is (= 3 (:ok res)))
    (is (= [[:kg files]] (kg-calls calls)))
    (is (every? #(true? (get-in % [:result :batch-pass])) (:results res)))))

(deftest a-failed-leg-is-timed-as-an-error
  (let [[a] (scratch-files! 1)
        rows (atom [])]
    (binding [stage/*record!*            (fn [[_ s] _ o] (swap! rows conj [s o]))
              post-write/*reproject-kg!* (fn [_ _] (throw (ex-info "kg down" {})))
              post-write/*reindex-file!* (fn [_] (throw (ex-info "index down" {})))]
      (post-write/with-deferred-passes
        (fn [_] (post-write/await-pass! (receipt a)))))
    (let [by (into {} @rows)]
      (is (= :error (by :kg-pass)))
      (is (= :error (by :reindex)))
      (is (= :error (by :batch-pass))))))

(defn- stage-outcomes
  "Run F with the stage sink recording, -> [[stage outcome] ...]."
  [f]
  (let [rows (atom [])]
    (binding [stage/*record!* (fn [[_ s] _ o] (swap! rows conj [s o]))]
      (f))
    @rows))

(deftest a-leg-that-fails-without-throwing-is-timed-as-an-error
  ;; How the production ports fail: an index answer of :ok? false and a KG
  ;; report carrying :errors, both returned, neither thrown.
  (let [[a b] (scratch-files! 2)
        failing {#'post-write/*reindex-file!* (fn [_] {:ok? false :error "store offline"})
                 #'post-write/*reproject-kg!* (fn [_ _] {:snippets 0 :errors ["lsp down"]})}]
    (testing "batched pass"
      (let [by (into {} (stage-outcomes
                         #(with-bindings failing
                            (post-write/with-deferred-passes
                              (fn [_] (post-write/await-pass! (receipt a)))))))]
        (is (= {:reindex :error :kg-pass :error :batch-pass :error}
               (select-keys by [:reindex :kg-pass :batch-pass])))))
    (testing "single-file pass"
      (let [by (into {} (stage-outcomes
                         #(with-bindings failing
                            (post-write/await-pass! (receipt b))
                            (pw/await-passes!))))]
        (is (= {:reindex :error :kg-pass :error :post-write :error}
               (select-keys by [:reindex :kg-pass :post-write])))))
    (testing "succeeding legs are still :ok"
      (let [by (into {} (stage-outcomes
                         #(post-write/with-deferred-passes
                            (fn [_] (post-write/await-pass! (receipt a))))))]
        (is (= {:reindex :ok :kg-pass :ok :batch-pass :ok}
               (select-keys by [:reindex :kg-pass :batch-pass])))))))

(deftest the-batch-deadline-follows-the-params-timeout
  ;; No *batch-ms* binding: the bound comes from the batch's own :timeout-ms.
  (let [files    (scratch-files! 2)
        release  (promise)
        deadline (atom nil)
        t0       (System/currentTimeMillis)
        res      (binding [post-write/*reproject-kg!*
                           (fn [fs _]
                             (reset! deadline post-write/*batch-deadline-ms*)
                             @release
                             {:snippets (count fs) :edges 0 :errors []})]
                   (fake/payload (multi-ops/run raw-splice-dispatcher
                                                {:scope "batch-test" :timeout-ms 1500
                                                 :ops (header-ops files)})))
        took     (- (System/currentTimeMillis) t0)]
    (deliver release true)
    (pw/await-passes!)
    (is (<= t0 (- @deadline 1500) (+ t0 took)) "deadline = batch start + :timeout-ms")
    (is (< took 1500) "the flush stopped one second short of it")
    (is (every? #(true? (get-in % [:result :reindex-pending])) (:results res)))
    (testing "the unit grammar"
      (is (= 2500 (deferred/batch-ms {:timeout-ms "2500"})))
      (is (= 3000 (deferred/batch-ms {:timeout 3})))
      (is (= deferred/default-batch-ms (deferred/batch-ms {})))
      (is (nil? (deferred/batch-ms {:timeout-ms 0}))))))

(deftest an-inner-flush-reports-to-the-outer-batch
  (let [[a b] (scratch-files! 2)
        calls (atom [])]
    (with-bindings (recording-ports calls)
      (let [{:keys [outcomes]}
            (post-write/with-deferred-passes
              (fn [_]
                (post-write/with-deferred-passes
                  (fn [inner-flush!]
                    (post-write/await-pass! (receipt a))
                    (inner-flush!)))
                (post-write/await-pass! (receipt b))))]
        (is (= [[:kg [a]] [:kg [b]]] (kg-calls calls)))
        (is (= {a :indexed b :indexed} (update-vals outcomes :reindex))
            "the file the inner flush passed is reported by the outer batch")))))

(def ^:private mixed-dispatcher
  "Routes raw-splice and refactor-tx to their real handlers; both write."
  (multi-ops/fn-dispatcher
   {:dispatch  (fn [{:keys [command] :as params}]
                 (case command
                   "raw-splice"  (raw-splice/handle-raw-splice (dissoc params :command))
                   "refactor-tx" (rtx/handle-refactor-tx (dissoc params :command))))
    :resolve   #{"raw-splice" "refactor-tx"}
    :mutating? #{"raw-splice" "refactor-tx"}}))

(defn- text-tx-op
  "A refactor-tx of one header-prepend raw-splice per file of FILES."
  [files]
  {:command "refactor-tx"
   :ops (mapv (fn [f] {:op :raw-splice :file f :start-line 1 :start-col 1
                       :end-line 1 :end-col 1 :new-text ";; TX\n"})
              files)})

(deftest a-text-refactor-tx-joins-the-batch-pass
  ;; raw-splice ops and a refactor-tx of text ops in one multi: the tx's
  ;; commit joins the batch through `post-write/defer-files!`, so ONE KG
  ;; pass covers the union of every file the batch touched.
  (let [[a b c d] (scratch-files! 4)
        calls (atom [])
        ops   (into (header-ops [a b]) [(text-tx-op [c d]) (first (header-ops [c]))])
        res   (with-bindings (recording-ports calls)
                (fake/payload (multi-ops/run mixed-dispatcher {:scope "batch-test" :ops ops})))]
    (is (= 4 (:ok res)) (pr-str res))
    (is (str/starts-with? (slurp c) ";; HEADER\n;; TX\n"))
    (is (= 1 (count (kg-calls calls))) "ONE KG pass for the whole batch")
    (is (= #{a b c d} (set (second (first (kg-calls calls))))) "over the union of the files")
    (is (= {a 1 b 1 c 1 d 1} (frequencies (map second (index-calls calls))))
        "each file indexed once")
    (let [tx-row (nth (:results res) 2)]
      (is (true? (get-in tx-row [:result :batch-pass])))
      (is (= "indexed" (name (get-in tx-row [:result :index :reindex]))) (pr-str tx-row)))
    (is (every? #(true? (get-in % [:result :reindexed?])) (map (:results res) [0 1 3])))
    (is (empty? (store/commits-owing-reprojection)) "every commit settled, the tx's too")))

(deftest defer-files-after-the-batch-closed-runs-inline
  (let [[a b] (scratch-files! 2)
        inline (atom [])
        run    (fn [r] (swap! inline conj r) {:reindex :indexed})
        {batch :value outcomes :outcomes}
        (with-bindings (recording-ports (atom []))
          (post-write/with-deferred-passes
            (fn [_]
              (is (= post-write/deferred-outcome
                     (post-write/defer-files! {:files [a] :scope "batch-test"} run))
                  "an open batch takes the files")
              post-write/*batch*)))]
    (is (empty? @inline) "nothing ran inline while the batch was open")
    (is (= :indexed (:reindex (get outcomes a))) "the batch's pass covered it")
    (testing "a closed batch takes nothing: the pass runs inline"
      (let [late (binding [post-write/*batch* batch]
                   (post-write/defer-files! {:files [b] :scope "batch-test"} run))]
        (is (= {:reindex :indexed} late))
        (is (= [[b]] (map :files @inline)))))
    (testing "no batch at all: inline"
      (post-write/defer-files! {:files [a] :scope "batch-test"} run)
      (is (= 2 (count @inline))))))

(defn- breaking-ports
  "Recording ports whose index leg throws an Error for scope \"sb\"."
  [calls]
  (assoc (recording-ports calls)
         #'post-write/*reindex-file!*
         (fn [{:keys [file scope] :as e}]
           (swap! calls conj [:index file])
           (when (= "sb" scope) (throw (AssertionError. "scope sb broke")))
           (pw/index-stub e))))

(deftest a-throw-in-one-scope-keeps-the-other-scopes-settled-outcomes
  ;; One batch over two scopes. Scope "sb" comes FIRST and its index leg
  ;; throws an Error; scope "sa", after it, still runs, settles cleanly and
  ;; keeps its :indexed outcome, in the answer and in `recent-settled`.
  (let [[a1 a2 b1] (scratch-files! 3)
        calls (atom [])
        {:keys [outcomes]}
        (with-bindings (breaking-ports calls)
          (post-write/with-deferred-passes
            (fn [_]
              (doseq [r [{:file b1 :scope "sb"} {:file a1 :scope "sa"} {:file a2 :scope "sa"}]]
                (post-write/await-pass! (assoc r :commit-id nil))))))]
    (testing "both scopes were passed in the one batch, the thrower first"
      (is (= [:index b1] (first @calls)) "scope sb ran first")
      (is (= #{a1 a2} (set (second (first (kg-calls calls))))) "scope sa still ran, one KG pass"))
    (testing "the scope that settled keeps its own outcome"
      (is (= :indexed (:reindex (get outcomes a1))) (pr-str outcomes))
      (is (= :indexed (:reindex (get outcomes a2))))
      (doseq [f [a1 a2]]
        (is (= [:indexed] (map (comp :reindex :outcome)
                               (filter #(= f (:file %)) (post-write/recent-settled))))
            "settled once, never relabelled")))
    (testing "only the scope that threw answers :error"
      (is (= :error (:reindex (get outcomes b1))))
      (is (str/includes? (:reason (get outcomes b1)) "scope sb broke")))))

(deftest a-journal-timeout-in-the-catch-path-never-aborts-later-scopes
  ;; Scope "sb" (first) throws; settling its commit in the catch path needs
  ;; the :journal gate, which has no permit and times out. That second throw
  ;; must not escape the scope: scope "sa" still runs and answers :indexed.
  (let [[a1 b1] (scratch-files! 2)
        calls (atom [])
        {:keys [outcomes]}
        (with-bindings (breaking-ports calls)
          (binding [exec/*gates* (exec/make-gates {:kg-permits 1 :journal-permits 0
                                                   :index-permits 4 :gate-timeout-ms 50})]
            (post-write/with-deferred-passes
              (fn [_]
                (post-write/await-pass! {:file b1 :scope "sb" :commit-id "no-such-commit"})
                (post-write/await-pass! {:file a1 :scope "sa" :commit-id nil})))))]
    (is (= :indexed (:reindex (get outcomes a1))) (pr-str outcomes))
    (is (= [[:kg [a1]]] (kg-calls calls)) "the scope after the double throw ran")
    (is (= :error (:reindex (get outcomes b1))))))

(deftest a-structural-tx-after-a-text-tx-sees-its-pass
  ;; [text refactor-tx on F, structural refactor-tx on F]: the structural
  ;; tx reads the KG (its iso gate), so the text tx's deferred pass must run
  ;; BEFORE it is dispatched, though both are the command "refactor-tx".
  (let [[f]   (scratch-files! 1)
        calls (atom [])
        seen  (atom nil)
        disp  (multi-ops/fn-dispatcher
               {:dispatch  (fn [{:keys [ops] :as params}]
                             (if (every? text-tx/text-op? ops)
                               (rtx/handle-refactor-tx (dissoc params :command))
                               (do (reset! seen (kg-calls calls))
                                   {:type "text" :text "{\"ok?\":true}"})))
                :resolve   #{"refactor-tx"}
                :mutating? #{"refactor-tx"}})
        structural {:command "refactor-tx"
                    :ops [{:op :write-form :qn "batch.b0/f" :new-body "(defn f [] 9)"}]}
        res   (with-bindings (recording-ports calls)
                (fake/payload (multi-ops/run disp {:scope "batch-test"
                                                   :ops [(text-tx-op [f]) structural]})))]
    (is (= 2 (:ok res)) (pr-str res))
    (is (= [[:kg [f]]] @seen)
        "the text tx's KG pass ran before the structural tx was dispatched")))

(deftest a-text-tx-row-past-the-deadline-answers-pending
  ;; The batch pass misses its deadline: every file is :pending. The text
  ;; tx's row must say :pending (its pass still settles), never :error.
  (let [files   (scratch-files! 2)
        release (promise)
        res     (binding [deferred/*batch-ms*        1500
                          post-write/*reproject-kg!* (fn [fs _] @release
                                                       {:snippets (count fs) :edges 0 :errors []})]
                  (fake/payload (multi-ops/run mixed-dispatcher
                                               {:scope "batch-test" :ops [(text-tx-op files)]})))]
    (deliver release true)
    (pw/await-passes!)
    (let [index (get-in (first (:results res)) [:result :index])]
      (is (= "pending" (name (:reindex index))) (pr-str index))
      (is (str/includes? (:reason index) "deadline")))))

(deftest summarize-keeps-pending-apart-from-error
  (is (= :indexed (:reindex (outcome/summarize {"a" {:reindex :indexed}}))))
  (is (= :pending (:reindex (outcome/summarize {"a" {:reindex :indexed}
                                                "b" {:reindex :pending :reason "deadline"}}))))
  (is (= :error (:reindex (outcome/summarize {"a" {:reindex :pending}
                                              "b" {:reindex :error :reason "boom"}})))))
