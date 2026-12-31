;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.upsert-durability-trifecta-test
  "CARTO-SCAN-DURABILITY (stale-index leg 1): a snippet upsert the vector
   store drops must be retried, and one that never lands must not be claimed.

   The store is an in-memory port stub whose `index-fn` answers one id per
   entry positionally and nil for an entry it is told to drop on a given
   attempt. No with-redefs: the dedupe core takes index-fn as a dependency."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.scan.dedupe :as dedupe]
            [hive-carto.cartography.scan.loop :as loop]
            [hive-carto.cartography.scan.result :as result]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.handlers.scan-run :as srun]
            [hive-carto.cartography.scan.adapters :as adapters]
            [hive-carto.cartography.scan.ports :as ports]))

(defn- flaky-index-fn
  "index-fn over `stored` (atom {id entry}) that drops entry qn on its first
   `(get drops qn 0)` attempts. Returns ids positionally, nil when dropped."
  [stored drops]
  (let [tries (atom {})]
    (fn [chunk]
      (mapv (fn [{:keys [id _qname] :as e}]
              (let [n (get (swap! tries update _qname (fnil inc 0)) _qname)]
                (if (<= n (get drops _qname 0))
                  nil
                  (do (swap! stored assoc id e) id))))
            chunk))))

(defn run-scenario
  "Scenario {:qns [qn ...] :drops {qn attempts-dropped}} -> stable summary."
  [{:keys [qns drops]}]
  (let [stored  (atom {})
        emitted (atom [])
        ids     (dedupe/batch-add-memory-entries-core*
                 {:find-existing-fn (constantly nil)
                  :index-fn         (flaky-index-fn stored (or drops {}))
                  :hash-fn          (fn [c] (str "h-" c))
                  :gen-id-fn        (fn [qn pid] (str pid ":" qn))
                  :scope-fn         (fn [tags _] tags)
                  :emit-fn          (fn [t d] (swap! emitted conj [t d]))}
                 (mapv (fn [qn] [qn {:content (str "body-" qn) :tags ["carto"]}]) qns)
                 "p")]
    {:claimed (vec (sort (keys ids)))
     :stored  (vec (sort (map :_qname (vals @stored))))
     :stats   (second (first @emitted))}))

(deftest transient-drop-is-retried
  (let [out (run-scenario {:qns ["a/f" "a/g"] :drops {"a/f" 1}})]
    (is (= ["a/f" "a/g"] (:claimed out)))
    (is (= ["a/f" "a/g"] (:stored out)))
    (is (nil? (:dropped (:stats out))))))

(deftest persistent-drop-is-not-claimed
  (testing "every claimed id is a stored id (read-your-writes)"
    (let [out (run-scenario {:qns ["a/f" "a/g"] :drops {"a/f" 99}})]
      (is (= ["a/g"] (:claimed out)))
      (is (= (:stored out) (:claimed out)))
      (is (= 1 (:dropped (:stats out)))))))

(deftest legacy-index-fn-without-ids-drops-nothing
  (let [ids (dedupe/batch-add-memory-entries-core*
             {:find-existing-fn (constantly nil)
              :index-fn         (constantly nil)
              :hash-fn          nil
              :gen-id-fn        (fn [qn pid] (str pid ":" qn))
              :scope-fn         (fn [tags _] tags)}
             [["a/f" {:content "x" :tags []}]] "p")]
    (is (= {"a/f" "p:a/f"} ids))))

(deftest absent-store-is-no-evidence-but-a-throwing-store-drops-the-chunk
  ;; Regression: in a JVM with no :carto slot registered (test runs, degraded
  ;; envs) every rescan used to count all its forms dropped, withhold every id
  ;; and fail as "0 forms indexed", which broke refactor-tx, speculate apply and
  ;; the merge gate. A missing store is the degraded env, not a dropped upsert.
  (let [chunk   [{:_qname "a/f"} {:_qname "a/g"}]
        absent  (adapters/->VectordbEntryIndexer
                 (fn [_] (throw (ex-info "No memory store registered for the :carto slot"
                                         {:error :carto/store-unavailable :slot :carto}))))
        broken  (adapters/->VectordbEntryIndexer
                 (fn [_] (throw (ex-info "qdrant timeout" {:error :qdrant/timeout}))))]
    (testing "absent store answers nil: no per-entry evidence, nothing dropped"
      (is (nil? (ports/-index-chunk! absent chunk)))
      (is (= [] (dedupe/chunk-dropped chunk (ports/-index-chunk! absent chunk)))))
    (testing "a present store that throws lands nothing: every entry dropped"
      (is (= [nil nil] (ports/-index-chunk! broken chunk)))
      (is (= chunk (dedupe/chunk-dropped chunk (ports/-index-chunk! broken chunk)))))))

(deftest unlanded-forms-mark-the-scope-dirty
  (let [batch {:entries {"a/f" {} "a/g" {}} :errors []
               :parsed-files #{"a.clj"} :qn->file {"a/f" "a.clj" "a/g" "a.clj"}}
        pulls (atom [batch])
        core  (loop/scan-project-core*
               {:pull-batch-fn    (fn [] (let [b (first @pulls)] (swap! pulls rest) b))
                :embed-fn         (fn [_] {"a/g" "id-g"})
                :mem-check-fn     (constantly {:level :ok :snapshot {} :heap-pct 1})
                :collect-call-fn  (constantly [])
                :collect-proto-fn (constantly [])
                :collect-mxo-fn   (constantly [])
                :write-edges-fn   (fn [es] {:committed (count es) :requested (count es)})})
        res   (result/assemble core {:errors [] :warnings []} 0)]
    (is (= 1 (:unlanded core)))
    (is (= #{} (:certified-files core)))
    (is (= 1 (:snippets-unlanded res)))
    (is (true? (:needs-rescan res)))
    (is (= 1 (count (:warnings res))))))

(deftest unlanded-scope-finalizes-done-with-persisted-needs-rescan
  ;; GAP PIN (CARTO-SCAN-DURABILITY): the card asks to gate scan-state=done on
  ;; upsert success. The branch keeps :status :done and carries the dirtiness in
  ;; :needs-rescan, the same convention as a partial edge write. This test pins
  ;; that contract through the REAL finalize-scope!* so a later change to the
  ;; status (e.g. a new :partial) is a deliberate, visible decision: it must
  ;; update this test and every :done reader (status-view DoneView, catchup
  ;; derive-readiness, fanned-out roll-up counts).
  (let [res       (result/assemble {:all-ids {"a/g" "id-g"} :unlanded 1
                                    :edge-count 0}
                                   {:errors [] :warnings []} 0)
        persisted (atom nil)
        emitted   (atom nil)
        finished  (srun/finalize-scope!*
                   {:persist-and-stamp!  (fn [_ st] (reset! persisted st))
                    :emit-scan-finished! (fn [_ st] (reset! emitted st))}
                   "upsert-durability-fixture" {:result res})]
    (testing "status stays :done (no :errors), the dirtiness rides :needs-rescan"
      (is (= :done (:status finished)))
      (is (true? (:needs-rescan finished))))
    (testing "the flag is what gets persisted and emitted, not only returned"
      (is (true? (:needs-rescan @persisted)))
      (is (= :done (:status @persisted)))
      (is (true? (:needs-rescan @emitted))))
    (testing "the unlanded count and its warning survive into the stored result"
      (is (= 1 (get-in @persisted [:result :snippets-unlanded])))
      (is (some #(re-find #"did not land" %) (get-in @persisted [:result :warnings]))))))

(def ^:private gen-scenario
  (gen/let [qns   (gen/fmap (comp vec distinct)
                            (gen/vector (gen/elements ["a/f" "a/g" "b/h" "c/i"]) 0 4))
            drops (gen/vector (gen/choose 0 3) (count qns))]
    {:qns qns :drops (zipmap qns drops)}))

(deftrifecta upsert-durability
  hive-carto.cartography.scan.upsert-durability-trifecta-test/run-scenario
  {:golden-path   "test/golden/cartography/scan-upsert-durability.edn"
   :cases         {:all-land       {:qns ["a/f" "a/g"] :drops {}}
                   :transient-drop {:qns ["a/f" "a/g"] :drops {"a/f" 1}}
                   :persistent     {:qns ["a/f" "a/g"] :drops {"a/f" 5 "a/g" 2}}
                   :empty          {:qns [] :drops {}}}
   :gen           gen-scenario
   :pred          #(= (:claimed %) (:stored %))
   :property-type :pred
   :num-tests     50
   :mutations     [["claims-dropped"
                    (fn [{:keys [qns]}]
                      {:claimed (vec (sort qns)) :stored [] :stats nil})]
                   ["no-retry"
                    (fn [{:keys [qns drops]}]
                      (let [landed (vec (sort (remove #(pos? (get drops % 0)) qns)))]
                        {:claimed landed :stored landed :stats nil}))]]})
