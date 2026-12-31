;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.sync-reconcile-test
  "Regression tests for live-file sync reconciliation."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.handlers.core :as core]
            [hive-carto.cartography.query :as query]
            [hive-carto.cartography.reconcile.edges :as reconcile-edges]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.reconcile :as reconcile]
            [hive-carto.cartography.handlers.sync :as sync]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.cartography.test-support.carto-sandbox :as sandbox]
            [hive-carto.structural :as structural]))

(defn- decode-result [response]
  (json/read-str (:text response) :key-fn keyword))

(deftest stale-node-edge-cleanup-retracts-both-directions-once
  (testing "an old definition's incoming and outgoing Carto edges are deduped"
    (let [queries      (atom [])
          transactions (atom [])
          result       (reconcile-edges/retract-node-edges!
                        "fixture-scope"
                        ["gone-id" "gone-id"]
                        {:query (fn [_ inputs]
                                  (swap! queries conj inputs)
                                  (if (= 1 (count @queries))
                                    [[101] [202]]
                                    [[202] [303]]))
                         :transact (fn [tx-data]
                                     (swap! transactions conj tx-data)
                                     :ok)})]
      (is (= [["fixture-scope" ["gone-id"]]
              ["fixture-scope" ["gone-id"]]]
             @queries))
      (is (= 3 (:retracted result)))
      (is (= [[:db/retractEntity 101]
              [:db/retractEntity 202]
              [:db/retractEntity 303]]
             (first @transactions))))))

(deftest changed-file-reconcile-removes-vanished-snippets-and-edges
  (testing "current forms survive while an old qn and its line-1 ghost vanish"
    (let [entries       (atom {"keep-id"  {:id "keep-id" :qn "fixture.live/keep"}
                               "stay-id"  {:id "stay-id" :qn "fixture.live/stay"}
                               "old-id"   {:id "old-id" :qn "fixture.live/old"}
                               "ghost-id" {:id "ghost-id" :qn nil :line 1}})
          observed      (atom nil)
          edge-cleanups (atom [])
          result        (core/reconcile-changed-files!*
                         "fixture-scope"
                         ["/fixture/src/fixture/live.clj"]
                         {:errors [] :needs-rescan false}
                         {:outline-fn
                          (fn [_]
                            {:ns 'fixture.live
                             :forms [{:name "keep" :line 2}
                                     {:name "stay" :line 8}
                                     {:name "^:private malformed" :line 1}]})
                          :retract-stale!
                          (fn [scope ns->keep-qns]
                            (reset! observed {:scope scope :keep ns->keep-qns})
                            (let [keep-qns (get ns->keep-qns "fixture.live")
                                  victims   (->> (vals @entries)
                                                 (remove #(contains? keep-qns (:qn %)))
                                                 vec)
                                  ids       (mapv :id victims)]
                              (swap! entries #(apply dissoc % ids))
                              {:retracted (count ids) :retracted-ids ids}))
                          :retract-edges!
                          (fn [scope ids]
                            (swap! edge-cleanups conj {:scope scope :ids (set ids)})
                            {:retracted (* 2 (count ids))})})]
      (is (= {:scope "fixture-scope"
              :keep  {"fixture.live" #{"fixture.live/keep" "fixture.live/stay"}}}
             @observed))
      (is (= #{"keep-id" "stay-id"} (set (keys @entries)))
          "surviving definitions remain indexed")
      (is (= 2 (:retracted result)))
      (is (= 4 (:edges-retracted result))
          "both incoming/outgoing stale edges are removed for each stale node")
      (is (= [{:scope "fixture-scope" :ids #{"old-id" "ghost-id"}}]
             @edge-cleanups)))))

(deftest changed-file-reconcile-does-not-clean-up-an-incomplete-scan
  (testing "a scan error is a no-nuke gate, not permission to delete old rows"
    (let [called? (atom false)
          result  (core/reconcile-changed-files!*
                   "fixture-scope"
                   ["/fixture/src/fixture/live.clj"]
                   {:errors ["edge writer failed"] :needs-rescan true}
                   {:outline-fn      (fn [_] (reset! called? true) nil)
                    :retract-stale!  (fn [& _] (reset! called? true) nil)
                    :retract-edges!  (fn [& _] (reset! called? true) nil)})]
      (is (= {:retracted 0 :edges-retracted 0 :skipped :scan-incomplete} result))
      (is (false? @called?)))))

(def ^:private protocol-tree
  "A protocol and a record in one file: their methods and generated
   constructors are var-def entries that no top-level outline form names."
  {"deps.edn"        "{:paths [\"src\"]}\n"
   "src/a/proto.clj" (str "(ns a.proto)\n(defprotocol P\n  (m [this])\n  (n [this x]))\n"
                          "(defrecord R [a])\n(defn plain [x] x)\n")})

(defn- sync-protocol-file
  "Run the production incremental scan over `protocol-tree`'s proto.clj in a
   sandbox, then the changed-file reconcile over the result transformed by
   `result-fn`. Entries are recorded at the IEntryIndexer port; the snippet
   retraction port retracts from that record. Returns {:minted [qn] :retracted [qn]}."
  [result-fn]
  (let [indexed (atom [])]
    (:value
     (sandbox/run!
      {:tree protocol-tree}
      (fn [{:keys [root files]}]
        (binding [scan/*scan-entry-indexer*
                  (reify ports/IEntryIndexer
                    (-index-chunk! [_ chunk] (swap! indexed into chunk) nil))]
          (let [file   (get files "src/a/proto.clj")
                result (scan/scan-files! {:scope root :files [file]})
                gone   (atom [])]
            (core/reconcile-changed-files!*
             "fixture-scope" [file] (result-fn result)
             {:outline-fn     #(structural/outline {:file %})
              :retract-stale! (fn [_ ns->keep]
                                (let [keep (get ns->keep "a.proto" #{})
                                      v    (remove #(contains? keep (:_qname %)) @indexed)]
                                  (reset! gone (sort (map :_qname v)))
                                  {:retracted (count v) :retracted-ids (mapv :id v)}))
              :retract-edges! (fn [_ ids] {:retracted (count ids)})})
            {:minted    (sort (map :_qname @indexed))
             :retracted @gone})))))))

(deftest changed-file-reconcile-keeps-protocol-methods-the-scan-minted
  (testing "a sync of a protocol file keeps the method and constructor entries
            its own scan just minted (CARTO-RECALL-LIVE)"
    (let [{:keys [minted retracted]} (sync-protocol-file identity)]
      (is (every? (set minted) ["a.proto/m" "a.proto/n" "a.proto/->R" "a.proto/map->R"])
          (pr-str minted))
      (is (= [] retracted))))
  (testing "witness: an outline-only keep set retracts exactly those entries"
    (let [{:keys [retracted]} (sync-protocol-file #(dissoc % :file-qns))]
      (is (= ["a.proto/->R" "a.proto/m" "a.proto/map->R" "a.proto/n"] retracted)))))

(deftest handle-sync-wires-changed-file-reconciliation-after-rescan
  (testing "the sync response includes the live-file snippet and edge cleanup"
    (let [file             "/fixture/src/fixture/live.clj"
          reconciliation   (atom nil)
          stored-hashes    (atom nil)]
      (with-redefs [carto-config/resolve-scan-scope
                    (fn [_] {:project-id "fixture-scope" :project-dir "/fixture"})
                    scan/sync-source-paths!
                    (fn [& _] {:changed? false})
                    query/query-stale
                    (fn [_] {:stored-hashes {file "before"}
                             :stale-files   [{:file file :change :modified}]})
                    scan/scan-files!
                    (fn [opts]
                      (is (= {:scope "fixture-scope" :files [file] :force? true} opts)
                          "sync is the repair path: never cut off")
                      {:snippets 2 :errors [] :needs-rescan false
                       :certified-files #{file}})
                    scan/file-content-hash
                    (fn [_] "after")
                    scan/store-hashes!
                    (fn [hashes scope] (reset! stored-hashes {:hashes hashes :scope scope}))
                    core/reconcile-changed-files!
                    (fn [scope files result]
                      (reset! reconciliation {:scope scope :files files :result result})
                      {:retracted 2 :edges-retracted 3})]
        (let [result (decode-result (core/handle-sync {:scope "fixture-scope"}))]
          (is (= {:scope "fixture-scope"
                  :files [file]
                  :result {:snippets 2 :errors [] :needs-rescan false
                           :certified-files #{file}}}
                 @reconciliation))
          (is (= {:hashes {file "after"} :scope "fixture-scope"}
                 @stored-hashes))
          (is (= 2 (:retracted result)))
          (is (= 3 (:edges-retracted result)))
          (is (= 1 (:synced-files result))))))))

(defn- deleted-file-sync
  "Drive sync-scope!* over a scope whose only reported change is one EXTERNALLY
   deleted file. Opts:
     :store-hashes — stubbed scan/store-hashes! return, so a test can add paths
                     only the hash pass proved gone;
     :sweep-result — stubbed reconcile/sweep-deleted-files! return.
   Records what the snippet sweep and the node-edge retraction were handed.

   Returns {:result … :swept [#{path …} …] :edge-calls [{:scope :ids} …]}."
  [{:keys [store-hashes sweep-result]
    :or   {sweep-result {:retracted 2 :retracted-ids ["gone-a" "gone-b"]}}}]
  (let [deleted-file "/fixture/src/fixture/gone.clj"
        swept        (atom [])
        edge-calls   (atom [])
        result
        (with-redefs [carto-config/resolve-scan-scope
                      (fn [_] {:project-id "fixture-scope" :project-dir "/fixture"})
                      scan/sync-source-paths!   (fn [& _] {:changed? false})
                      scan/store-hashes!        (fn [& _] store-hashes)
                      query/query-stale
                      (fn [_] {:stored-hashes {deleted-file "gone-hash"}
                               :stale-files   [{:file deleted-file :change :deleted}]})
                      reconcile/sweep-deleted-files!
                      (fn [_ paths]
                        (swap! swept conj (set paths))
                        sweep-result)
                      reconcile-edges/retract-node-edges!
                      (fn [scope ids]
                        (swap! edge-calls conj {:scope scope :ids (vec ids)})
                        {:retracted 4})]
          (sync/sync-scope!* {:emit-fin                 (fn [_ _] nil)
                              :reconcile-changed-files! (fn [& _] nil)}
                             {:scope "fixture-scope"}))]
    {:result result :swept @swept :edge-calls @edge-calls}))

(deftest deleted-file-sync-retracts-snippets-and-their-edges
  (testing "a deleted file loses its snippet rows AND the edges incident on
            them — the ids the sweep retracted are chained into the edge sweep"
    (let [{:keys [result swept edge-calls]} (deleted-file-sync {})]
      (is (= [#{"/fixture/src/fixture/gone.clj"}] swept))
      (is (= 2 (:retracted result)))
      (is (= [{:scope "fixture-scope" :ids ["gone-a" "gone-b"]}] edge-calls))
      (is (= 4 (:edges-retracted result)))))

  (testing "a path only the hash pass proved gone joins the same sweep"
    (let [{:keys [result swept]}
          (deleted-file-sync
           {:store-hashes {:deleted-paths #{"/fixture/src/fixture/also-gone.clj"}}})]
      (is (= [#{"/fixture/src/fixture/gone.clj"
                "/fixture/src/fixture/also-gone.clj"}]
             swept))
      (is (= 2 (:deleted result)))))

  (testing "a sweep that retracted no row leaves the edge store alone"
    (let [{:keys [result edge-calls]}
          (deleted-file-sync {:sweep-result {:retracted 0 :retracted-ids []}})]
      (is (= [] edge-calls))
      (is (= 0 (:edges-retracted result))))))
