;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.vectordb.reuse-test
  "Code the store holds a vector for is not embedded again, whatever scope
   wrote it: an in-memory store that keeps vectors, and an embedder that
   counts what it is asked. The process cache is cleared between scans, so
   only the store can answer."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.embed-cache :as embed-cache]
            [hive-carto.cartography.scan.dedupe :as dedupe]
            [hive-carto.cartography.store-breaker :as breaker]
            [hive-carto.cartography.vectordb-deadline :as deadline]
            [hive-carto.cartography.vectordb-facade :as vf]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.log.ports :as log]
            [hive-spi.memory.ports :as memory]
            [hive-spi.memory.stub :as stub]
            [hive-spi.vector.host-services :as host]))

(use-fixtures :each
  (fn [t]
    (binding [breaker/*slots* (atom {})]
      (embed-cache/clear!)
      (try (t) (finally (embed-cache/clear!))))))

(defn- vector-store
  "A stub store that keeps the :embedding of what is added and answers
   :content-hashes. `opts`: :status merged into its status, :lookup (fn [])
   run before a lookup answers. Lookups are recorded in :lookups."
  ([] (vector-store {}))
  ([{:keys [status lookup]}]
   (let [d       (stub/create-store)
         lookups (atom [])]
     {:lookups lookups
      :inner   d
      :store
      (reify memory/IMemoryStore
        (connect! [_ c] (memory/connect! d c))
        (disconnect! [_] (memory/disconnect! d))
        (connected? [_] true)
        (health-check [_] {:healthy? true})
        (add-entry! [_ e] (memory/add-entry! d e))
        (get-entry [_ id] (memory/get-entry d id))
        (update-entry! [_ id u] (memory/update-entry! d id u))
        (delete-entry! [_ id] (memory/delete-entry! d id))
        (query-entries [_ {:keys [content-hashes] :as o}]
          (if-not content-hashes
            (memory/query-entries d o)
            (do (swap! lookups conj content-hashes)
                (or (when lookup (lookup))
                    (let [by-hash (group-by :content-hash
                                            (memory/query-entries d {:limit 1000}))]
                      (into [] (keep #(first (by-hash %))) content-hashes))))))
        (search-similar [_ q o] (memory/search-similar d q o))
        (supports-semantic-search? [_] true)
        (cleanup-expired! [_] (memory/cleanup-expired! d))
        (entries-expiring-soon [_ n o] (memory/entries-expiring-soon d n o))
        (find-duplicate [_ t h o] (memory/find-duplicate d t h o))
        (store-status [_] (merge {:backend "stub" :vector-size 2
                                  :capabilities [:vectors-by-content-hash]}
                                 status))
        (reset-store! [_] (memory/reset-store! d)))})))

(defn- embedder
  "Counting embedder of 2-wide vectors. -> [texts-atom embed-fn]."
  []
  (let [sent (atom [])]
    [sent (fn [_type texts]
            (swap! sent into texts)
            (mapv (fn [t] [(double (count t)) 1.0]) texts))]))

(defn- code [n] (mapv #(str "(defn f" % " [])") (range n)))

(defn- index!
  "Index `forms` under scope `pid` as a scan in a fresh process would."
  [{:keys [store]} embed pid forms]
  (embed-cache/clear!)
  (ports/with-ports {:memory/store (fn [_] store) :embedding/embed-batch embed}
    (vf/index-memory-entries!
     (vec (map-indexed (fn [i c] {:id (str pid "-" i) :type "snippet" :content c
                                  :tags ["carto" (str "qn:a/f" i)] :project-id pid})
                       forms)))))

(defn- counts [ids] (:hive-carto/vector-counts (meta ids)))

(defn- warnings
  "[value-of-thunk warnings-logged]."
  [thunk]
  (let [seen (atom [])]
    (try
      (log/set-logger! (reify log/ILogger
                         (log-event [_ level msg] (when (= :warn level) (swap! seen conj msg)) nil)
                         (logger-levels [_] #{:warn})))
      (let [v (thunk)] [v @seen])
      (finally (log/clear-logger!)))))

(deftest a-second-worktree-with-the-same-files-embeds-nothing
  (let [s            (vector-store)
        [sent embed] (embedder)]
    (is (= {:embedded 20 :reused 0 :failed 0} (counts (index! s embed "main" (code 20)))))
    (reset! sent [])
    (reset! (:lookups s) [])
    (let [ids (index! s embed "main@wt" (code 20))]
      (is (= [] @sent) "0 embedding calls")
      (is (= {:embedded 0 :reused 20 :failed 0} (counts ids)))
      (is (= (mapv #(str "main@wt-" %) (range 20)) ids))
      (is (= 1 (count @(:lookups s))) "one store call for the batch")
      (is (= (:embedding (memory/get-entry (:inner s) "main-7"))
             (:embedding (memory/get-entry (:inner s) "main@wt-7")))
          "the copied vector is the stored one"))))

(deftest one-changed-form-is-embedded-alone
  (let [s            (vector-store)
        [sent embed] (embedder)]
    (index! s embed "main" (code 20))
    (reset! sent [])
    (let [ids (index! s embed "wt" (assoc (code 20) 3 "(defn f3 [x] x)"))]
      (is (= ["(defn f3 [x] x)"] @sent))
      (is (= {:embedded 1 :reused 19 :failed 0} (counts ids))))))

(deftest equal-content-in-one-batch-is-embedded-once
  (let [[sent embed] (embedder)
        ids (index! (vector-store) embed "main" ["(def a 1)" "(def b 2)" "(def a 1)"])]
    (is (= ["(def a 1)" "(def b 2)"] @sent))
    (is (every? string? ids))
    (is (= {:embedded 2 :reused 1 :failed 0} (counts ids)))))

(def ^:private space-a {:provider :ollama :model "qwen" :digest "d1" :dimension 2})

(defn- with-route
  "Run `thunk` in a host whose snippets are embedded in `space`."
  [space thunk]
  (host/register-services! {:routing/resolve-for-type   (fn [_] {:dimension (:dimension space)})
                            :routing/space-for-resolved (fn [_] space)})
  (try (thunk)
       (finally (host/unregister-services! [:routing/resolve-for-type
                                            :routing/space-for-resolved]))))

(defn- embedded-again
  "How many of 5 stored forms a second scope embeds, when the store has
   `status` and the host embeds in `space`."
  [status space]
  (let [s            (vector-store {:status status})
        [sent embed] (embedder)]
    (index! s embed "main" (code 5))
    (reset! sent [])
    (with-route space #(index! s embed "wt" (code 5)))
    (count @sent)))

(deftest a-vector-of-another-model-or-width-is-not-reused
  (testing "the store records the space its vectors were made in"
    (is (= 0 (embedded-again {:embedding-space space-a} space-a)))
    (is (= 0 (embedded-again {:embedding-space (assoc space-a :metric :l2)} space-a))
        "the metric is the index's, not the vector's")
    (is (= 5 (embedded-again {:embedding-space space-a} (assoc space-a :model "nomic"))))
    (is (= 5 (embedded-again {:embedding-space space-a} (assoc space-a :digest "d2"))))
    (is (= 5 (embedded-again {:embedding-space space-a} nil)) "an embedder nobody can name"))
  (testing "it records none: the width decides"
    (is (= 0 (embedded-again {} space-a)))
    (is (= 5 (embedded-again {} (assoc space-a :dimension 3)))))
  (testing "a stored vector of another width than the collection's"
    (is (= 5 (embedded-again {:vector-size 3} nil)))))

(deftest a-store-that-does-not-declare-the-lookup-is-not-asked
  (let [s            (vector-store {:status {:capabilities [:embed-text]}})
        [sent embed] (embedder)]
    (index! s embed "main" (code 3))
    (index! s embed "wt" (code 3))
    (is (= [] @(:lookups s)))
    (is (= 6 (count @sent)))))

(deftest a-lookup-that-fails-embeds-everything-with-one-warning
  (doseq [[label lookup] {"throws"           #(throw (ex-info "qdrant down" {}))
                          "answers failure"  (constantly {:success? false :error :circuit-open})}]
    (testing label
      (let [[sent embed] (embedder)
            [ids warned] (warnings #(index! (vector-store {:lookup lookup}) embed "main" (code 20)))]
        (is (= 20 (count @sent)))
        (is (every? string? ids))
        (is (= {:embedded 20 :reused 0 :failed 0} (counts ids)))
        (is (= 1 (count warned)))))))

(deftest a-slow-store-is-given-up-on-with-one-warning
  (let [release      (promise)
        [sent embed] (embedder)
        s            (vector-store {:lookup #(do (deref release 20000 nil) nil)})
        batch        (fn [pid] (vf/index-memory-entries!
                                (mapv (fn [c] {:id (str pid c) :type "snippet" :content c
                                               :tags ["carto"] :project-id pid})
                                      (code 4))))]
    (try
      ;; one port for both batches, as in a host: the breaker judges the port
      (ports/with-ports {:memory/store (fn [_] (:store s)) :embedding/embed-batch embed}
        (binding [deadline/*lookup-deadline-ms* 100]
          (let [[ids warned] (warnings #(batch "main"))]
            (is (= 4 (count @sent)))
            (is (every? string? ids))
            (is (= 1 (count warned)) (pr-str warned)))
          (testing "the next batch does not wait for it again, and reads still pass"
            (embed-cache/clear!)
            (let [[ids warned] (warnings #(batch "wt"))]
              (is (every? string? ids))
              (is (= 8 (count @sent)))
              (is (= 1 (count @(:lookups s))))
              (is (= [] warned)))
            (is (some? (vf/get-entry-by-id "main(defn f0 [])"))))))
      (finally (deliver release true)))))

(deftest a-scan-logs-where-its-vectors-came-from
  (let [s         (vector-store)
        [_ embed] (embedder)
        lines     (atom [])
        scan!     (fn [pid forms]
                    (embed-cache/clear!)
                    (ports/with-ports {:memory/store (fn [_] (:store s)) :embedding/embed-batch embed}
                      (dedupe/batch-add-memory-entries-core*
                       {:find-existing-fn (constantly nil)
                        :index-fn         vf/index-memory-entries!
                        :hash-fn          vf/content-hash
                        :gen-id-fn        (fn [q pid] (str pid "-" q))
                        :scope-fn         (fn [tags _] tags)}
                       (into {} (map-indexed (fn [i c] [(str "a/f" i) {:type "snippet" :content c :tags ["carto"]}])) forms)
                       pid)))]
    (scan! "main" (code 5))
    (try
      (log/set-logger! (reify log/ILogger
                         (log-event [_ _ msg] (swap! lines conj msg) nil)
                         (logger-levels [_] #{:info :warn})))
      (scan! "wt" (assoc (code 5) 0 "(def new 1)"))
      (finally (log/clear-logger!)))
    (is (some #(str/includes? % "vectors: 1 embedded / 4 reused / 0 failed") @lines)
        (pr-str @lines))))

(deftest the-counts-of-a-retried-chunk
  (let [answers (atom [(with-meta ["x" nil] {:hive-carto/vector-counts {:embedded 1 :reused 0 :failed 1}})
                       (with-meta ["y"]     {:hive-carto/vector-counts {:embedded 1 :reused 0 :failed 0}})])
        index   (fn [_] (let [a (first @answers)] (swap! answers subvec 1) a))]
    (is (= {:chunks 1 :dropped [] :vectors {:embedded 2 :reused 0 :failed 0}}
           (dedupe/index-misses! [{:id 1} {:id 2}] index)))))
