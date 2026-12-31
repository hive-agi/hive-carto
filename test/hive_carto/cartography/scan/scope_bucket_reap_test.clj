(ns hive-carto.cartography.scan.scope-bucket-reap-test
  "The reap universe must equal the read universe.

   Carto snippets answer only to the project-id spelling they were indexed
   under. Every READ fans out over the scope bucket (raw spelling + canonical
   project-id + aliases); the scan's own enumeration used to query ONE
   spelling, so `reap-orphan-files!` could not see rows that `carto search`
   was still serving — a deleted file stayed in the answer while the scan
   reported `orphan-files 0`. an earlier bug report."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.adapters :as adapters]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.cartography.handlers.scan-state :as sstate]))

(def ^:private canonical "proj")
(def ^:private alias-spelling "/abs/proj")

(defn- fake-facade
  "A vectordb-facade `query-entries` stand-in: kwargs (or one trailing map),
   answering per project-id, and for every spelling of a `:project-ids`
   OR-filter in the order given. Records the spellings it was asked for."
  [rows-by-scope seen]
  (fn [& {:as opts}]
    (let [spellings (or (seq (:project-ids opts)) [(:project-id opts)])]
      (swap! seen into spellings)
      (vec (mapcat #(get rows-by-scope % []) spellings)))))

(defn- store-over
  [rows-by-scope seen]
  (adapters/->VectordbSnippetStore nil (fake-facade rows-by-scope seen)
                                   nil nil canonical))

(deftest snippet-store-query-fans-out-over-the-scope-bucket
  (testing "rows indexed under an ALIAS spelling are visible to a store built
            on the canonical project-id"
    (let [seen (atom [])
          here {:id "here" :tags ["carto" "file:/repo/here.clj"]}
          gone {:id "gone" :tags ["carto" "file:/repo/gone.clj"]}
          store (store-over {canonical [here] alias-spelling [gone]} seen)]
      (with-redefs [adapters/scope-bucket (fn [_] [canonical alias-spelling])]
        (is (= [here gone] (ports/-query-by-tags store ["carto"]))
            "both spellings' rows are unioned")
        (is (= [canonical alias-spelling] @seen)
            "one facade query per bucket spelling")))))

(deftest snippet-store-query-degrades-to-one-spelling-without-the-bridge
  (testing "an unavailable scope-bucket bridge costs the alias rows, never the
            canonical ones"
    (let [seen  (atom [])
          here  {:id "here" :tags ["carto" "file:/repo/here.clj"]}
          store (store-over {canonical [here] alias-spelling [{:id "gone"}]} seen)]
      (with-redefs [adapters/scope-bucket (fn [pid] [pid])]
        (is (= [here] (ports/-query-by-tags store ["carto"])))
        (is (= [canonical] @seen))))))

(deftest indexed-files-names-a-file-indexed-under-an-alias-spelling
  (testing "the reap universe covers every spelling the read path serves"
    (let [seen  (atom [])
          here  {:id "here" :tags ["carto" "file:/repo/here.clj"]}
          gone  {:id "gone" :tags ["carto" "file:/repo/gone.clj"]}
          store (store-over {canonical [here] alias-spelling [gone]} seen)]
      (with-redefs [adapters/scope-bucket  (fn [_] [canonical alias-spelling])
                    adapters/resolve-store (fn [_]
                                             {:query (partial ports/-query-by-tags store)})]
        (is (= ["/repo/gone.clj" "/repo/here.clj"] (scan/indexed-files canonical))
            "a file whose rows carry the alias spelling is still enumerated")
        (is (= ["/repo/gone.clj"]
               (scan/orphan-files (scan/indexed-files canonical)
                                  (fn [fp] (= fp "/repo/here.clj"))))
            "and is therefore reachable by the orphan reap")))))

(deftest scan-state-snapshot-answers-for-an-alias-spelling
  (testing "a scan persisted under the dispatched scope is found by a reader
            asking under the canonical project-id — otherwise the staleness
            marker reports :last-scan nil beside a confident :stale? false"
    (let [state {:status :done :finished-at 42 :result {:snippets 1}}]
      (swap! sstate/scan-state assoc alias-spelling state)
      (try
        (with-redefs [sstate/resolvef
                      (fn [sym]
                        (when (= sym 'hive-carto.carto-editing.bridges/scope-bucket)
                          (fn [_] [canonical alias-spelling])))]
          (is (= state (sstate/scan-state-snapshot canonical))
              "the bucket is read, not just the resolved spelling"))
        (finally
          (swap! sstate/scan-state dissoc alias-spelling canonical))))))

(deftest scan-state-snapshot-stays-nil-for-a-scope-nothing-scanned
  (testing "UNKNOWN stays distinct from fresh"
    (with-redefs [sstate/resolvef (fn [_] nil)]
      (is (nil? (sstate/scan-state-snapshot "no-such-scope-xyz"))))))
