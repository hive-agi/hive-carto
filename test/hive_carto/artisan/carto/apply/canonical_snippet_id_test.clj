(ns hive-carto.artisan.carto.apply.canonical-snippet-id-test
  "Contract tests for canonical-id upsert on the propagation (mutation) write
   path — the counterpart to the scan path's `digest/generate-entry-id`."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.apply.propagation :as propagation]
            [hive-carto.artisan.carto.apply.propagation.common :as common]
            [hive-carto.cartography.identity :as cid]
            [hive-carto.runtime.ports :as ports]))

(def ^:private project-id "canonical-snippet-test")
(def ^:private ns-name "sample.canon")
(def ^:private form-name "work")
(def ^:private qn (str ns-name "/" form-name))
(def ^:private file-path "/tmp/canonical-snippet-test.clj")

(defn- outline
  [body]
  {:ns-name ns-name
   :forms   [{:name form-name :type :defn :line 7 :body-str body}]})

(defn- run-supersede!
  "Drive the changed-form branch once per body in `bodies`, against an id-keyed
   store that mints a fresh id whenever an entry arrives WITHOUT one — the real
   store's behaviour. `seed` pre-populates the store.

   Returns {:rows id->entry, :minted count, :edges [edge]}."
  ([bodies] (run-supersede! bodies {}))
  ([bodies seed]
   (let [rows    (atom seed)
         minted  (atom 0)
         edges   (atom [])
         body    (atom (first bodies))
         bridges {'hive-carto.structural/outline
                  (fn [_] (outline @body))

                  'hive-carto.cartography.vectordb-facade/index-memory-entry!
                  (fn [entry]
                    (let [id (or (:id entry)
                                 (str "minted-" (swap! minted inc)))]
                      (swap! rows assoc id (assoc entry :id id))
                      id))

                  'hive-carto.cartography.vectordb-facade/content-hash
                  (fn [content] (str "h" (hash content)))

                  }
         ;; The supersede edge goes to the :carto SLOT via
         ;; store/add-carto-edge!, which reaches the store through
         ;; `cartography.slots`. Install it as a PORT, not by stubbing a
         ;; host symbol: query reports no pre-existing edge (so the dedup
         ;; guard lets the write through) and transact! captures the
         ;; scan-canonical entity, projected back to the
         ;; {:from :to :relation} shape the assertions read.
         slot-ports {:kg/slot-query (fn [_slot _query & _args] [])
                     :kg/slot-transact!
                     (fn [_slot txs]
                       (swap! edges into
                              (map (fn [tx] {:from     (:kg-edge/from tx)
                                             :to       (:kg-edge/to tx)
                                             :relation (:kg-edge/relation tx)}))
                              txs))}]
     (with-redefs [propagation/query-carto-entries
                   (fn [tags scope & _]
                     (if (and (= project-id scope)
                              (= ["carto" (str "qn:" qn)] tags))
                       (vec (vals @rows))
                       []))
                   common/resolve-fn #(get bridges %)]
       (ports/with-ports slot-ports
         (doseq [b bodies]
           (reset! body b)
           (propagation/supersede-snippets!
            {:file          file-path
             :project-id    project-id
             :changed-forms [qn]
             :deleted-forms []}))))
     {:rows @rows :minted @minted :edges @edges})))

(deftest repeated-edits-upsert-a-single-row
  (testing "N edits to one form leave exactly one snippet row, at the canonical id"
    (let [{:keys [rows minted edges]}
          (run-supersede! ["(defn work [] 1)"
                           "(defn work [] 2)"
                           "(defn work [] 3)"])
          canonical (cid/canonical-id qn project-id)]
      (is (zero? minted)
          "every write carried an :id, so the store minted none of its own")
      (is (= 1 (count rows))
          (str "three edits must collapse to one row, got " (keys rows)))
      (is (= #{canonical} (set (keys rows)))
          "the surviving row lives at the canonical (qn, scope) id")
      (is (empty? (filter #(= (:from %) (:to %)) edges))
          "an upsert onto itself must not emit a self-supersede edge"))))

(deftest legacy-row-is-superseded-not-shadowed
  (testing "a pre-existing non-canonical row gets a :supersedes edge from the canonical one"
    (let [legacy-id "20260101120000-deadbeef"
          {:keys [rows edges]}
          (run-supersede! ["(defn work [] 1)"]
                          {legacy-id {:id legacy-id :content "(defn work [] 0)"}})
          canonical (cid/canonical-id qn project-id)]
      (is (contains? rows canonical)
          "the canonical row is written")
      (is (= [{:from canonical :to legacy-id :relation :supersedes}]
             (mapv #(select-keys % [:from :to :relation]) edges))
          "exactly one supersedes edge, canonical -> legacy"))))
