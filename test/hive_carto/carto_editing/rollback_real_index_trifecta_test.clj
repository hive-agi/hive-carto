;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.carto-editing.rollback-real-index-trifecta-test
  "A failed refactor's verify rescan must leave the same index as a clean scan."
  (:require [clojure.test.check.generators :as gen]
            [clojure.string :as str]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.cartography.reconcile.entries :as entries]
            [hive-carto.cartography.slots :as slots]
            [hive-carto.cartography.test-support.mem-slot :as mem-slot]
            [hive-carto.runtime.ports :as runtime]
            [hive-carto.carto-editing.iso-baseline :as baseline]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as sut]
            [hive-dsl.result :as r]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.scan.edge :as scan-edge]))

(defn- forms-in
  "Read the fixture source itself, not an atom standing in for a scanner."
  [file]
  (for [form (read-string (str "[" (slurp file) "]"))
        :when (and (seq? form) (= 'defn (first form)))]
    {:name (str (second form)) :type :defn :body-str (pr-str form)}))

(defn- index-ports
  [file rows store]
  {:scope-resolver-fn (fn [_] {:project-id "rollback-fixture" :project-dir (.getParent (java.io.File. file))})
   :lsp-data-fn (fn [_]
                  (let [forms (forms-in file)]
                    {:var-defs (mapv (fn [f] {:ns 'rollback.fixture :name (symbol (:name f))
                                               :file (str "file://" file)}) forms)
                     :call-graph (cond-> [{:caller-ns 'rollback.fixture :caller-fn 'value
                                           :callee-ns 'rollback.fixture :callee-fn 'other
                                           :file file :row 2}]
                                   (some #(= "ghost" (:name %)) forms)
                                   (conj {:caller-ns 'rollback.fixture :caller-fn 'ghost
                                          :callee-ns 'rollback.fixture :callee-fn 'value
                                          :file file :row 4}
                                         {:caller-ns 'rollback.fixture :caller-fn 'other
                                          :callee-ns 'rollback.fixture :callee-fn 'ghost
                                          :file file :row 3}))}))
   :remap-fn (fn [_ _ _] identity)
   :call-site-usages-fn (constantly [])
   :outline-provider (reify ports/IOutlineProvider
                       (-outline [_ f] {:forms (forms-in f)}))
   :embed-fn (fn [items _]
               (into {}
                     (map (fn [[qn entry]]
                            (let [id (str "entry:" qn)]
                              (swap! rows assoc id (assoc entry :id id))
                              [qn id]))) items))
   :edge-writer-fn (fn [edges pid]
                     (let [edges (vec edges)]
                       (when (seq edges)
                         (slots/transact! :carto
                                          (mapv #(scan-edge/->kg-edge-tx
                                                  (java.util.Date.) pid %) edges)))
                       {:committed (count edges) :requested (count edges)}))
   :transactor-present-fn (constantly true)
   :snippet-resolver-fn (fn [_ _] {})
   :file-probe (reify ports/IFileProbe
                 (-exists? [_ p] (.exists (java.io.File. (str p))))
                 (-project-has-clj-sources? [_ _] true)
                 (-list-source-files [_ _ _] [])
                 (-list-edn-files [_ _] []))
   :source-path-sync (reify ports/ISourcePathSync
                       (-sync-source-paths! [_ _ _] {}))
   :dependency-entries-fn (constantly {})
   :register-grammars-fn (constantly nil)
   :reconcile-fn (constantly 0)})

(defn- index-view [rows store file]
  {:forms (into #{} (keep (fn [[_ row]]
                            (when (some #{(str "file:" file)} (:tags row))
                              (some #(when (str/starts-with? % "qn:") (subs % 3)) (:tags row))))) @rows)
   :edges (into #{} (mem-slot/q store '[:find ?from ?to :where
                                        [?e :kg-edge/from ?from] [?e :kg-edge/to ?to]]))})

(defn- scenario [failure?]
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                      "rollback-real-" (make-array java.nio.file.attribute.FileAttribute 0)))
        file (str (.getAbsolutePath dir) "/fixture.clj")
        source "(ns rollback.fixture)\n(defn value [] (other))\n(defn other [] :ok)\n"
        store (mem-slot/create!)
        rows (atom {})
        bridge {:query-by-tags (fn [tags _] (filterv #(every? (set (:tags %)) tags) (vals @rows)))
                :delete! (fn [id] (swap! rows dissoc id))
                :file->ns (fn [_] "rollback.fixture")}
        ports (index-ports file rows store)
        rescan (fn [] (scan/scan-files! {:scope "rollback-fixture" :files [file]
                                        :ports ports :reconcile-snippets? true}))]
    (try
      (spit file source)
      (runtime/with-ports (mem-slot/port-map store)
        (binding [entries/*snippet-bridge-port* bridge
                  baseline/*edge-census* (fn [anchors _]
                                           {:anchors anchors :resolved anchors
                                            :outgoing (zipmap anchors (repeat 1))})
                  sut/*restore-index!* (fn [_ _] (rescan))
                  sut/*verify-index!* (fn [_]
                                        (rescan)
                                        (r/err :iso/not-isomorphic {:new-edges [:ghost]}))]
          (rescan)
          (let [before (index-view rows store file)
                result (when failure?
                         (sut/apply-patch!
                          (patch/carto-patch :patch/insert-form
                                             {:file file :body "(defn ghost [] (value))"
                                              :after "rollback.fixture/other"})
                          {:scope "rollback-fixture"}))
                after (index-view rows store file)]
            {:before before :after after
             :restored? (= source (slurp file))
             :rollback-ok? (if failure? (:rollback-ok? result) true)
             :failure? (if failure? (= :verify-failed (:error result)) true)})))
      (finally
        (mem-slot/destroy! store)
        (.delete (java.io.File. file))
        (.delete dir)))))

(defn rollback-equals-clean-scan [failure?]
  (let [clean (scenario false)
        attempted (scenario failure?)]
    {:same-forms? (= (get-in clean [:after :forms]) (get-in attempted [:after :forms]))
     :same-edges? (= (get-in clean [:after :edges]) (get-in attempted [:after :edges]))
     :baseline-edges (count (get-in clean [:after :edges]))
     :baseline-forms (count (get-in clean [:after :forms]))
     :restored? (:restored? attempted)
     :rollback-ok? (:rollback-ok? attempted)
     :failure? (:failure? attempted)}))

(deftrifecta rollback-real-index-certificate
  hive-carto.carto-editing.rollback-real-index-trifecta-test/rollback-equals-clean-scan
  {:golden-path "test/golden/hive-carto/rollback-real-index.edn"
   :cases {:failed-verify true :clean false}
   :gen (gen/elements [true false])
   :mutations [["candidate-ghost-survives"
                (fn [_] {:same-forms? false :same-edges? false
                         :baseline-edges 1 :baseline-forms 2
                         :restored? true :rollback-ok? true :failure? true})]]})
