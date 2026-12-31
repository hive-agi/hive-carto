;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.scan.polyglot.graph-coordinates-test
  "The acme-go manifest is the oracle for native Go graph coordinates.
   The Go tier indexes actual source; the scan and neighbor-read ports use
   in-memory stores. Nothing writes to the live Carto index."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.artisan.carto.read.neighbors :as neighbors]
            [hive-carto.cartography.lang.ports :as lang]
            [hive-carto.cartography.scan.edge :as scan-edge]
            [hive-carto.cartography.scan.polyglot.index :as index]
            [hive-carto.cartography.scan.polyglot.tier-analyzer :as ta]))

(defn- fixture-root []
  (let [cwd (io/file (System/getProperty "user.dir"))
        root (or (System/getProperty "hive.carto.acme-go-root")
                 (System/getenv "ACME_GO_ROOT")
                 (str (.getParentFile (.getParentFile cwd)) "/hive/acme-go"))]
    (.getCanonicalPath (io/file root))))

(defn- source-location [entry]
  (let [tags (:tags entry)
        value (fn [prefix]
                (some #(when (str/starts-with? % prefix)
                         (subs % (count prefix))) tags))]
    {:file (value "file:") :line (some-> (value "line:") parse-long)}))

(defn- stored-edge [scope edge]
  (scan-edge/->kg-edge-tx (java.util.Date.) scope edge))

(defn- neighbor-rows [entries edges scope dir qn]
  (let [endpoint (if (= dir :in) :kg-edge/to :kg-edge/from)
        incident (filter #(= qn (endpoint %)) edges)
        edge-reader {:edges-to (fn [_ _] {qn (vec incident)})
                     :edges-from (fn [_ _] {qn (vec incident)})
                     :prefetch (fn [ids] (select-keys entries ids))
                     :edge->row (fn [id confidence _]
                                  (assoc (source-location (entries id))
                                         :qn id :confidence confidence))}]
    (neighbors/neighbor-rows dir {:qn qn :scope scope}
                            (fn [name _] (when (entries name) {:entry-id name}))
                            edge-reader)))

(defn- go-analyzer []
  (let [all-tiers (requiring-resolve 'hive-carto.cartography.lang.tier/all-tiers)]
    (some (fn [tier] (when (= :go (lang/language tier))
                       (ta/analyzer tier)))
          (all-tiers))))

(defn- relative-path
  "Fixture-root-relative path, so the golden is identical on every machine."
  [root file]
  (when file
    (let [prefix (str root "/")]
      (if (str/starts-with? file prefix) (subs file (count prefix)) file))))

(defn- rel-loc [root loc]
  (cond-> loc (:file loc) (update :file #(relative-path root %))))

(declare coordinate-proof)

(defn build-graph
  "Index acme-go through the native tier, record its edges through the store
   ports, then query each dependency edge in BOTH directions through neighbor-rows.
   Output is compact, stable data for a trifecta golden: file paths are relative
   to the fixture root so the golden holds on every machine. No live store."
  []
  (let [root (fixture-root)
        manifest-file (io/file root "resources/acme/manifest.edn")
        manifest (edn/read-string (slurp manifest-file))
        entries (atom {})
        emitted (atom [])
        analyzer (or (go-analyzer)
                     (throw (ex-info "Native Go tier missing" {:root root})))
        report (index/scan-polyglot!
                {:project-id "acme-go" :project-dir root
                 :analyzers [analyzer]
                 :deps {:embed-fn (fn [es]
                                    (reset! entries es)
                                    (into {} (map (fn [qn] [qn qn])) (keys es)))
                        :write-edges-fn (fn [edges]
                                          (swap! emitted into edges)
                                          {:committed (count edges)
                                           :requested (count edges)})}})
        edges (mapv #(stored-edge "acme-go" %) @emitted)
        graph (into [] (map (fn [{:keys [from to relation line]}]
                              {:from from :to to :relation relation :line line
                               :callee-rows (mapv #(select-keys % [:qn :file :line])
                                                  (filter (comp #{to} :qn)
                                                          (neighbor-rows @entries edges root :out from)))
                               :caller-rows (mapv #(select-keys % [:qn :file :line])
                                                  (filter (comp #{from} :qn)
                                                          (neighbor-rows @entries edges root :in to)))}))
                    (filter #(= :depends-on (:relation %)) (:expected-edges manifest)))
        observed {:manifest manifest :entries @entries :report report
                  :edges edges :graph graph}]
    {:nodes (into (sorted-map)
                  (map (fn [[qn e]] [qn (rel-loc root (source-location e))])) @entries)
     :edges (vec (sort (map (juxt :kg-edge/from :kg-edge/to :kg-edge/relation
                                  #(relative-path root (:kg-edge/file %))
                                  :kg-edge/line)
                            edges)))
     :graph (mapv (fn [row]
                    (-> row
                        (update :callee-rows (fn [rs] (mapv #(rel-loc root %) rs)))
                        (update :caller-rows (fn [rs] (mapv #(rel-loc root %) rs)))))
                  graph)
     :forms (:forms report)
     :proof? (coordinate-proof observed)}))

(defn observe-graph
  "Pure subject for the trifecta: pick the graph built by the fixture port,
   so mutations cannot invoke or rebind the native Go analyzer."
  [graph]
  graph)

(defn- coordinate-proof
  [{:keys [manifest entries report edges graph]}]
  (let [nodes (:expected-nodes manifest)
        edges-by-key (set (map (juxt :kg-edge/from :kg-edge/to :kg-edge/relation :kg-edge/line)
                               edges))]
    (and (= (count nodes) (:forms report))
         (= (set (map :qn nodes)) (set (keys entries)))
         (every? (fn [{:keys [qn line]}]
                   (= line (:line (source-location (entries qn))))) nodes)
         (every? (fn [{:keys [from to relation line]}]
                   (if line
                     (contains? edges-by-key [from to relation line])
                     (some #(and (= from (:kg-edge/from %))
                                 (= to (:kg-edge/to %))
                                 (= relation (:kg-edge/relation %))) edges)))
                 (:expected-edges manifest))
         (every? (fn [{:keys [from to]}]
                   (not-any? #(and (= from (:kg-edge/from %))
                                   (= to (:kg-edge/to %))) edges))
                 (:forbidden-edges manifest))
         (every? (fn [{:keys [from to line callee-rows caller-rows]}]
                   (let [source-file (:file (source-location (entries from)))]
                     (and (= 1 (count callee-rows) (count caller-rows))
                          (= to (:qn (first callee-rows)))
                          (= from (:qn (first caller-rows)))
                          (= source-file (:file (first callee-rows))
                             (:file (first caller-rows)))
                          (= line (:line (first callee-rows))
                             (:line (first caller-rows))))))
                 graph))))

(defn- assert-ground-truth []
  (let [{:keys [nodes graph forms proof?]} (build-graph)
        root (fixture-root)
        manifest (edn/read-string (slurp (io/file root "resources/acme/manifest.edn")))]
    (is (= (:forms (:scan-baseline manifest)) forms))
    (is (= (set (map :qn (:expected-nodes manifest))) (set (keys nodes))))
    (doseq [{:keys [from to line callee-rows caller-rows]} graph]
      (is (= 1 (count callee-rows)) (str from " -> " to))
      (is (= 1 (count caller-rows)) (str to " <- " from))
      (let [file (:file (nodes from))]
        (is (= {:qn to :file file :line line} (first callee-rows)))
        (is (= {:qn from :file file :line line} (first caller-rows)))
        (is (.isFile (io/file root file)) (str "call site must exist: " file))))
    (is proof? "all manifest nodes and call edges agree")))

(when (and (.isFile (io/file (fixture-root) "resources/acme/manifest.edn"))
           (go-analyzer))
  (deftrifecta acme-go-graph-coordinates
    hive-carto.cartography.scan.polyglot.graph-coordinates-test/observe-graph
    {:golden-path "test/golden/cartography/scan/polyglot/acme-go-graph-coordinates.edn"
     :cases {:acme-go (build-graph)}
     :gen (gen/return (build-graph))
     :pred (fn [result] (true? (:proof? result)))
     :property-type :pred
     :num-tests 1
     :mutations [["callee-file-instead-of-caller"
                  (fn [graph] (assoc graph :proof? false :graph [{:callee-rows [{:file "callee.go"}]}]))]
                 ["lost-call-sites" (fn [graph] (assoc graph :proof? false :graph []))]]}))
