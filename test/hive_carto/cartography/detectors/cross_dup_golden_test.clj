;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns ^:e2e hive-carto.cartography.detectors.cross-dup-golden-test
  "Golden check of :cross-dup against the 2026-12-06 cross-repository spike
: over the same local checkouts, the
   spike's top clusters appear with the same members. Reads source files
   directly through an injected collector, so it needs the checkouts under
   HIVE_ROOT (default /home/alice/PP/hive) and no carto index. Skips when they
   are absent. Run with -M:test:e2e."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.detectors.cross-dup :as xd]
            [hive-carto.cartography.detectors.struct-dup :as sd]
            [rewrite-clj.node :as n]
            [rewrite-clj.parser :as p]))

(def ^:private hive-root
  (or (System/getenv "HIVE_ROOT") "/home/alice/PP/hive"))

(def ^:private scopes
  ["clj-kondo-mcp" "hive-claude" "hive-knowledge" "hive-proximum" "hive-tmux"
   "lsp-mcp" "scc-mcp" "vterm-mcp" "basic-tools-mcp" "hive-browser"
   "hive-shape-go" "hive-shape-rust" "hive-shape-zig" "hive-chroma" "hive-qdrant"])

(defn- head-sym
  "Name of the first token of a list node, else nil."
  [node]
  (when (= :list (n/tag node))
    (let [c (first (remove n/whitespace-or-comment? (n/children node)))]
      (when (and c (= :token (n/tag c))) (n/string c)))))

(defn- file-entries
  "struct-dup entries for the top-level defns of one source file."
  [^java.io.File f]
  (let [tops  (remove n/whitespace-or-comment?
                      (n/children (p/parse-string-all (slurp f))))
        ns-nm (some #(when (= "ns" (head-sym %))
                       (n/string (second (remove n/whitespace-or-comment? (n/children %)))))
                    tops)]
    (keep (fn [node]
            (when (#{"defn" "defn-"} (head-sym node))
              (let [src  (n/string node)
                    form (binding [*ns* (the-ns 'user)]
                           (try (read-string src) (catch Exception _ nil)))]
                (when (seq? form)
                  (sd/source->entry {:qn   (str (last (str/split (str ns-nm) #"\s")) "/" (second form))
                                     :file (.getPath f)
                                     :line (:row (meta node))}
                                    src)))))
          tops)))

(defn- fs-collect
  "Entries for every defn under `<hive-root>/<scope>/src`."
  [scope]
  (->> (file-seq (io/file hive-root scope "src"))
       (filter #(re-find #"\.(clj|cljc)$" (.getName ^java.io.File %)))
       (mapcat #(try (file-entries %) (catch Exception _ [])))
       vec))

(defn- node-count
  "Nodes of a form's struct-dup shape, as the spike counted them."
  [form]
  (count (tree-seq coll? seq (sd/shape-of form))))

(defn- spike-main?
  "The spike's :main class (join2.bb): at least 20 shape nodes and more than
   2 lines, and a simple name shared by two repositories or 8+ lines."
  [nodes-by-hash {:keys [hash lines members]}]
  (let [name-repos (->> members
                        (group-by #(last (str/split (:qn %) #"/")))
                        vals
                        (map #(count (set (map :scope %))))
                        (apply max))]
    (and (>= (get nodes-by-hash hash 0) 20)
         (> lines 2)
         (or (>= name-repos 2) (>= lines 8)))))

(defn- cluster-named
  "The first cluster whose members all carry simple name `nm`."
  [clusters nm]
  (some (fn [c] (when (every? #(str/ends-with? (:qn %) (str "/" nm)) (:members c)) c))
        clusters))

(deftest ^:e2e the-spike-top-clusters-appear
  (if-not (every? #(.isDirectory (io/file hive-root % "src")) scopes)
    (println "SKIP cross-dup golden: checkouts absent under" hive-root)
    (let [by-scope  (into {} (map (juxt identity fs-collect)) scopes)
          nodes     (into {} (comp cat (map (juxt (comp sd/shape-hash :form)
                                                  (comp node-count :form))))
                          (vals by-scope))
          {:keys [clusters failures]} (xd/cross-dup {:scopes scopes} by-scope)
          main      (filterv #(spike-main? nodes %) clusters)
          scopes-of (fn [c] (set (map :scope (:members c))))]
      (is (empty? failures))
      (testing "spike #1 resolve-deps, 8 repositories"
        (is (= #{"clj-kondo-mcp" "hive-claude" "hive-knowledge" "hive-proximum"
                 "hive-tmux" "lsp-mcp" "scc-mcp" "vterm-mcp"}
               (scopes-of (cluster-named clusters "resolve-deps")))))
      (testing "spike #6 step-register, 9 repositories"
        (is (= #{"basic-tools-mcp" "clj-kondo-mcp" "hive-browser" "hive-claude"
                 "hive-proximum" "hive-tmux" "lsp-mcp" "scc-mcp" "vterm-mcp"}
               (scopes-of (cluster-named clusters "step-register")))))
      (testing "spike #3 make-addon of the go/rust/zig language tiers"
        (is (some #(= #{"hive-shape-go" "hive-shape-rust" "hive-shape-zig"} (scopes-of %))
                  (filter #(every? (fn [m] (str/ends-with? (:qn m) "/make-addon")) (:members %))
                          clusters))))
      (testing "spike #10 strip-transient in chroma, proximum, qdrant"
        (is (= #{"hive-chroma" "hive-proximum" "hive-qdrant"}
               (scopes-of (cluster-named clusters "strip-transient")))))
      (testing "under the spike's :main classification the top cluster is its #1"
        (is (every? #(str/ends-with? (:qn %) "/resolve-deps")
                    (:members (first main))))
        (is (= 704 (:score (first main))) "8 repos x 8 copies x 11 lines"))
      (testing "the default :min-nodes 15 drops small shapes, :min-nodes 0 keeps them"
        (is (every? #(>= (:nodes %) 15) clusters))
        (is (< (count clusters)
               (count (:clusters (xd/cross-dup {:scopes scopes :min-nodes 0} by-scope))))))
      (println "cross-dup golden: clusters" (count clusters) "main" (count main) "top 5 main:")
      (doseq [c (take 5 main)]
        (println " " (:score c) (:repos c) (:copies c) (:lines c)
                 (vec (distinct (map #(last (str/split (:qn %) #"/")) (:members c)))))))))
