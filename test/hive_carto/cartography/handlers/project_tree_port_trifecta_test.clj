(ns hive-carto.cartography.handlers.project-tree-port-trifecta-test
  "The workspace fan-out reaches the host project tree ONLY through
   `scope-expand/*project-tree-resolver*`.

   With hive-mcp on the classpath, the fan-out tests used to call the real
   `scan-project-tree!` on a temp fixture. That replaced the global 142-project
   tree with a 2-project fixture tree, registered the fixture configs, and
   persisted ws-test-* entities to DataScript for every later test. Binding the
   port must make that path unreachable: a recording stub sees every
   project-tree lookup, and its scan never touches the real tree."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.handlers.scope-expand :as scope-expand]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn- workspace-fixture
  "Temp workspace with `n` Clojure children. Returns its absolute path."
  ^String [n]
  (let [root  (.toFile (java.nio.file.Files/createTempDirectory
                        "carto-port-fixture-"
                        (make-array java.nio.file.attribute.FileAttribute 0)))
        ws-id (str "ws-port-" (.getName root))]
    (spit (java.io.File. root ".hive-project.edn")
          (pr-str {:project-id ws-id :type :workspace}))
    (doseq [i (range n)]
      (let [d (doto (java.io.File. root (str "child-" i)) (.mkdirs))]
        (spit (java.io.File. d ".hive-project.edn")
              (pr-str {:project-id (str ws-id "-child-" i) :parent ws-id
                       :language :clojure}))))
    (.getAbsolutePath root)))

(defn fanout-through-port
  "Expand a fresh `n`-child workspace with a recording project-tree port whose
   descendant lookup misses (forcing the scan branch) and whose scan only
   records. -> {:children n' :scan-via-port? bool}."
  [n]
  (let [ws    (workspace-fixture n)
        seen  (atom #{})
        stubs {'hive-mcp.project.tree/get-descendant-scopes (fn [_] [])
               'hive-mcp.project.tree/scan-project-tree!    (fn [& _] {:roots []})}
        res   (binding [scope-expand/*project-tree-resolver*
                        (fn [sym] (swap! seen conj sym) (get stubs sym))]
                (scope-expand/expand-workspace-scope ws))]
    {:children       (count res)
     :scan-via-port? (contains? @seen 'hive-mcp.project.tree/scan-project-tree!)}))

(deftrifecta fanout-reaches-tree-only-through-port
  hive-carto.cartography.handlers.project-tree-port-trifecta-test/fanout-through-port
  {:golden-path "test/golden/hive-carto/project-tree-port.edn"
   :cases       {:one 1 :two 2 :three 3}
   :gen         (gen/choose 1 3)
   :pred        #(and (true? (:scan-via-port? %)) (pos? (:children %)))
   :num-tests   5
   :mutations   [["port-bypassed (pre-fix)"
                  (fn [n] {:children n :scan-via-port? false})]]})

(deftest nil-port-still-fans-out-from-disk
  (let [ws (workspace-fixture 2)]
    (is (= 2 (count (binding [scope-expand/*project-tree-resolver* (constantly nil)]
                      (scope-expand/expand-workspace-scope ws)))))))
