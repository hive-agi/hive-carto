(ns hive-carto.cartography.handlers.project-tree-host-present-test
  "The workspace fan-out tests cannot reach `scan-project-tree!` even when the
   resolver WOULD find it.

   The pollution only fires host-present: with hive-mcp on the classpath the
   default `*project-tree-resolver*` finds `hive-mcp.project.tree`, and the
   fan-out used to rescan the GLOBAL tree on a temp fixture. Two fan-out test
   namespaces are pinned, core-test and workspace-members-test, each run whole
   through its own fixtures. Two proofs:

     synthetic host  The resolver's ROOT is set to one that finds a recording
                     tripwire for every project-tree fn, on any classpath. No
                     tripwire may fire. The fan-out tests run WITHOUT their
                     fixture must fire it, so the wire is live.
     real host       Only when `hive-mcp.project.tree` really resolves (the
                     local.deps.edn classpath): the real mutating vars are
                     swapped for recorders and the tests run under the DEFAULT
                     resolver. No recorder may fire and the real tree's roots
                     and hive descendants may not change. Without the fixture
                     the same fan-out tests reach the real scan var."
  (:require [clojure.test :as t :refer [deftest is testing]]
            [hive-carto.cartography.handlers.common :refer [try-resolve]]
            [hive-carto.cartography.handlers.core-test]
            [hive-carto.cartography.handlers.scope-expand :as scope-expand]
            [hive-carto.cartography.workspace-members-test]))

(def ^:private tree-syms
  #{'hive-mcp.project.tree/query-project-by-id
    'hive-mcp.project.tree/maybe-scan-project-tree!
    'hive-mcp.project.tree/scan-project-tree!
    'hive-mcp.project.tree/get-descendant-scopes})

(def ^:private scan-sym 'hive-mcp.project.tree/scan-project-tree!)

(def ^:private fanout-nses
  '[hive-carto.cartography.handlers.core-test
    hive-carto.cartography.workspace-members-test])

(def ^:private bare-fanout-syms
  "core-test's tests that hand an existing workspace dir to the fan-out. Abs
   paths only, so running them bare never touches the repair breaker, and
   core-test's fixture holds no state these bodies need."
  '[workspace-scope-expands-to-descendants
    workspace-fanout-skips-non-clojure-descendants
    umbrella-project-type-expands-like-a-workspace])

(defn- test-vars-of [ns-sym]
  (->> (ns-interns ns-sym)
       vals
       (filter (comp :test meta))
       (sort-by (comp :line meta))))

(defn- run-with-fixtures
  "Run every test var of `fanout-nses`, each through its own ns fixtures, with
   the report counters isolated. -> {ns-sym counters}."
  []
  (into {}
        (for [n fanout-nses]
          [n (binding [t/*report-counters* (ref t/*initial-report-counters*)]
               (t/test-vars (test-vars-of n))
               @t/*report-counters*)])))

(defn- run-bare-fanout!
  "Run the fan-out test bodies WITHOUT core-test's fixture, counters isolated."
  []
  (binding [t/*report-counters* (ref t/*initial-report-counters*)]
    (doseq [s bare-fanout-syms]
      ((:test (meta (ns-resolve 'hive-carto.cartography.handlers.core-test s)))))))

(defn- assert-green [by-ns label]
  (doseq [[n c] by-ns]
    (is (pos? (:test c)) (str n " ran no tests"))
    (is (zero? (+ (:fail c) (:error c))) (str n " failed " label ": " c))))

(defn- tripwire-resolver
  "Finds every project-tree fn, as a recorder into `calls`. The descendant
   lookup misses, so a fan-out that reached the tree would go on to scan."
  [calls]
  (fn [sym]
    (when (tree-syms sym)
      (fn [& _]
        (swap! calls conj sym)
        (case (name sym)
          "get-descendant-scopes" []
          "query-project-by-id"   nil
          {:roots []})))))

(deftest fanout-never-reaches-a-present-host-tree
  (let [calls (atom [])]
    (with-redefs [scope-expand/*project-tree-resolver* (tripwire-resolver calls)]
      (testing "the resolver root finds scan-project-tree! (host present)"
        (is (fn? (scope-expand/*project-tree-resolver* scan-sym))))
      (testing "every fan-out test, through its fixtures, touches no tree fn"
        (assert-green (run-with-fixtures) "under a present host")
        (is (= [] @calls)
            (str "a fan-out test reached the project tree: " (frequencies @calls))))
      (testing "mutant: the fan-out tests without the fixture reach the scan"
        (reset! calls [])
        (run-bare-fanout!)
        (is (some #{scan-sym} @calls)
            "tripwire never fired: the proof above would pass vacuously")))))

(defn- real-tree-snapshot []
  {:roots (some-> (try-resolve 'hive-mcp.project.tree/get-cached-tree)
                  (apply [])
                  :roots
                  vec)
   :hive  (some-> (try-resolve 'hive-mcp.project.tree/get-descendant-scopes)
                  (apply ["hive"])
                  count)})

(deftest fanout-never-reaches-the-real-host-tree
  (if-let [scan-v (try-resolve scan-sym)]
    (let [maybe-v (try-resolve 'hive-mcp.project.tree/maybe-scan-project-tree!)
          calls   (atom [])
          before  (real-tree-snapshot)]
      (testing "the DEFAULT resolver finds the real scan-project-tree!"
        (is (= scan-v (scope-expand/*project-tree-resolver* scan-sym))))
      (with-redefs-fn {scan-v  (fn [& args] (swap! calls conj [:scan args]) {:roots []})
                       maybe-v (fn [& args] (swap! calls conj [:maybe args]) {:scanned false})}
        (fn []
          (testing "every fan-out test, host present, touches no mutating tree fn"
            (assert-green (run-with-fixtures) "host-present")
            (is (= [] @calls)
                (str "a fan-out test reached the real project tree: " @calls)))
          (testing "mutant: without the fixture the fan-out reaches the real scan var"
            (reset! calls [])
            (run-bare-fanout!)
            (is (some #(= :scan (first %)) @calls)
                "recorder never fired: the proof above would pass vacuously"))))
      (is (= before (real-tree-snapshot))
          "the real project tree changed across the fan-out test run"))
    (println "project-tree-host-present-test: hive-mcp.project.tree is not on"
             "this classpath; the real-host proof needs local.deps.edn")))
