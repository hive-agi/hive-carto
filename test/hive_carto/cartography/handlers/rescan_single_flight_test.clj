(ns hive-carto.cartography.handlers.rescan-single-flight-test
  "Forced project-tree rescans are single-flight and cooled down ACROSS repair
   keys (an earlier bug report, PROJECT-TREE-RESCAN-STORM).

   Each ling brought a scope id that is no project in the index; every NEW id
   earned its own forced whole-workspace `scan-project-tree!`, because the
   breaker was keyed per id only. These tests drive `ensure-project-tree-fresh!`
   and `scope->dir` through a counting `*project-tree-resolver*` stub, so the
   real host tree is never touched."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.handlers.scope-expand :as scope-expand]
            [hive-dsl.result :as r]))

(defn- reset-breakers [f]
  (scope-expand/reset-repair-ledger!)
  (scope-expand/reset-rescan-gate!)
  (try (f)
       (finally
         (scope-expand/reset-repair-ledger!)
         (scope-expand/reset-rescan-gate!))))

(use-fixtures :each reset-breakers)

(defn- counting-resolver
  "A project-tree port whose id lookup always misses and whose forced scan
   counts into `scans` (after `on-scan`, a no-arg hook)."
  ([scans] (counting-resolver scans (fn [])))
  ([scans on-scan]
   (let [stubs {'hive-mcp.project.tree/query-project-by-id      (fn [_] nil)
                'hive-mcp.project.tree/maybe-scan-project-tree! (fn [& _] {:scanned false})
                'hive-mcp.project.tree/scan-project-tree!       (fn [& _]
                                                                  (swap! scans inc)
                                                                  (on-scan)
                                                                  {:roots []})}]
     (fn [sym] (get stubs sym)))))

(def ^:private unresolved (constantly false))

(defn- tmp-dir ^String []
  (str (System/getProperty "java.io.tmpdir")))

(deftest distinct-ids-inside-the-cooldown-cause-one-scan
  (let [scans (atom 0)
        ids   (mapv #(str "no-such-project-" %) (range 8))
        res   (binding [scope-expand/*project-tree-resolver* (counting-resolver scans)]
                (mapv #(scope-expand/ensure-project-tree-fresh! (tmp-dir) unresolved %) ids))]
    (is (= 1 @scans) "one forced scan for N distinct unresolvable ids")
    (is (= :project-tree/unresolved (:error (first res)))
        "the first id pays for the one scan")
    (is (every? #(= :project-tree/repair-cooling (:error %)) (rest res))
        (str "every later id is refused without scanning: " (mapv :error (rest res))))
    (is (every? #(pos? (:retry-in-ms % 0)) (rest res))
        "a cooling refusal says when to come back")))

(deftest scope->dir-storm-scans-once
  (testing "the ling-spawn path: scope->dir on N fresh unknown ids"
    (let [scans (atom 0)]
      (binding [scope-expand/*project-tree-resolver* (counting-resolver scans)]
        (doseq [id ["gu03-auth-password" "fmt-precompile" "clj-stdin" "ip9-x"]]
          (is (nil? (scope-expand/scope->dir id)))))
      (is (= 1 @scans)))))

(deftest concurrent-callers-cause-one-scan
  (let [scans   (atom 0)
        entered (promise)
        release (promise)
        on-scan (fn [] (deliver entered true) (deref release 5000 nil))
        n       6]
    (binding [scope-expand/*project-tree-resolver* (counting-resolver scans on-scan)]
      (let [first-call (future (scope-expand/ensure-project-tree-fresh!
                                (tmp-dir) unresolved "concurrent-0"))
            _          (is (true? (deref entered 5000 false)) "the first scan started")
            others     (mapv #(future (scope-expand/ensure-project-tree-fresh!
                                       (tmp-dir) unresolved (str "concurrent-" %)))
                             (range 1 n))
            refused    (mapv #(deref % 5000 ::timeout) others)]
        (testing "callers arriving while a scan is in flight do not scan or wait"
          (is (every? #(= :project-tree/repair-cooling (:error %)) refused)
              (str "in-flight callers: " (mapv :error refused)))
          (is (= 1 @scans)))
        (deliver release true)
        (is (= :project-tree/unresolved (:error (deref first-call 5000 ::timeout))))
        (is (= 1 @scans) "exactly one scan for concurrent callers")
        (is (false? (:in-flight? (scope-expand/rescan-gate-snapshot)))
            "the slot is released once the scan returns")))))

(deftest a-throwing-scan-releases-the-slot
  (let [res (binding [scope-expand/*project-tree-resolver*
                      (fn [sym]
                        (case sym
                          hive-mcp.project.tree/maybe-scan-project-tree! (fn [& _] nil)
                          hive-mcp.project.tree/scan-project-tree! (fn [& _] (throw (ex-info "boom" {})))
                          nil))]
              (scope-expand/ensure-project-tree-fresh! (tmp-dir) unresolved "thrower"))]
    (is (r/err? res))
    (is (false? (:in-flight? (scope-expand/rescan-gate-snapshot))))))

(deftest per-key-breaker-still-opens
  (testing "with the global cooldown cleared between calls, one key still
            abandons after 3 attempts"
    (let [scans (atom 0)
          res   (binding [scope-expand/*project-tree-resolver* (counting-resolver scans)]
                  (vec (for [_ (range 5)]
                         (do (scope-expand/reset-rescan-gate!)
                             ;; step past the per-key cooldown
                             (swap! @#'scope-expand/repair-ledger
                                    update "same-key"
                                    #(when % (update % :last-ms - 3600000)))
                             (scope-expand/ensure-project-tree-fresh!
                              (tmp-dir) unresolved "same-key")))))]
      (is (= 3 @scans))
      (is (= [:project-tree/unresolved :project-tree/unresolved :project-tree/unresolved
              :project-tree/repair-abandoned :project-tree/repair-abandoned]
             (mapv :error res))))))

(deftest a-refused-key-does-not-spend-the-global-slot
  (testing "a key whose own breaker is open must not start the global cooldown"
    (let [scans (atom 0)]
      (swap! @#'scope-expand/repair-ledger assoc "dead-key"
             {:attempts 3 :last-ms 0})
      (binding [scope-expand/*project-tree-resolver* (counting-resolver scans)]
        (is (= :project-tree/repair-abandoned
               (:error (scope-expand/ensure-project-tree-fresh! (tmp-dir) unresolved "dead-key"))))
        (is (= :project-tree/unresolved
               (:error (scope-expand/ensure-project-tree-fresh! (tmp-dir) unresolved "live-key")))))
      (is (= 1 @scans)))))

(deftest resolved-predicate-never-scans
  (let [scans (atom 0)]
    (binding [scope-expand/*project-tree-resolver* (counting-resolver scans)]
      (is (= :fresh (:ok (scope-expand/ensure-project-tree-fresh!
                          (tmp-dir) (constantly true) "known")))))
    (is (zero? @scans))
    (is (nil? (:last-ms (scope-expand/rescan-gate-snapshot))))))
