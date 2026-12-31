(ns hive-carto.cartography.scan.reconcile-snippets-test
  "Gating contract for the post-scan SNIPPET sweep.

   The retraction itself is covered by reconcile-entries-test; these tests pin
   what the scan path decides: which namespaces are eligible, and every
   condition under which the sweep must not run at all (no-nuke)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.reconcile :as reconcile]
            [hive-carto.cartography.scan.result :as result]))

(def ^:private project-id "reconcile-snippets-test")

(defn- run!*
  "Invoke reconcile-snippets! with retraction stubbed. Returns
   {:result n :calls [[project-id ns->keep-qns] ...]}."
  [params]
  (let [calls (atom [])]
    (with-redefs [carto-config/reconcile-on-scan?
                  (constantly (get params :reconcile-on-scan? true))
                  reconcile/retract-stale-by-ns!
                  (fn [pid ns->keep]
                    (swap! calls conj [pid ns->keep])
                    {:retracted 4 :retracted-ids ["a" "b" "c" "d"]})]
      {:result (result/reconcile-snippets! (dissoc params :reconcile-on-scan?))
       :calls  @calls})))

(deftest qns->ns-index-groups-by-namespace
  (testing "qualified names group under their namespace; unqualified are dropped"
    (is (= {"a.b" #{"a.b/one" "a.b/two"}
            "c.d" #{"c.d/three"}}
           (result/qns->ns-index ["a.b/one" "a.b/two" "c.d/three" "bare"])))
    (is (= {} (result/qns->ns-index [])))
    (is (= {} (result/qns->ns-index ["nothing-qualified"]))))
  (testing "a name whose only slash is leading is not a namespace"
    (is (= {} (result/qns->ns-index ["/leading"])))))

(deftest sweeps-only-the-namespaces-the-scan-reindexed
  (testing "the keep-set the scan wrote becomes the eligible namespace set"
    (let [{:keys [result calls]}
          (run!* {:project-id project-id
                  :keep-qns   ["x.y/alpha" "x.y/beta" "z.w/gamma"]})]
      (is (= 4 result) "returns the retracted count")
      (is (= 1 (count calls)))
      (is (= [project-id {"x.y" #{"x.y/alpha" "x.y/beta"}
                          "z.w" #{"z.w/gamma"}}]
             (first calls))
          "a namespace absent from keep-qns is never handed to the sweep"))))

(deftest no-nuke-gates
  (testing "heap-aborted scan never sweeps"
    (let [{:keys [result calls]} (run!* {:project-id project-id
                                         :keep-qns   ["x.y/alpha"]
                                         :aborted?   true})]
      (is (zero? result))
      (is (empty? calls))))

  (testing "incomplete write never sweeps"
    (let [{:keys [result calls]} (run!* {:project-id project-id
                                         :keep-qns   ["x.y/alpha"]
                                         :write-ok?  false})]
      (is (zero? result))
      (is (empty? calls))))

  (testing "empty keep-set never sweeps — it cannot be authoritative"
    (let [{:keys [result calls]} (run!* {:project-id project-id :keep-qns []})]
      (is (zero? result))
      (is (empty? calls))))

  (testing "reconcile disabled by config never sweeps"
    (let [{:keys [result calls]} (run!* {:project-id           project-id
                                         :keep-qns             ["x.y/alpha"]
                                         :reconcile-on-scan?   false})]
      (is (zero? result))
      (is (empty? calls))))

  (testing "write-ok? defaults to true so callers that omit it still sweep"
    (let [{:keys [calls]} (run!* {:project-id project-id
                                  :keep-qns   ["x.y/alpha"]})]
      (is (= 1 (count calls))))))

(deftest retraction-failure-is-absorbed
  (testing "a throwing snippet store yields 0, never an escaping exception"
    (with-redefs [carto-config/reconcile-on-scan? (constantly true)
                  reconcile/retract-stale-by-ns!
                  (fn [_ _] (throw (ex-info "store down" {})))]
      (is (zero? (result/reconcile-snippets!
                  {:project-id project-id :keep-qns ["x.y/alpha"]}))))))
