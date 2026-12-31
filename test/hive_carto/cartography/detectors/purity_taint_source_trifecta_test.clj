;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.purity-taint-source-trifecta-test
  "Trifecta for purity-taint's source-derived taint edges (kanban 20260808005837).

   Measured defect: the detector returned 0 tainted qns on EVERY scope. Its
   impure-roots vocabulary keys on clojure.core/* and java.*, but the edge graph
   came only from KG :depends-on, which holds edges solely between INDEXED
   forms. Measured on hive-carto: 5000 rows, 6106 edges, 0 of 3581 callees
   matched an impure root. The forward BFS could not reach a taint source from
   any qn, so 0 findings meant 'cannot see effects', not 'no effects'.

   `call-graph->effect-edges` gets the trifecta. `source-effect-edges` gets
   stubbed deftests - the one that matters asserts it THROWS rather than
   returning no edges when clj-kondo is unavailable."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.scan.kondo-data :as kd]
            [hive-carto.cartography.detectors.purity-taint :as pt]))

;; =============================================================================
;; Generators - kondo :call-graph row shape
;; =============================================================================

(def ^:private gen-callee
  (gen/elements [["clojure.core" "swap!"] ["clojure.core" "reset!"]
                 ["clojure.core" "atom"] ["clojure.core" "println"]
                 ["clojure.core" "map"] ["clojure.core" "into"]
                 ["acme.util" "helper"] ["java.lang.Thread" "sleep"]]))

(def ^:private gen-row
  (gen/let [[cns cfn] gen-callee
            caller    (gen/elements ["f" "g" "h"])
            drop-k    (gen/elements [nil :caller-fn :callee-ns])]
    (cond-> {:caller-ns "acme.core" :caller-fn caller
             :callee-ns cns :callee-fn cfn}
      drop-k (assoc drop-k nil))))

(def ^:private gen-args (gen/tuple (gen/vector gen-row 0 12)))

(defn- row [cns cfn] {:caller-ns "acme.core" :caller-fn "f"
                      :callee-ns cns :callee-fn cfn})

;; =============================================================================
;; The pure projection
;; =============================================================================

(deftrifecta call-graph->effect-edges
  hive-carto.cartography.detectors.purity-taint/call-graph->effect-edges
  {:golden-path "test/golden/carto/purity-taint-effect-edges.edn"
   :apply?      true
   :cases
   {:empty              [[]]
    :pure-callee-only   [[(row "clojure.core" "map") (row "acme.util" "helper")]]
    :state-root         [[(row "clojure.core" "swap!")]]
    :io-root            [[(row "clojure.core" "println")]]
    :mixed              [[(row "clojure.core" "map")
                          (row "clojure.core" "reset!")
                          (row "acme.util" "helper")]]
    ;; Same caller, two distinct roots - both edges must survive.
    :two-roots-one-caller [[(row "clojure.core" "swap!") (row "clojure.core" "println")]]
    :missing-caller-fn  [[(assoc (row "clojure.core" "swap!") :caller-fn nil)]]
    :missing-callee-ns  [[(assoc (row "clojure.core" "swap!") :callee-ns nil)]]}
   :gen       gen-args
   :pred      vector?
   :num-tests 300
   :mutations
   [;; Emit an edge for EVERY call, not just impure roots. Every downstream qn
    ;; would then look tainted - killed by :pure-callee-only.
    ["no-root-filter"
     (fn [cg] (into [] (keep (fn [{:keys [caller-ns caller-fn callee-ns callee-fn]}]
                               (when (and caller-ns caller-fn callee-ns callee-fn)
                                 [(str caller-ns "/" caller-fn)
                                  (str callee-ns "/" callee-fn)]))) cg))]
    ;; Match on the bare fn name, ignoring the namespace: acme.util/swap! would
    ;; be treated as clojure.core/swap!.
    ["name-only-match"
     (fn [cg] (into [] (keep (fn [{:keys [caller-ns caller-fn callee-fn]}]
                               (when (and caller-ns caller-fn callee-fn)
                                 (when (pt/effect-of-callee (str "clojure.core/" callee-fn))
                                   [(str caller-ns "/" caller-fn)
                                    (str "clojure.core/" callee-fn)])))) cg))]
    ;; Drop the nil guard - produces "acme.core/null" style qns.
    ["no-nil-guard"
     (fn [cg] (into [] (keep (fn [{:keys [caller-ns caller-fn callee-ns callee-fn]}]
                               (let [callee (str callee-ns "/" callee-fn)]
                                 (when (pt/effect-of-callee callee)
                                   [(str caller-ns "/" caller-fn) callee])))) cg))]
    ["always-empty" (fn [_] [])]]})

;; =============================================================================
;; The boundary - an unavailable analyzer must NOT read as "no effects"
;; =============================================================================

(deftest source-analysis-unavailable-throws
  (testing "clj-kondo missing must throw, never yield zero edges

   A detector that cannot SEE effects must not report their absence. Returning
   [] here is what made every scope score 100% pure for the life of the
   detector, and it is indistinguishable from a genuinely clean scope."
    (with-redefs [kd/resolve-for-files
                  (constantly {:error :analysis/kondo-unavailable
                               :message "clj-kondo.core not on classpath"})]
      (let [ex (is (thrown? clojure.lang.ExceptionInfo
                            (pt/source-effect-edges [{:qn "a/b" :file "/tmp/a.clj"}])))]
        (is (= :purity-taint/source-analysis-unavailable (:error (ex-data ex))))
        (is (= :analysis/kondo-unavailable (:cause (ex-data ex))))))))

(deftest source-analysis-failure-throws
  (testing "a kondo run that errors also throws rather than degrading silently"
    (with-redefs [kd/resolve-for-files
                  (constantly {:error :analysis/kondo-failed :message "boom"})]
      (is (thrown? clojure.lang.ExceptionInfo
                   (pt/source-effect-edges [{:qn "a/b" :file "/tmp/a.clj"}]))))))

(deftest source-effect-edges-projects-roots
  (testing "a successful analysis yields exactly the impure-root edges"
    (with-redefs [kd/resolve-for-files
                  (constantly {:call-graph [(row "clojure.core" "swap!")
                                            (row "clojure.core" "map")
                                            (row "acme.util" "helper")]})]
      (is (= [["acme.core/f" "clojure.core/swap!"]]
             (pt/source-effect-edges [{:qn "acme.core/f" :file "/tmp/a.clj"}]))))))

(deftest files-are-deduped-and-nil-safe
  (testing "rows without :file contribute no file; duplicates collapse"
    (let [seen (atom nil)]
      (with-redefs [kd/resolve-for-files (fn [{:keys [files]}]
                                           (reset! seen files)
                                           {:call-graph []})]
        (pt/source-effect-edges [{:file "/tmp/a.clj"} {:file "/tmp/a.clj"}
                                 {:file "/tmp/b.clj"} {:qn "no/file"}])
        (is (= ["/tmp/a.clj" "/tmp/b.clj"] @seen))))))

;; =============================================================================
;; Regression: the empty result must not pass for the wrong reason
;; =============================================================================

(deftest a-known-impure-fixture-is-tagged
  (testing "the end-to-end pipeline tags a defn that calls swap!

   Locks the actual defect. Before the source-edge collector, this scope
   produced 0 findings and any empty-assertion passed for the wrong reason."
    (let [rows [{:qn "acme.core/mutate!" :file "/tmp/acme.clj" :line 1}
                {:qn "acme.core/pure-add" :file "/tmp/acme.clj" :line 9}]]
      (with-redefs [pt/enumerate-rows (constantly rows)
                    pt/build-call-edges (constantly [])
                    kd/resolve-for-files
                    (constantly {:call-graph
                                 [{:caller-ns "acme.core" :caller-fn "mutate!"
                                   :callee-ns "clojure.core" :callee-fn "swap!"}
                                  {:caller-ns "acme.core" :caller-fn "pure-add"
                                   :callee-ns "clojure.core" :callee-fn "+"}]})]
        (let [res  (pt/run-fn {:scope "acme"})
              byqn (into {} (map (juxt :qn identity)) res)]
          (is (= 1 (count res)) "exactly the impure defn is reported")
          (is (= #{:state} (:effect-set (byqn "acme.core/mutate!"))))
          (is (= 1.0 (:confidence (byqn "acme.core/mutate!"))) "direct call")
          (is (nil? (byqn "acme.core/pure-add")) "a pure defn stays unreported"))))))

(deftest transitive-taint-still-flows-through-the-kg-graph
  (testing "source edges seed the BFS; KG edges carry it transitively

   caller -> middle comes from the KG; middle -> swap! comes from source. The
   caller must be tagged at 0.95 (transitive), the middle at 1.0 (direct)."
    (let [rows [{:qn "acme.core/caller" :file "/tmp/acme.clj" :line 1}
                {:qn "acme.core/middle" :file "/tmp/acme.clj" :line 5}]]
      (with-redefs [pt/enumerate-rows (constantly rows)
                    pt/build-call-edges (constantly [["acme.core/caller" "acme.core/middle"]])
                    kd/resolve-for-files
                    (constantly {:call-graph
                                 [{:caller-ns "acme.core" :caller-fn "middle"
                                   :callee-ns "clojure.core" :callee-fn "swap!"}]})]
        (let [byqn (into {} (map (juxt :qn identity)) (pt/run-fn {:scope "acme"}))]
          (is (= 1.0 (:confidence (byqn "acme.core/middle"))))
          (is (= 0.95 (:confidence (byqn "acme.core/caller"))))
          (is (= #{:state} (:effect-set (byqn "acme.core/caller")))))))))
