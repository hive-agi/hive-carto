(ns hive-carto.cartography.handlers.fn-edge-counts-trifecta-test
  "`carto fn` must not report 0 callers where `carto_callers` finds edges
   (an earlier bug report: fn 0 vs callers 23 on
   hive-carto.cartography.config/canonical-project-id)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.handlers.queries :as q]
            [hive-test.trifecta :refer [deftrifecta]]))

(def kg-zero {:function "a/f" :callers 0 :callees 0 :markdown "## a/f\n\n"})
(def kg-two  {:function "a/f" :callers 2 :callees 1 :markdown "## a/f\n\n"})
(def rows-3  [{:qn "b/x"} {:qn "c/y"} {:qn "c/y"} {:qn "d/z"}])
(def rows-1  [{:qn "e/w"}])

(def inputs
  [[kg-zero nil nil]
   [kg-zero [] []]
   [kg-zero rows-3 rows-1]
   [kg-two rows-1 nil]
   [kg-two rows-3 rows-1]
   [kg-two [] rows-3]])

(defn counts
  "The reconciled counts and their source, for one [result callers callees]."
  [inp]
  (select-keys (apply q/reconcile-edge-counts inp) [:callers :callees :edge-source]))

(deftrifecta reconcile-edge-counts
  hive-carto.cartography.handlers.fn-edge-counts-trifecta-test/counts
  {:golden-path "test/golden/cartography/handlers/fn-edge-counts.edn"
   :cases       (into {} (map-indexed (fn [i inp] [(str "case-" i) inp])) inputs)
   :gen         (gen/elements inputs)
   :pred        (fn [{:keys [callers callees]}] (and (nat-int? callers) (nat-int? callees)))
   :num-tests   50
   :mutations   [["kg-only"    (fn [[r _ _]] {:callers (:callers r) :callees (:callees r)
                                              :edge-source {:callers :kg :callees :kg}})]
                 ["no-dedupe"  (fn [[r cs es]] {:callers (max (:callers r) (count cs))
                                                :callees (max (:callees r) (count es))
                                                :edge-source {:callers :kg :callees :kg}})]]})

(deftest fn-never-reports-zero-where-call-edges-exist
  (let [out (q/reconcile-edge-counts kg-zero rows-3 rows-1)]
    (testing "the measured defect: KG traverse 0, call-edge index non-zero"
      (is (= 3 (:callers out)) "distinct caller qns")
      (is (= 1 (:callees out)))
      (is (= {:callers :call-edges :callees :call-edges} (:edge-source out))))
    (testing "the qns the count rests on are shown"
      (is (str/includes? (:markdown out) "### Callers (3, call-edge index)"))
      (is (str/includes? (:markdown out) "- d/z"))))
  (testing "a KG count at least as large is kept, markdown untouched"
    (let [out (q/reconcile-edge-counts kg-two rows-1 nil)]
      (is (= 2 (:callers out)))
      (is (= :kg (get-in out [:edge-source :callers])))
      (is (= (:markdown kg-two) (:markdown out))))))
