;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.read-heal-trifecta-test
  "Stale-on-read self-heal: `heal-plan` (pure, trifecta) picks the cited,
   not-in-flight files; `maybe-heal!` (stub ports) kicks exactly one
   background sync and marks the answer."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.read-heal :as heal]))

(def gen-file (gen/elements ["/r/src/a.clj" "/r/src/b.clj" "/r/src/c.clj"]))
(def gen-rel  (gen/elements ["src/a.clj" "src/b.clj" "src/z.clj"]))

(def gen-args
  (gen/let [named  (gen/vector gen-rel 0 3)
            files  (gen/vector gen-file 0 3)
            flight (gen/vector gen-file 0 2)]
    ["s" (when (seq named) {:stale-files named}) files
     (into #{} (map #(vector "s" %)) flight)]))

(deftrifecta heal-plan
  hive-carto.cartography.read-heal/heal-plan
  {:golden-path "test/golden/carto/read-heal-plan.edn"
   :apply?      true
   :cases
   {:stale-cited   ["s" {:stale-files ["src/a.clj"]} ["/r/src/a.clj"] #{}]
    :not-cited     ["s" {:stale-files ["src/b.clj"]} ["/r/src/a.clj"] #{}]
    :in-flight     ["s" {:stale-files ["src/a.clj"]} ["/r/src/a.clj"] #{["s" "/r/src/a.clj"]}]
    :nil-marker    ["s" nil ["/r/src/a.clj"] #{}]
    :dedupe        ["s" {:stale-files ["src/a.clj"]} ["/r/src/a.clj" "/r/src/a.clj"] #{}]}
   :gen       gen-args
   :pred      vector?
   :num-tests 200
   :mutations
   [["ignore-in-flight" (fn [s m fs _] (heal/heal-plan s m fs #{}))]
    ["ignore-marker"    (fn [s _ fs fl] (vec (distinct (remove #(contains? fl [s %]) fs))))]
    ["never"            (fn [_ _ _ _] [])]]})

(defspec plan-never-includes-in-flight 200
  (prop/for-all [[s m fs fl] gen-args]
    (not-any? #(contains? fl [s %]) (heal/heal-plan s m fs fl))))

(defn- ports [report calls]
  {:report-fn (constantly report)
   :root-fn   (constantly "/r")
   :sync-fn   (fn [p] (swap! calls conj p))})

(defn- await-calls [calls n]
  (loop [i 0]
    (when (and (< (count @calls) n) (< i 100))
      (Thread/sleep 20) (recur (inc i)))))

(deftest maybe-heal-kicks-one-sync
  (testing "a stale cited file kicks a background sync of exactly that file"
    (let [calls (atom [])
          r     (heal/maybe-heal! (ports {:files-changed 1
                                          :stale-files [{:file "/r/src/q1.clj" :change :modified}]}
                                         calls)
                                  "s-q1" ["/r/src/q1.clj"])]
      (await-calls calls 1)
      (is (= {:files ["src/q1.clj"] :kicked? true} r))
      (is (= [{:scope "s-q1" :paths ["/r/src/q1.clj"]}] @calls))))
  (testing "a clean scope is not annotated and syncs nothing"
    (let [calls (atom [])]
      (is (nil? (heal/maybe-heal! (ports {:files-changed 0} calls) "s-q2" ["/r/src/a.clj"])))
      (is (= [] @calls))))
  (testing "a change elsewhere in the scope does not mark this answer"
    (let [calls (atom [])]
      (is (nil? (heal/maybe-heal! (ports {:files-changed 1
                                          :stale-files [{:file "/r/src/other.clj" :change :modified}]}
                                         calls)
                                  "s-q3" ["/r/src/a.clj"])))
      (is (= [] @calls))))
  (testing "a throwing probe leaves the answer unannotated"
    (is (nil? (heal/maybe-heal! {:report-fn (fn [_] (throw (ex-info "x" {})))
                                 :root-fn (constantly "/r") :sync-fn identity}
                                "s-q4" ["/r/src/a.clj"])))))
