;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.findings-diff-trifecta-test
  "Trifecta for `findings/diff-findings` — only NEW detector rows reach the
   FindingSink, capped top-N by confidence, and a first run is a silent
   baseline. Plus the sink port: emit! skips empty batches and survives a
   throwing sink."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.detectors.findings :as findings]))

(defn- row [qn line conf] {:qn qn :file "src/a.clj" :line line :confidence conf})

(def r1 (row "a/x" 1 0.9))
(def r2 (row "a/y" 2 0.5))
(def r3 (row "a/z" 3 0.7))

(defn- keys-of [& rows] (into #{} (map #(findings/finding-key :dead-code %)) rows))

(def gen-row
  (gen/let [qn   (gen/elements ["a/x" "a/y" "a/z" "b/w"])
            line (gen/choose 1 5)
            conf (gen/double* {:min 0.0 :max 1.0 :NaN? false :infinite? false})]
    (row qn line conf)))

(def gen-args
  (gen/let [prev  (gen/one-of [(gen/return nil)
                               (gen/fmap #(apply keys-of %) (gen/vector gen-row 0 6))])
            rows  (gen/vector gen-row 0 8)
            top-n (gen/choose 0 4)]
    [:dead-code prev rows top-n]))

(deftrifecta diff-findings
  hive-carto.cartography.detectors.findings/diff-findings
  {:golden-path "test/golden/carto/findings-diff.edn"
   :apply?      true
   :cases
   {:baseline      [:dead-code nil [r1 r2] 5]
    :all-persist   [:dead-code (keys-of r1 r2) [r1 r2] 5]
    :one-new       [:dead-code (keys-of r1) [r1 r2] 5]
    :ranked-capped [:dead-code #{} [r2 r1 r3] 2]
    :zero-cap      [:dead-code #{} [r1] 0]
    :gone-finding  [:dead-code (keys-of r1 r2) [r2] 5]}
   :gen       gen-args
   :pred      (fn [{:keys [new seen]}] (and (vector? new) (set? seen)))
   :num-tests 200
   :mutations
   [["no-baseline"
     (fn [k prev rows n]
       {:new (vec (take n (remove #(contains? (or prev #{}) (findings/finding-key k %)) rows)))
        :seen (into #{} (map #(findings/finding-key k %)) rows)
        :baseline? false})]
    ["report-persisting"
     (fn [k _prev rows n]
       {:new (vec (take n rows)) :seen (into #{} (map #(findings/finding-key k %)) rows)
        :baseline? false})]
    ["no-cap"
     (fn [k prev rows n]
       (assoc (findings/diff-findings k prev rows n)
              :new (vec (remove #(contains? (or prev #{}) (findings/finding-key k %)) rows))))]]})

(defspec new-findings-are-never-previously-seen 200
  (prop/for-all [[k prev rows n] gen-args]
    (let [{:keys [new]} (findings/diff-findings k prev rows n)]
      (and (<= (count new) n)
           (not-any? #(contains? (or prev #{}) (findings/finding-key k %)) new)
           (= new (vec (sort-by #(- (:confidence %)) new)))))))

(defspec seen-is-exactly-current-keys 200
  (prop/for-all [[k prev rows n] gen-args]
    (= (:seen (findings/diff-findings k prev rows n))
       (into #{} (map #(findings/finding-key k %)) rows))))

(defrecord RecordingSink [log]
  findings/FindingSink
  (accept-findings! [_ batch] (swap! log conj batch)))

(defrecord ThrowingSink []
  findings/FindingSink
  (accept-findings! [_ _] (throw (ex-info "boom" {}))))

(deftest emit-goes-through-the-port
  (let [log (atom [])
        old (findings/current-sink)]
    (try
      (findings/set-sink! (->RecordingSink log))
      (testing "empty batch never reaches the sink"
        (findings/emit! {:scope "s" :detector :dead-code :findings []})
        (is (= [] @log)))
      (testing "non-empty batch is delivered"
        (findings/emit! {:scope "s" :detector :dead-code :findings [r1]})
        (is (= [[r1]] (map :findings @log))))
      (testing "a throwing sink is swallowed"
        (findings/set-sink! (->ThrowingSink))
        (is (nil? (findings/emit! {:scope "s" :detector :dead-code :findings [r1]}))))
      (finally (findings/set-sink! old)))))
