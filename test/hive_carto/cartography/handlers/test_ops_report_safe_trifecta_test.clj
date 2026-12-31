;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-carto.cartography.handlers.test-ops-report-safe-trifecta-test
  "CARTO-TESTOPS-REPORT-SAFE: a failing test's :expected/:actual reach the
   run-tests answer as bounded strings, so a failure holding a fn, an atom, a
   lazy infinite seq or a huge map still serializes to JSON and reads back as
   the same data."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.handlers.test-ops :as test-ops]
            [hive-test.trifecta :refer [deftrifecta]]))

(def report-safe-failure
  "The private subject, re-bound so the trifecta can call it."
  @#'test-ops/report-safe-failure)

(def ^:private original-subject
  "The subject captured once, for mutants built on top of it: the mutation
   facet rebinds `report-safe-failure` itself."
  @#'test-ops/report-safe-failure)

(def ^:private max-chars @#'test-ops/report-value-max-chars)

(def ^:private huge-map
  (zipmap (range 50000) (repeat (apply str (repeat 64 "v")))))

(def ^:private huge-string-map
  {:blob (apply str (repeat 100000 "x"))})

(defn- json-round-trip [x]
  (json/read-str (json/write-str x) :key-fn keyword))

(defn- bounded? [s]
  (or (nil? s)
      (and (string? s)
           (<= (count s) (+ max-chars 64)))))

(defn- report-safe?
  "True when r is JSON round-trip stable and every value is a bounded string,
   an integer line or nil. Non-scalar values are rejected before any write."
  [r]
  (and (map? r)
       (every? #(or (nil? %) (string? %) (integer? %)) (vals r))
       (every? bounded? (vals (dissoc r :line)))
       (or (nil? (:line r)) (integer? (:line r)))
       (= r (json-round-trip r))))

(defn- scalar-map?
  "True when every value of r is nil, a string or an integer: the only shape
   that is safe to hand a JSON writer here (a raw mutant may carry (range))."
  [r]
  (and (map? r)
       (every? #(or (nil? %) (string? %) (integer? %)) (vals r))))

(defn- shape
  "A deterministic projection of a report-safe failure for the golden: whether
   it round-trips, each value's kind, length bound and stable prefix (object
   identity hashes are past the prefix). Raw values are named, never printed.

   A tagged literal (`#object[...]`, `#function[...]`, `#atom[...]`) keeps only
   its `#`: how an opaque object prints is the PRINTER's choice, not the
   subject's. clojure.core prints a fn as #object[clojure.core$inc ...], while
   a JVM carrying cider-nrepl overrides print-method for fns and atoms
   (#function[clojure.core/inc], #atom[...]), and the golden must agree in
   both."
  [r]
  {:round-trips? (and (scalar-map? r) (= r (json-round-trip r)))
   :fields       (into (sorted-map)
                       (map (fn [[k v]]
                              [k (cond
                                   (nil? v)     :nil
                                   (integer? v) v
                                   (string? v)  {:len-bounded? (bounded? v)
                                                 :truncated?   (boolean (re-find #"\.\.\.<truncated \d+ chars>$" v))
                                                 :prefix       (if (re-find #"^#[a-zA-Z]" v)
                                                                 "#<tagged>"
                                                                 (subs v 0 (min 14 (count v))))}
                                   :else        (str "RAW " (.getName (class v))))]))
                       r)})

(def ^:private cases
  {:fn-actual    {:type :fail :file "a_test.clj" :line 3
                  :expected '(= 1 (f)) :actual inc}
   :atom-actual  {:type :fail :file "a_test.clj" :line 4
                  :expected '(= 1 @a) :actual (atom {:n 1})}
   :infinite-seq {:type :fail :file "a_test.clj" :line 5
                  :expected '(= [] xs) :actual (range)}
   :huge-map     {:type :fail :file "a_test.clj" :line 6
                  :expected {} :actual huge-map}
   :huge-string  {:type :error :file "a_test.clj" :line 7
                  :expected nil :actual huge-string-map}
   :plain        {:type :fail :file "a_test.clj" :line 8
                  :expected '(= 1 2) :actual '(not (= 1 2)) :message "m"}})

(def ^:private gen-exotic
  (gen/one-of
   [gen/any-printable-equatable
    (gen/return inc)
    (gen/fmap atom gen/small-integer)
    (gen/return (range))
    (gen/fmap #(iterate inc %) gen/small-integer)
    (gen/fmap #(zipmap (range %) (range)) (gen/choose 0 5000))
    (gen/fmap #(apply str (repeat % "y")) (gen/choose 0 6000))]))

(def ^:private gen-failure
  (gen/hash-map :type     (gen/elements [:fail :error])
                :file     (gen/one-of [(gen/return nil) gen/string-alphanumeric])
                :line     (gen/one-of [(gen/return nil) gen/nat])
                :expected gen-exotic
                :actual   gen-exotic
                :message  (gen/one-of [(gen/return nil) gen/string])))

(deftrifecta report-safe-failure-trifecta
  #'hive-carto.cartography.handlers.test-ops-report-safe-trifecta-test/report-safe-failure
  {:golden-path "test/golden/handlers/test-ops-report-safe-failure.edn"
   :cases       cases
   :xf          shape
   :gen         gen-failure
   :pred        report-safe?
   :num-tests   200
   :mutations   [["raw-values"    (fn [m] (select-keys m [:file :line :expected :actual :message]))]
                 ["no-truncation" (fn [m] (binding [*print-length* 32 *print-level* 8]
                                            (into {} (map (fn [[k v]] [k (if (or (nil? v) (integer? v)) v (pr-str v))]))
                                                  (select-keys m [:file :line :expected :actual :message]))))]
                 ["drops-actual"  (fn [m] (dissoc (original-subject m) :actual))]
                 ["stringify-nil" (fn [m] (update-vals (original-subject m) #(if (nil? %) "nil" %)))]]})

(deftest counting-report-failures-survive-the-json-wire
  (testing "a failure holding a fn, an atom, (range) and a huge map reaches the
            tool answer through counting-report and text-result intact"
    (let [counters (atom {:test 0 :pass 0 :fail 0 :error 0})
          failures (atom [])
          report   (#'test-ops/counting-report counters failures)]
      (doseq [m (vals (into (sorted-map) cases))] (report m))
      (is (= 6 (count @failures)))
      (let [answer (common/text-result {:failures @failures})
            back   (json/read-str (:text answer) :key-fn keyword)]
        (is (= @failures (:failures back))
            "every failure reads back as the same data")
        (is (every? report-safe? (:failures back)))))))
