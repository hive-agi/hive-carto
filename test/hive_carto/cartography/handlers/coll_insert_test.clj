;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.coll-insert-test
  "`carto coll-insert`: add one element to a collection literal inside a
   named top-level form without retyping the form."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-dsl.result :as r]
            [rewrite-clj.zip :as z]
            [hive-carto.cartography.capability :as capability]
            [hive-carto.cartography.handlers.coll-insert :as ci]
            [hive-carto.cartography.handlers.raw-splice :as raw-splice]
            [hive-carto.cartography.op-schemas :as op-schemas]
            [hive-carto.cartography.tools :as tools]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private src
  (str "(ns demo)\n\n"
       ";; keep me\n"
       "(def ^:private cases\n  \"doc\"\n  {:a [1 2]\n   :deps {:x 1}\n   :lines [:one\n           :two]})\n\n"
       "(def s #{:p})\n(def e [])\n(defn f [] (+ 1 2))\n"))

(defn- value-at [source nm path]
  (let [root (z/of-string source)
        form (->> (iterate z/right root) (take-while some?)
                  (filter #(= (symbol nm) (some-> % z/down z/right z/sexpr))) first)
        v    (z/sexpr (z/rightmost (z/down form)))]
    (get-in v (mapv #(if (re-matches #"\d+" %) (parse-long %) (read-string %)) path))))

(defn- exercise [{:keys [name path element index]}]
  (let [p (ci/plan {:source src :name name :path path :element element :index index})]
    (if-let [e (:error p)]
      {:error (:reason e)}
      (let [ns' (get-in p [:ok :new-source])
            before (value-at src name path)
            after  (value-at ns' name path)]
        {:new-source ns'
         :grew-by-one? (= (inc (count before)) (count after))
         ;; nothing outside the insert point moved
         :rest-kept? (= src (str/replace-first ns' (get-in p [:ok :insert]) ""))}))))

(def ^:private cases
  {:append-inline    {:name "cases" :path [":a"] :element "3"}
   :insert-first     {:name "cases" :path [":a"] :element "0" :index 0}
   :append-multiline {:name "cases" :path [":lines"] :element ":three"}
   :map-entry        {:name "cases" :path [":deps"] :element ":y 2"}
   :value-map        {:name "cases" :path [] :element ":z 9"}
   :set              {:name "s" :path [] :element ":q"}
   :empty-vector     {:name "e" :path [] :element ":q"}
   :bad-map-entry    {:name "cases" :path [":deps"] :element ":y"}
   :path-miss        {:name "cases" :path [":nope"] :element "1"}
   :not-a-coll       {:name "cases" :path [":a" "0"] :element "1"}
   :missing-form     {:name "nope" :path [] :element "1"}
   :bad-index        {:name "cases" :path [":a"] :element "1" :index 9}})

(deftrifecta coll-insert-plan-contract exercise
  {:golden-path "test/golden/hive-carto/coll-insert-plan.edn"
   :cases cases
   :gen (gen/elements (vec (vals cases)))
   :num-tests 30
   :pred (fn [{:keys [error grew-by-one? rest-kept?]}]
           (or (keyword? error) (and grew-by-one? rest-kept?)))
   :mutations [["drops-element" (fn [ex] (exercise (assoc ex :element "")))]
               ["wrong-path" (fn [ex] (exercise (update ex :path #(vec (drop 1 %)))))]]})

(deftest layout-is-preserved
  (testing "one-per-line literal gets the element on its own line, same indent"
    (is (str/includes? (get-in (ci/plan {:source src :name "cases" :path [":lines"] :element ":three"}) [:ok :new-source])
                       "[:one\n           :two\n           :three]")))
  (testing "inline literal gets a single space"
    (is (str/includes? (get-in (ci/plan {:source src :name "cases" :path [":deps"] :element ":y 2"}) [:ok :new-source])
                       "{:x 1 :y 2}")))
  (testing "a fn body is not a collection literal"
    (is (= :coll/not-a-collection
           (get-in (ci/plan {:source src :name "f" :path [] :element "3"}) [:error :reason])))))

(defn- payload [res] (json/read-str (:text res) :key-fn keyword))

(deftest handler-writes-journals-and-previews
  (let [journal (atom [])
        f (doto (java.io.File/createTempFile "coll-insert" ".clj") .deleteOnExit (spit src))]
    (binding [raw-splice/*journal!* (fn [action _ files _]
                                      (swap! journal conj [(:action/verb action) files])
                                      (r/ok {:commit-id "c-1"}))]
      (let [out (payload (ci/handle-coll-insert {:file (.getPath f) :name "cases" :coll-path [":lines"] :element ":three"}))]
        (is (false? (:applied? out)))
        (is (= src (slurp f))))
      (let [out (payload (ci/handle-coll-insert {:file (.getPath f) :name "cases" :coll-path [":lines"]
                                                 :element ":three" :apply? true}))]
        (is (true? (:applied? out)))
        (is (= "coll-insert" (:command out)))
        (is (= 3 (:count-after out)))
        (is (= [:one :two :three] (value-at (slurp f) "cases" [":lines"])))
        (is (str/includes? (slurp f) ";; keep me"))
        (is (= [[:raw-splice [(.getPath f)]]] @journal)))
      (let [out (payload (ci/handle-coll-insert {:file (.getPath f) :name "cases" :coll-path [":nope"]
                                                 :element "1" :apply? true}))]
        (is (false? (:ok? out)))
        (is (= 1 (count @journal)))))))

(deftest registered-in-dispatch-help-and-describe
  (is (contains? @#'tools/handlers "coll-insert"))
  (is (contains? @#'tools/write-commands "coll-insert"))
  (is (contains? (get-in @#'tools/help-text [:usage]) "coll-insert"))
  (is (= :carto/coll-insert-args (op-schemas/command-schema-key "coll-insert")))
  (is (some #(= "coll-insert" (:command %)) @#'capability/specs)))
