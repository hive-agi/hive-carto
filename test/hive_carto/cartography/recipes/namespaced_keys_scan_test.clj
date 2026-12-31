;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipes.namespaced-keys-scan-test
  "Coverage for the `namespaced-keys` recipe: what a public bare-key contract
   map is, the exclusion table that keeps the finder from flagging data and
   schemas, and the review-only contract at the apply pipeline's default
   threshold."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.recipes.apply-harness :as harness]
            [hive-carto.cartography.recipes.builtin]
            [hive-carto.cartography.recipes.core :as registry]
            [hive-carto.cartography.recipes.namespaced-keys-scan :as nk]))

;; =============================================================================
;; Fixture namespace
;; =============================================================================

(def ^:private fixture
  "A namespace covering every path the scanner distinguishes."
  (str "(ns acme.orders)\n"
       "\n"
       ";; HIT: a public def whose value is a bare-key map\n"
       "(def default-order {:id 0 :status :new})\n"
       "\n"
       ";; HIT: a public defn returning a bare-key map through a let tail\n"
       "(defn ->order [id sku]\n"
       "  (let [now (clock)]\n"
       "    {:id id :sku sku :created-at now}))\n"
       "\n"
       ";; HIT: a returned map in a branch of the second arity\n"
       "(defn summary\n"
       "  ([o] (:id o))\n"
       "  ([o n] (if n {:id (:id o) :n n} nil)))\n"
       "\n"
       ";; malli schema: a vector, not a map literal\n"
       "(def Order [:map [:id :int] [:name :string]])\n"
       "\n"
       ";; record field map: not a def\n"
       "(defrecord Line [sku qty])\n"
       "\n"
       ";; private: not a contract\n"
       "(defn- private-shape [] {:a 1 :b 2})\n"
       "(def ^:private hidden {:a 1 :b 2})\n"
       "\n"
       ";; every keyword key qualified already\n"
       "(defn qualified [] {:order/id 1 ::total 2})\n"
       "(defn ns-map [] #:order{:id 1 :name 2})\n"
       "\n"
       ";; destructuring, not data\n"
       "(defn handler [{:keys [id name]}] (str id name))\n"
       "(def destructure-shape {:keys [a b] :or {a 1}})\n"
       "\n"
       ";; one key: a tag, not a record shape\n"
       "(defn one-key [] {:id 1})\n"
       "\n"
       ";; an API payload passed as an argument\n"
       "(defn save! [o] (db/insert! :orders {:customer (:c o) :total (:t o)}))\n"))

(defn- hits-of [source] (nk/scan-source source))

(defn- hit-named
  "The hit whose enclosing var is named `n`."
  [source n]
  (first (filter #(= n (:enclosing-fn %)) (hits-of source))))

(defn- bare-keys-of [source n]
  (get-in (hit-named source n) [:classification :details :bare-keys]))

;; =============================================================================
;; Detection
;; =============================================================================

(deftest detects-a-public-def-of-a-bare-key-map
  (is (= :bare-key-map-public
         (get-in (hit-named fixture "default-order") [:classification :kind])))
  (is (= [:id :status] (bare-keys-of fixture "default-order"))))

(deftest detects-a-map-returned-through-a-let-tail
  (is (= [:created-at :id :sku] (bare-keys-of fixture "->order"))))

(deftest detects-a-map-returned-from-any-arity
  (testing "the second arity's branch carries the map"
    (is (= [:id :n] (bare-keys-of fixture "summary")))))

(deftest suggests-the-namespace-as-qualifier
  (let [hit (hit-named fixture "default-order")]
    (is (= "orders" (get-in hit [:classification :details :qualifier])))
    (is (= [:orders/id :orders/status]
           (get-in hit [:classification :details :suggested-keys])))
    (is (str/includes? (get-in hit [:suggestion :reason]) ":orders/id"))))

(deftest follows-cond-case-and-try-tails
  (let [src (str "(ns a.b)\n"
                 "(defn c [x] (cond (nil? x) {:a 1 :b 2} :else nil))\n"
                 "(defn k [x] (case x :p {:a 1 :b 2} nil))\n"
                 "(defn t [x] (try (f x) (catch Exception _ {:a 1 :b 2})))\n")]
    (is (= ["c" "k" "t"] (mapv :enclosing-fn (hits-of src))))))

;; =============================================================================
;; Exclusions: the table IS the slice
;; =============================================================================

(deftest a-malli-map-schema-is-not-a-hit
  (is (nil? (hit-named fixture "Order"))))

(deftest a-record-field-map-is-not-a-hit
  (is (nil? (hit-named fixture "Line"))))

(deftest a-private-var-is-not-a-hit
  (is (nil? (hit-named fixture "private-shape")))
  (is (nil? (hit-named fixture "hidden"))))

(deftest an-already-qualified-map-is-not-a-hit
  (is (nil? (hit-named fixture "qualified")))
  (is (nil? (hit-named fixture "ns-map"))))

(deftest destructuring-is-not-a-hit
  (is (nil? (hit-named fixture "handler")))
  (is (nil? (hit-named fixture "destructure-shape"))))

(deftest a-one-key-map-is-not-a-hit
  (is (nil? (hit-named fixture "one-key"))))

(deftest a-map-passed-as-an-argument-is-not-a-hit
  (testing "a payload to a call is data, not a published contract"
    (is (nil? (hit-named fixture "save!")))))

(deftest a-map-inside-a-comment-form-is-not-a-hit
  (is (= [] (hits-of "(ns a)\n(comment {:a 1 :b 2})\n#_(defn gone [] {:a 1 :b 2})\n"))))

;; =============================================================================
;; Pure helpers
;; =============================================================================

(deftest bare-keys-reads-only-unqualified-keywords
  (is (= [:a :c] (nk/bare-keys {:c 1 :a 2 :x/y 3 "s" 4})))
  (is (= [] (nk/bare-keys {:keys '[a] :or {}})))
  (is (= [] (nk/bare-keys [:map [:a :int]]))))

(deftest returned-forms-never-enters-a-call
  (is (= [] (nk/returned-forms '(assoc {:a 1 :b 2} :c 3))))
  (is (= [{:a 1}] (nk/returned-forms '(do (f {:x 1 :y 2}) {:a 1})))))

;; =============================================================================
;; Review-only contract
;; =============================================================================

(deftest every-suggestion-is-review-only
  (let [hits (hits-of fixture)]
    (is (= 3 (count hits)))
    (doseq [hit hits]
      (is (nil? (get-in hit [:suggestion :new-body])) (pr-str hit))
      (is (str/starts-with? (get-in hit [:suggestion :reason]) "namespaced-keys:")))))

(deftest the-apply-is-a-no-op-at-any-threshold
  (is (= [] (harness/approved-matches (harness/scan-matches :namespaced-keys fixture))))
  (is (= fixture (harness/apply-recipe-to-source :namespaced-keys fixture)))
  (is (= fixture (harness/apply-recipe-to-source :namespaced-keys fixture {:threshold 0.0})))
  (is (< nk/bare-key-confidence 0.85)))

;; =============================================================================
;; Gates
;; =============================================================================

(deftest unparseable-or-blank-source-yields-no-hits
  (is (= [] (nk/scan-source "(def broken {:a 1")))
  (is (= [] (nk/scan-source "")))
  (is (= [] (nk/scan-source nil))))

(deftest scan-file-reports-a-missing-path-loudly
  (is (some? (:error (nk/scan-file {}))))
  (is (some? (:error (nk/scan-file {:file "/nonexistent/nope.clj"})))))

;; =============================================================================
;; Registration
;; =============================================================================

(deftest recipe-is-registered-review-only
  (let [entry (registry/get-recipe "namespaced-keys")]
    (is (some? entry))
    (is (fn? (:scan-fn entry)))
    (is (seq (:patterns entry)))
    (is (str/includes? (str (:description entry)) "REVIEW-ONLY"))))
