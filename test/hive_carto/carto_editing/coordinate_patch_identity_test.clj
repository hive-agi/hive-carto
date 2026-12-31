(ns hive-carto.carto-editing.coordinate-patch-identity-test
  "A positional whole-form write-form must replace the form it means: a
   target-line off by one never replaces a neighbouring sibling."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.coordinate-patch :as cp]))

(def ^:private source
  "(ns demo.pos)\n\n(def alpha\n  [1 2 3])\n\n(def beta\n  [4 5 6])\n\n(defn gamma [x]\n  (inc x))\n")

(defn- ports
  "Ports over SOURCE that record every positional write."
  [writes]
  {:read-file        (fn [_] source)
   :write-file!      (fn [& _] (throw (ex-info "unexpected write" {})))
   :splice-sexp      (fn [_] (throw (ex-info "unexpected inner splice" {})))
   :write-positional (fn [params] (swap! writes conj params) {:ok true})})

(defn- write [line body]
  (let [writes (atom [])
        result (cp/write-nameless! (ports writes)
                                   {:file "/x/pos.clj" :target-line line :new-body body})]
    {:result result :writes @writes}))

(def ^:private beta' "(def beta\n  [4 5 6 7])")

(deftest the-start-line-of-the-named-form-is-written
  (let [{:keys [result writes]} (write 6 beta')]
    (is (= {:ok true} result))
    (is (= 1 (count writes)))))

(deftest a-line-inside-the-previous-sibling-is-refused-not-replaced
  (testing "off by one, on alpha's last line, with beta's body"
    (let [{:keys [result writes]} (write 4 beta')]
      (is (empty? writes) "alpha must not be replaced")
      (is (= :positional/not-a-form-start (:reason result)))
      (is (str/includes? (:error result) "alpha at line 3")))))

(deftest a-blank-line-between-forms-names-its-neighbours
  (let [{:keys [result writes]} (write 5 beta')]
    (is (empty? writes))
    (is (str/includes? (:error result) "alpha at line 3"))
    (is (str/includes? (:error result) "beta at line 6"))))

(deftest a-body-defining-another-name-is-refused
  (let [{:keys [result writes]} (write 3 beta')]
    (is (empty? writes) "alpha must not be replaced by beta")
    (is (= :positional/identity-mismatch (:reason result)))
    (is (str/includes? (:error result) "alpha"))
    (is (str/includes? (:error result) "beta"))))

(deftest a-nameless-form-is-written-by-its-start-line
  (let [{:keys [writes]} (write 9 "(comment :x)")]
    (is (= 1 (count writes)) "no name on either side: the start line is enough")))

(deftest positional-identity-error-is-pure
  (is (nil? (cp/positional-identity-error source 6 nil beta')))
  (is (nil? (cp/positional-identity-error "(unbalanced" 1 nil beta'))
      "an unparseable source is the splice's error to report"))
