(ns hive-carto.cartography.write-form-params-test
  "write-form names every missing required param in ONE refusal, and reads
   `content` as `new-body` (tool an earlier bug report)."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-carto.cartography.write-form-params :as wf]))

(defn- error-of [result]
  (str (:error (json/read-str (:text result) :key-fn keyword))))

(deftest content-is-an-alias-of-new-body
  (is (= "(defn f [])" (:new-body (wf/normalize {:content "(defn f [])"}))))
  (is (= "(defn g [])" (:new-body (wf/normalize {:content "(defn f [])" :new-body "(defn g [])"})))
      "an explicit new-body wins")
  (is (not (contains? (wf/normalize {:content "x"}) :content))))

(deftest every-missing-param-is-named-at-once
  (testing "nothing given: both qn and new-body are named"
    (let [msg (wf/refusal {})]
      (is (str/includes? msg "'qn'"))
      (is (str/includes? msg "'new-body'"))))
  (testing "name + content: content counts as new-body, name is pointed at qn"
    (let [msg (wf/refusal (wf/normalize {:name "f" :content "(defn f [])"}))]
      (is (str/includes? msg "'qn'"))
      (is (not (str/includes? msg "missing 'qn' (a qualified name like ns/fn-name; or :file + :target-line for a nameless top-level form) and")))
      (is (str/includes? msg "did you mean 'qn'"))))
  (testing "qn without a body names new-body"
    (let [msg (wf/refusal {:qn "a.b/f"})]
      (is (str/includes? msg "'new-body'"))
      (is (not (str/includes? msg "'qn' (")))))
  (testing "complete calls pass"
    (is (nil? (wf/refusal {:qn "a.b/f" :new-body "(defn f [])"})))
    (is (nil? (wf/refusal {:file "/x.clj" :target-line 3 :new-body "(declare f)"})))))

(deftest the-handler-refuses-once-with-the-full-list
  (let [msg (error-of (form-ops/handle-write-form {:name "f"}))]
    (is (str/includes? msg "'qn'") msg)
    (is (str/includes? msg "'new-body'") msg)
    (is (str/includes? msg "did you mean 'qn'") msg)
    (is (str/includes? msg "Nothing was written") msg)))
