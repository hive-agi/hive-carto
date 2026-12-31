(ns hive-carto.carto-editing.read-file-budget-test
  "A whole-file raw read-file answers at most a line budget and names the
   continuation range, so an agent reads the rest only when it asks for it
   (an earlier bug report: read-file was 45% of fleet tool-result chars)."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.read-file :as rf]
            [hive-carto.cartography.handlers.read-file :as handler]))

(defn- temp-file
  "A temp file holding N numbered lines; answers its absolute path."
  [n]
  (let [f (java.io.File/createTempFile "carto-budget" ".clj")]
    (.deleteOnExit f)
    (spit f (str/join "\n" (map #(str "line " %) (range 1 (inc n)))))
    (.getAbsolutePath f)))

(deftest whole-file-raw-read-stops-at-the-line-budget
  (let [path (temp-file 25)
        out  (rf/raw-source path nil 10)]
    (is (= 25 (:line-count out)))
    (is (true? (:truncated? out)))
    (is (= [1 10] (:region out)))
    (is (= 10 (count (str/split-lines (:text out)))))
    (is (str/ends-with? (:text out) "line 10"))
    (is (= {:start-line 11 :end-line 20} (:next out))
        "the continuation names the next budget-sized range")))

(deftest last-page-ends-at-the-file-end
  (let [path (temp-file 15)
        out  (rf/raw-source path nil 10)]
    (is (= {:start-line 11 :end-line 15} (:next out)))))

(deftest a-file-within-budget-is-whole-and-untruncated
  (let [path (temp-file 5)
        out  (rf/raw-source path nil 10)]
    (is (nil? (:truncated? out)))
    (is (nil? (:next out)))
    (is (nil? (:region out)))
    (is (= 5 (count (str/split-lines (:text out)))))))

(deftest an-explicit-region-is-never-budgeted
  (let [path (temp-file 50)
        out  (rf/raw-source path [1 40] 10)]
    (is (nil? (:truncated? out)))
    (is (= 40 (count (str/split-lines (:text out)))))))

(deftest no-budget-keeps-the-two-arity-whole-file
  (let [path (temp-file 50)]
    (is (= (rf/raw-source path nil) (rf/raw-source path nil nil)))
    (is (nil? (:truncated? (rf/raw-source path nil 0))) "0 means unbounded")))

(def ^:private ports
  (assoc handler/default-ports
         :file-scope (constantly "budget-test")
         :resolve-scope (fn [s] (or s "budget-test"))
         :tier-for-path (constantly nil)))

(defn- handle [params]
  (json/read-str (:text (handler/handle-read-file params ports)) :key-fn keyword))

(deftest handler-applies-the-default-budget-to-a-whole-file-raw-read
  (let [n    (+ 50 handler/default-raw-max-lines)
        path (temp-file n)
        out  (handle {:file path :mode "raw"})]
    (is (true? (:truncated? out)))
    (is (= n (:line-count out)))
    (is (= handler/default-raw-max-lines (count (str/split-lines (:text out)))))
    (is (= (inc handler/default-raw-max-lines) (get-in out [:next :start-line])))
    (testing "max-lines overrides the default; 0 reads the whole file"
      (is (= 7 (count (str/split-lines (:text (handle {:file path :mode "raw" :max-lines "7"})))))))
    (is (nil? (:truncated? (handle {:file path :mode "raw" :max-lines 0}))))
    (testing "a ranged read answers its range in full"
      (is (nil? (:truncated? (handle {:file path :mode "raw"
                                      :start-line 1 :end-line (dec n)})))))))
