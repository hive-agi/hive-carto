(ns hive-carto.cartography.handlers.foreign-line-address-test
  "Which `:target-line` addresses a foreign declaration, on a tier whose
   extent falls back to the declaration CONTAINING the line. A line inside a
   declaration is refused with the line to target; it never edits the whole."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.handlers.foreign-ops :as fops]
            [hive-carto.cartography.lang.stub-tier :as stub]))

(def ^:private file "/x/a.toy")

(def ^:private source
  "Two declarations with bodies; the first carries two marks above its name."
  (str/join "\n" ["@mark" "@other" "decl alpha" "  body one" "end" ""
                  "decl beta" "  body two" "end" ""]))

(defn- run
  "The decoded answer of `handler` for `line` of `file`, on `tier` and `ws`."
  [handler ws tier line params]
  (binding [fops/*workspace* ws
            fops/*tier-for*  (constantly tier)
            fops/*locate*    (constantly nil)]
    (-> (handler (merge {:file file :target-line line :scope "s"} params))
        :text
        (json/read-str :key-fn keyword))))

(deftest a-line-inside-a-declaration-is-refused-with-the-start-line
  (doseq [[op handler params] [["write" fops/write-form {:new-body "decl x"}]
                               ["delete" fops/delete-form {}]]
          [line starts] {4 1, 5 1, 8 7, 9 7}]
    (testing (str op " at body line " line)
      (let [ws (stub/workspace {file source})
            r  (run handler ws (stub/containing-tier) line params)]
        (is (= "not-a-declaration" (:reason r)))
        (is (= starts (:starts-line r)))
        (is (empty? @(:writes ws)))
        (is (= source (get @(:files ws) file)))))))

(deftest the-start-line-still-edits-the-declaration
  (let [ws (stub/workspace {file source})
        r  (run fops/delete-form ws (stub/containing-tier) 7 {})]
    (is (true? (:ok r)) (pr-str r))
    (is (= [7 9] (:replaced-lines r)))
    (is (not (str/includes? (get @(:files ws) file) "beta")))
    (is (str/includes? (get @(:files ws) file) "body one"))))

(deftest a-head-line-below-the-start-is-accepted-only-when-the-tier-states-the-head
  (doseq [[why state-position accepted]
          [["the tier states no position"
            (fn [d _] d) #{1}]
           ["the tier states the line the name is on"
            (fn [d n] (assoc d :line 1 :name-line n)) #{1 2 3}]
           ["the tier states the declaration line as metadata"
            (fn [d n] (with-meta d {:line n})) #{1 2 3}]]
          line [1 2 3 4 5]]
    (testing (str why ", line " line)
      (let [r (run fops/delete-form (stub/workspace {file source})
                (stub/containing-tier state-position) line {:preview? true})]
        (if (accepted line)
          (is (= [1 5] (:replaced-lines r)) (pr-str r))
          (is (= 1 (:starts-line r)) (pr-str r)))))))
