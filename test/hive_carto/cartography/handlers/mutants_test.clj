(ns hive-carto.cartography.handlers.mutants-test
  "`carto mutants` boundary: file and ns resolution through injected ports,
   param coercion, error answers, and that nothing is written."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.mutants :as h]
            [hive-dsl.result :as r]))

(def ^:private src "(ns acme.core)\n(defn f [x] (if (< x 0) 0 x))\n(defn g [] (when true 1))\n")

(defrecord MapReader [files]
  h/ISourceReader
  (read-source [_ file] (get files file)))

(defrecord MapResolver [nss]
  h/INsResolver
  (ns-file [_ ns-name _scope] (get nss ns-name)))

(def ^:private ports
  {:reader   (->MapReader {"/r/acme/core.clj" src "/r/bad.clj" "(defn f ["})
   :resolver (->MapResolver {"acme.core" "/r/acme/core.clj"})})

(defn- collect-ok
  "The ok value of collect-mutants over the stub ports; fails the test on an err."
  [params]
  (let [res (h/collect-mutants ports params)]
    (is (:ok res) (pr-str res))
    (:ok res)))

(deftest file-and-ns-resolve-to-the-same-report
  (let [by-file (collect-ok {:file "/r/acme/core.clj"})
        by-ns   (collect-ok {:ns "acme.core"})]
    (is (pos? (:count by-file)))
    (is (= by-file by-ns))
    (is (= (:count by-file) (reduce + (vals (:by-operator by-file)))))
    (is (= "/r/acme/core.clj" (:file by-ns)))
    (is (= 'acme.core (:ns by-file) (:ns by-ns)) "the report names the file's namespace")))

(deftest params-narrow-the-report
  (let [base {:file "/r/acme/core.clj"}]
    (is (= {:flip-comparison 1}
           (:by-operator (collect-ok (assoc base :operators ["flip-comparison"])))))
    (is (= {:flip-comparison 1}
           (:by-operator (collect-ok (assoc base :operators "flip-comparison")))))
    (let [all (collect-ok base)
          cut (collect-ok (assoc base :limit "2"))]
      (testing "a limit that bites says so and keeps the full total"
        (is (= 2 (:count cut)))
        (is (= (:count all) (:total cut) (:total all)))
        (is (true? (:truncated? cut)))
        (is (false? (:truncated? all))))
      (testing ":by-operator counts what is answered"
        (is (= 2 (reduce + (vals (:by-operator cut)))))))
    (is (= #{"acme.core/g"}
           (set (map :mutant/qn (:mutants (collect-ok (assoc base :qn "acme.core/g")))))))))

(defn- bad-message
  "The message of the :mutants/bad-operators error `shape` answers; fails
   the test when the shape answers anything else."
  [shape]
  (let [res (h/normalize-operators shape)]
    (is (= :mutants/bad-operators (:error res)) (pr-str [shape res]))
    (str (:message res))))

(deftest normalize-operators-accepts-every-wire-shape
  (testing "each shape a caller can send names the same operators"
    (doseq [shape [["flip-comparison" "return-nil"]
                   '("flip-comparison" "return-nil")
                   [:flip-comparison :return-nil]
                   ['flip-comparison 'return-nil]
                   [":flip-comparison" "return-nil"]
                   "flip-comparison,return-nil"
                   "flip-comparison, return-nil"
                   "flip-comparison return-nil"
                   "[\"flip-comparison\",\"return-nil\"]"
                   " [\"flip-comparison\", \"return-nil\"] "
                   "[\"flip-comparison\" \"return-nil\"]"
                   "[:flip-comparison :return-nil]"
                   "[flip-comparison return-nil]"]]
      (is (= (r/ok [:flip-comparison :return-nil]) (h/normalize-operators shape))
          (pr-str shape))))
  (testing "one name, as a string, keyword, symbol, set or one-element array"
    (doseq [shape ["flip-comparison" :flip-comparison 'flip-comparison
                   #{"flip-comparison"} #{:flip-comparison}
                   ["flip-comparison"] "[\"flip-comparison\"]"]]
      (is (= (r/ok [:flip-comparison]) (h/normalize-operators shape)) (pr-str shape))))
  (testing "a namespaced name is the operator after the slash"
    (doseq [shape ["ops/flip-comparison" ":ops/flip-comparison" :ops/flip-comparison
                   'ops/flip-comparison ["ops/flip-comparison"] "[\"ops/flip-comparison\"]"]]
      (is (= (r/ok [:flip-comparison]) (h/normalize-operators shape)) (pr-str shape))))
  (testing "a name given twice, in any spelling, is named once"
    (is (= (r/ok [:flip-comparison])
           (h/normalize-operators ["flip-comparison" :flip-comparison "ops/flip-comparison"])))
    (is (= (r/ok [:return-nil :flip-comparison])
           (h/normalize-operators "return-nil,flip-comparison,return-nil"))))
  (testing "absent, blank or empty means every operator"
    (doseq [shape [nil "" "  " [] #{} "[]" " [ ] "]]
      (is (= (r/ok nil) (h/normalize-operators shape)) (pr-str shape)))))

(deftest normalize-operators-checks-the-given-registry
  (let [registry {:only-op {:id :only-op}}]
    (is (= (r/ok [:only-op]) (h/normalize-operators registry ["only-op"])))
    (let [res (h/normalize-operators registry ["flip-comparison"])]
      (is (= :mutants/unknown-operator (:error res)) "a name outside the given registry is unknown")
      (is (= [:only-op] (:known res)))
      (is (re-find #"Valid: only-op$" (:message res)) (:message res)))))

(deftest unknown-operators-name-the-exact-token
  (testing "the error names each offending token as sent, and lists the valid ones"
    (doseq [[shape token] [[["nope"] "nope"]
                           ["nope" "nope"]
                           ["[\"nope\"]" "nope"]
                           [["flip-comparison" "nope"] "nope"]
                           [["other/nope"] "other/nope"]
                           [[:other/nope] ":other/nope"]
                           ["[\"x]\"]" "x]"]]]
      (let [res (h/normalize-operators shape)]
        (is (= :mutants/unknown-operator (:error res)) (pr-str shape))
        (is (= [token] (:unknown res)) (pr-str shape))
        (is (some #{:flip-comparison} (:known res)))
        (is (str/includes? (:message res) (pr-str token)) (:message res))
        (is (re-find #"Valid: .*flip-comparison" (:message res)) (:message res)))))
  (testing "an unknown token sent twice is reported once"
    (let [res (h/normalize-operators "nope,flip-comparison,nope")]
      (is (= ["nope"] (:unknown res)))
      (is (str/starts-with? (:message res) "Unknown mutation operator(s): \"nope\". Valid:")
          (:message res))))
  (testing "a valid name is never reported as unknown beside the bad one"
    (let [msg (:message (h/normalize-operators ["ops/flip-comparison" "ops/nope"]))]
      (is (str/includes? msg "Unknown mutation operator(s): \"ops/nope\".") msg))))

(deftest malformed-operators-name-the-accepted-shapes
  (testing "every bad-operators answer says what to send instead"
    (doseq [shape [42 {:a 1} "[1]" "[[\"flip-comparison\"]]" "[oops" "[\"a\" :]"
                   "[]]" "[\"flip-comparison\"] extra" "[\"flip-comparison\"],[]"]]
      (let [msg (bad-message shape)]
        (is (re-find #"Send operator names as" msg) (pr-str [shape msg]))
        (is (not (re-find #"JSON error" msg)) "no raw parser text"))))
  (testing "each message names what was wrong"
    (is (re-find #"got 42" (bad-message 42)))
    (is (re-find #"got \[1\]" (bad-message "[1]")))
    (is (re-find #"could not be read as an array" (bad-message "[oops")))
    (is (re-find #"text after the array" (bad-message "[]]")))
    (is (re-find #"text after the array" (bad-message "[\"flip-comparison\"] extra")))))

(deftest operators-array-as-it-arrives-over-mcp
  (testing "the JSON text of an array (the MCP wire shape) narrows like a vector"
    (let [base {:file "/r/acme/core.clj"}]
      (is (= {:flip-comparison 1}
             (:by-operator (collect-ok (assoc base :operators "[\"flip-comparison\"]")))))
      (is (= (collect-ok (assoc base :operators ["flip-comparison" "return-nil"]))
             (collect-ok (assoc base :operators "[\"flip-comparison\",\"return-nil\"]"))))))
  (testing "the handler answers mutants, not unknown-operator, for that shape"
    (let [res (h/handle-mutants ports {:file "/r/acme/core.clj" :operators "[\"flip-comparison\"]"})]
      (is (not (re-find #"unknown-operator" (:text res))) (:text res))
      (is (re-find #"\"flip-comparison\"" (:text res))))))

(defrecord ThrowingReader []
  h/ISourceReader
  (read-source [_ _file] (throw (java.io.IOException. "disk gone"))))

(deftest errors-are-results
  (testing "each failure names its own reason"
    (is (= :mutants/no-target (:error (h/collect-mutants ports {}))))
    (is (= :mutants/unresolved-ns (:error (h/collect-mutants ports {:ns "nope"}))))
    (is (= :mutants/unreadable (:error (h/collect-mutants ports {:file "/r/missing.clj"}))))
    (is (= :mutants/unparseable (:error (h/collect-mutants ports {:file "/r/bad.clj"}))))
    (is (= :mutants/unknown-operator
           (:error (h/collect-mutants ports {:file "/r/acme/core.clj" :operators ["nope"]})))))
  (testing "a port that throws is a read failure, not a parse failure"
    (is (= :mutants/read-failed
           (:error (h/collect-mutants (assoc ports :reader (->ThrowingReader))
                                      {:file "/r/acme/core.clj"})))))
  (testing "the handler's error answer carries the reason"
    (let [res (h/handle-mutants ports {:file "/r/acme/core.clj" :operators ["nope"]})]
      (is (re-find #"\"error\"" (:text res)))
      (is (re-find #"\"reason\":\"mutants\\?/unknown-operator\"" (:text res)) (:text res)))))

(deftest wire-params-cannot-supply-ports
  (testing "a :reader or :resolver key on the wire is a plain param, never a port"
    (let [res (h/collect-mutants ports {:file "/r/acme/core.clj"
                                        :reader "not a port" :resolver {:x 1}})]
      (is (r/ok? res) (pr-str res))))
  (testing "handle-mutants supplies the default ports itself"
    (let [res (h/handle-mutants {:file "/nonexistent/mutants-test.clj" :reader "x"})]
      (is (re-find #"\"reason\":\"mutants\\?/unreadable\"" (:text res)) (:text res)))))

(deftest handler-answers-text
  (let [res (h/handle-mutants ports {:file "/r/acme/core.clj"})]
    (is (= "text" (:type res)))
    (is (re-find #"\"mutants\"" (:text res)))))
