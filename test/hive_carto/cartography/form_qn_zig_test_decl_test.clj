(ns hive-carto.cartography.form-qn-zig-test-decl-test
  "A Zig test block is indexed by the Zig tier as `module/test \"title\"` (or
   `module/test ident` for a decltest). That qn is the one whose name holds
   whitespace, and the qn gate used to refuse it, so a test block could be
   listed by carto search but never read, written or deleted by qn
."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.form-qn :as form-qn]
            [hive-carto.cartography.handlers.common :as common]
            [hive-dsl.result :as r]))

(deftest a-string-named-zig-test-is-a-valid-qn
  (testing "the qn the Zig tier writes passes the gate unchanged"
    (is (= (r/ok "snippet/test \"adds two\"")
           (form-qn/parse "snippet/test \"adds two\""))))
  (testing "surrounding and repeated whitespace is canonicalised to the indexed spelling"
    (is (= (r/ok "snippet/test \"adds two\"")
           (form-qn/parse "  snippet/test   \"adds two\" "))))
  (testing "a title holding :: is not split into a dispatch suffix"
    (is (= (r/ok "snippet/test \"Foo::bar works\"")
           (form-qn/parse "snippet/test \"Foo::bar works\""))))
  (testing "an escaped quote inside the title stays inside the title"
    (is (= (r/ok "m/test \"say \\\"hi\\\"\"")
           (form-qn/parse "m/test \"say \\\"hi\\\"\"")))))

(deftest a-decltest-is-a-valid-qn
  (is (= (r/ok "snippet/test total") (form-qn/parse "snippet/test total"))))

(deftest the-boundary-coercion-accepts-a-zig-test
  (is (= (r/ok "snippet/test \"adds two\"")
         (common/coerce-qn "snippet/test \"adds two\"")))
  (is (= (r/ok "snippet/test \"adds two\"")
         (common/coerce-qn "snippet/test \"adds two\"" {:allow-short? true}))))

(deftest whitespace-elsewhere-is-still-refused
  (doseq [bad ["ns/has space"
               "ns/test \"unterminated"
               "ns/test two words"
               "a/b/test \"x\""
               "ns/testing \"x\""]]
    (testing bad
      (is (r/err? (form-qn/parse bad)))))
  (is (= :whitespace (get-in (form-qn/parse "ns/has space") [:error :reason])))
  (testing "a bare `test` name is an ordinary qn, not a test declaration"
    (is (= (r/ok "ns/test") (form-qn/parse "ns/test")))))

(deftest test-decl-is-pure-and-total
  (is (nil? (form-qn/test-decl nil)))
  (is (nil? (form-qn/test-decl 42)))
  (is (nil? (form-qn/test-decl "ns/name")))
  (is (= "m/test \"x\"" (form-qn/test-decl "m/test\t\"x\""))))
