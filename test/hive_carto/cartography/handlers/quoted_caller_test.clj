(ns hive-carto.cartography.handlers.quoted-caller-test
  "A caller row whose edge is :quoted-symbol is a late-bound reference
   (`(requiring-resolve 'ns/f)`), not a call. The callers answer has to say
   so: an agent told to trust `:namespaces` otherwise repeats the reference
   as a caller. Pure functions only, no store."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.kg-queries :as kq]))

(def ^:private rows
  [{:qn "app.core/run" :file "/r/src/app/core.clj" :line 3}
   {:qn "app.core/boot" :file "/r/src/app/core.clj" :line 9
    :source-type :quoted-symbol :confidence 0.6}
   {:qn "app.sched/sweep!" :file "/r/src/app/sched.clj" :line 5
    :source-type :quoted-symbol :confidence 0.6}
   {:qn "app.macro/expand" :file "/r/src/app/macro.clj" :line 7
    :source-type :macroexpanded :confidence 0.85}])

(deftest namespaces-split-by-whether-any-row-is-a-call
  (let [{:keys [namespaces quoted-namespaces]} (kq/caller-namespace-split rows)]
    (testing "a namespace with one real caller row counts as a caller"
      (is (= ["app.core" "app.macro"] namespaces)))
    (testing "a namespace that only quotes the symbol is listed apart"
      (is (= ["app.sched"] quoted-namespaces)))))

(deftest no-quoted-rows-means-no-quoted-namespaces
  (is (= {:namespaces ["app.core"] :quoted-namespaces []}
         (kq/caller-namespace-split [(first rows)]))))

(deftest a-string-source-type-is-read-like-a-keyword
  (is (= ["app.sched"]
         (:quoted-namespaces
          (kq/caller-namespace-split
           [{:qn "app.sched/sweep!" :source-type "quoted-symbol"}])))))

(deftest compact-rows-mark-the-quoted-ones
  (let [by-qn (into {} (map (juxt :qn identity)) (:rows (kq/compact-rows rows)))]
    (is (= "quoted-symbol" (:kind (by-qn "app.sched/sweep!"))))
    (is (= "quoted-symbol" (:kind (by-qn "app.core/boot"))))
    (is (not (contains? (by-qn "app.core/run") :kind)))
    (is (not (contains? (by-qn "app.macro/expand") :kind)))))
