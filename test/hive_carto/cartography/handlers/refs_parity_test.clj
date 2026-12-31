;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.refs-parity-test
  "Regression coverage for `carto_refs :source :both` occurrence parity.

   Stored edges must carry call-site coordinates before they can agree with a
   live clj-kondo occurrence. Missing coordinates remain visible mismatches;
   they are never silently treated as equal."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.refs :as handler]
            [hive-carto.cartography.refs-kg :as refs-kg]))

(defn- live-hit
  [overrides]
  (merge {:qn "caller.ns/use-target"
          :file "/fixture/src/caller.clj"
          :line 12
          :col 8
          :name "target"
          :ref-to "target.ns"
          :kind :reference}
         overrides))

(defn- stored-hit
  [row]
  (refs-kg/caller-row->hit {:ns "target.ns" :name "target"} row))

(defn- handler-var
  [sym]
  (or (ns-resolve 'hive-carto.cartography.handlers.refs sym)
      (throw (ex-info "missing refs handler var" {:symbol sym}))))

(deftest stored-call-site-column-is-projected
  (testing "new occurrence-bearing edge rows preserve their exact column"
    (is (= 8 (:col (stored-hit {:qn "caller.ns/use-target"
                                :file "/fixture/src/caller.clj"
                                :line 12
                                :col 8}))))))

(deftest occurrence-parity-agrees-only-on-full-location-and-caller
  (let [live   {:references [(live-hit {})]}
        stored {:references [(stored-hit {:qn "caller.ns/use-target"
                                          :file "/fixture/src/caller.clj"
                                          :line 12
                                          :col 8})]}
        parity (handler/occurrence-parity live stored)]
    (testing "all five identity fields agree"
      (is (= [:file :line :col :qn :target] (:key parity)))
      (is (= {:live 1 :kg 1 :agree 1 :only-live 0 :only-kg 0 :self 0}
             (:counts parity)))
      (is (:complete? parity))
      (is (:ok? parity))
      (is (= [] (:only-live parity)))
      (is (= [] (:only-kg parity))))))

(deftest missing-stored-column-is-explicit-not-a-false-match
  (let [live   {:references [(live-hit {:col 8})]}
        stored {:references [(stored-hit {:qn "caller.ns/use-target"
                                          :file "/fixture/src/caller.clj"
                                          :line 12})]}
        parity (handler/occurrence-parity live stored)]
    (testing "legacy definition-level edge has no call-site column"
      (is (not (contains? (first (:references stored)) :col)))
      (is (= {:col 1} (get-in parity [:coordinate-coverage :kg :missing])))
      (is (false? (:complete? parity)))
      (is (false? (:ok? parity))))
    (testing "nil column never agrees with a live occurrence"
      (is (= 0 (get-in parity [:counts :agree])))
      (is (= [{:file "/fixture/src/caller.clj"
               :line 12
               :col 8
               :qn "caller.ns/use-target"
               :target "target.ns/target"}]
             (:only-live parity)))
      (is (= [{:file "/fixture/src/caller.clj"
               :line 12
               :col nil
               :qn "caller.ns/use-target"
               :target "target.ns/target"}]
             (:only-kg parity))))))

(deftest self-recursive-call-is-not-an-edge-write-gap
  (let [self-hit (live-hit {:qn "target.ns/target" :line 30 :col 5})
        live     {:target {:ns "target.ns" :name "target"}
                  :references [(live-hit {}) self-hit]
                  :definitions []}
        stored   {:target {:ns "target.ns" :name "target"}
                  :references [(stored-hit {:qn "caller.ns/use-target"
                                            :file "/fixture/src/caller.clj"
                                            :line 12
                                            :col 8})]
                  :definitions []}
        parity   (handler/occurrence-parity live stored)]
    (testing "a call from the target to itself is reported apart, not as only-live"
      (is (:ok? parity))
      (is (= [] (:only-live parity)))
      (is (= 1 (get-in parity [:counts :self])))
      (is (= [{:file "/fixture/src/caller.clj" :line 30 :col 5
               :qn "target.ns/target" :target "target.ns/target"}]
             (:self-references parity))))
    (testing "the caller cross-check excludes the target itself"
      (let [result (with-redefs-fn {(handler-var 'collect-paths) (constantly {:paths ["/fixture/src"]
                                                                              :scopes ["fixture"]})
                                     (handler-var 'live-report)   (constantly {:report live})
                                     (handler-var 'kg-report)     (constantly {:report stored})
                                     (handler-var 'text-result)   identity}
                     #(handler/handle-carto-refs {:qn "target.ns/target"
                                                   :source :both
                                                   :scope "fixture"
                                                   :context false}))]
        (is (= [] (get-in result [:cross-check :only-live])))
        (is (= ["caller.ns/use-target"] (get-in result [:cross-check :agree])))
        (is (not (re-find #"edge-write gap" (str (:hint result)))))))))

(deftest both-source-surfaces-occurrence-parity-within-resolved-scope
  (let [live   {:target {:ns "target.ns" :name "target"}
                :references [(live-hit {})]
                :definitions []}
        stored {:target {:ns "target.ns" :name "target"}
                :references [(stored-hit {:qn "caller.ns/use-target"
                                          :file "/fixture/src/caller.clj"
                                          :line 12
                                          :col 8})]
                :definitions []}
        result (with-redefs-fn {(handler-var 'collect-paths) (constantly {:paths ["/fixture/src"]
                                                                          :scopes ["fixture"]})
                                 (handler-var 'live-report)   (constantly {:report live})
                                 (handler-var 'kg-report)     (constantly {:report stored})
                                 (handler-var 'text-result)   identity}
                 #(handler/handle-carto-refs {:qn "target.ns/target"
                                               :source :both
                                               :scope "fixture"
                                               :context false}))]
    (is (= ["fixture"] (:scopes result)))
    (is (= :caller (get-in result [:cross-check :granularity])))
    (is (= :occurrence (get-in result [:parity :granularity])))
    (is (= 1 (get-in result [:parity :counts :agree])))
    (is (true? (get-in result [:parity :ok?])))))
