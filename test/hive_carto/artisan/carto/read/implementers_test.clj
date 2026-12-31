;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.carto.read.implementers-test
  "carto_implementers: INCOMING :implements edges (who implements a protocol).
   Stubs go through the injectable seams only — `resolve-fn` + the
   `neighbor-rows` edge-reader map for the read fn, `query-fn` for the
   handler. No with-redefs."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-carto.artisan.carto.read.implementers :as impl]
            [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.cartography.handlers.kg-queries :as kq]))

(defn- impl-edge [from conf]
  {:kg-edge/from from :kg-edge/to "p1"
   :kg-edge/relation :implements :kg-edge/confidence conf})

(def ^:private stub-reader
  {:edges-to  (fn [_ids _scope]
                {"p1" [(impl-edge "rec-A" 0.95)
                       (impl-edge "rec-B" 0.9)
                       ;; a :depends-on edge into the protocol is not an implementer
                       {:kg-edge/from "caller-C" :kg-edge/to "p1"
                        :kg-edge/relation :depends-on :kg-edge/confidence 0.9}]})
   :prefetch  (fn [_ids] {})
   :edge->row (fn [nid conf _scope]
                {:qn (str "my.ns/" nid) :id nid :file (str "/src/" nid ".clj")
                 :line 7 :confidence conf})})

(def ^:private found-resolve (fn [_qn _scope] {:entry-ids ["p1"]}))

(defn- stub-query [{:keys [qn scope]}]
  (impl/carto-implementers {:qn qn :scope scope
                            :resolve-fn found-resolve
                            :edge-reader stub-reader}))

(deftest two-implementers-found
  (let [rows (stub-query {:qn "my.ns/IProto" :scope "s"})]
    (testing "only incoming :implements edges, projected to :qn/:impl-qn rows"
      (is (= #{"my.ns/rec-A" "my.ns/rec-B"} (set (map :qn rows))))
      (is (= (map :qn rows) (map :impl-qn rows)))
      (is (every? #(= 7 (:line %)) rows))
      (is (every? :file rows)))
    (testing "an ok Result is attached"
      (is (r/ok? (cerr/result-of rows))))))

(deftest unknown-qn-is-no-carto
  (let [rows (impl/carto-implementers {:qn "no/such" :scope "s"
                                       :resolve-fn (fn [_ _] nil)
                                       :edge-reader stub-reader})
        res  (cerr/result-of rows)]
    (is (= [] rows))
    (is (r/err? res))
    (is (str/includes? (pr-str res) "carto/no-carto"))))

(deftest handler-blank-qn-is-error
  (let [called? (atom false)
        resp    (kq/handle-carto-implementers {:qn "  " :scope "s"}
                                              (fn [_] (reset! called? true) []))]
    (is (str/includes? (:text resp) "\"error\""))
    (is (false? @called?) "a blank qn never reaches the query")))

(deftest handler-shapes-implementers
  (let [text (:text (kq/handle-carto-implementers {:qn "my.ns/IProto" :scope "s"}
                                                  stub-query))]
    (is (not (str/includes? text "\"error\"")))
    (is (str/includes? text "\"command\":\"carto_implementers\""))
    (is (str/includes? text "\"count\":2"))
    (is (str/includes? text "\"implementers\""))
    (is (str/includes? text "\"id\":\"rec-A\""))
    (is (str/includes? text "\"id\":\"rec-B\""))
    (is (not (str/includes? text "caller-C")))))
