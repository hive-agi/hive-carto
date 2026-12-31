;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.parser-pool.cljs-registration-test
  "CLJS registration forms ((re-frame/reg-event-db :kw ...), reg-sub,
   reg-event-fx) are first-class index citizens: the outline projects
   them as {:type :reg-*} and collect-from-outline emits head-qualified
   qns (<ns>/<head>:<kw-name>) so write-form/delete-form can target them."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.parser-pool.worker :as worker]
            [hive-shape.parse :as parse]))

(def ^:private cljs-fixture
  (str "(ns payment-flow.auth)\n"
       "(re-frame/reg-event-db ::redirect-login\n"
       "  (fn [_ [return-url]] {:db {}}))\n"
       "(rf/reg-event-fx :payment-flow.auth/set-user\n"
       "  (fn [cofx [_ u]] {:db (:db cofx)}))\n"
       "(re-frame/reg-sub ::user\n"
       "  (fn [db _] (:user db)))\n"
       "(defn current-url [] \"/\")\n"
       "(defn- secret-helper [x] x)\n"))

(deftest cljs-registration-forms-get-head-qualified-qns
  (let [outline (parse/file-outline cljs-fixture)
        entries (worker/collect-from-outline
                 {:outline      outline
                  :ns-name      "payment-flow.auth"
                  :signature-fn (fn [_] "sig")})]
    (testing "every form indexes — nothing silently dropped"
      (is (= 6 (count entries))
          "3 registrations + 2 defns + the ns form"))
    (testing "the ns form indexes under the <ns>/ns address hive-shape assigns"
      (is (contains? entries "payment-flow.auth/ns")))
    (testing "registration forms carry head-qualified qns"
      (is (contains? entries "payment-flow.auth/reg-event-db:redirect-login"))
      (is (contains? entries "payment-flow.auth/reg-event-fx:set-user"))
      (is (contains? entries "payment-flow.auth/reg-sub:user")))
    (testing "plain defs keep their plain qns"
      (is (contains? entries "payment-flow.auth/current-url"))
      (is (contains? entries "payment-flow.auth/secret-helper")))
    (testing "reg-event-db and reg-sub on the SAME kw do not collapse"
      (let [outline' (parse/file-outline
                      (str "(ns a.b)\n"
                           "(rf/reg-event-db ::k (fn [db _] db))\n"
                           "(rf/reg-sub ::k (fn [db _] (:k db)))\n"))
            entries' (worker/collect-from-outline
                      {:outline outline' :ns-name "a.b" :signature-fn (fn [_] "s")})]
      (is (= 3 (count entries')) "both registrations + the ns form")
      (is (contains? entries' "a.b/reg-event-db:k"))
      (is (contains? entries' "a.b/reg-sub:k"))))))
