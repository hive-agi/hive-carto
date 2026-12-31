;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan-cljs-registration-index-test
  "Regression: the cljs form index
   under-counted re-frame-style registration forms — (reg-event-db ::k ...)
   and (reg-sub ::k ...) in one file collapsed onto the single qn
   `<ns>/k`, and write-form could not address either. Registration forms
   now index head-qualified: `<ns>/<head>:<kw-name>`
   (digest/form->qn is the single synthesis point; every index writer
   and the reconcile keep-set share it).

   Exercises carto's real scan path: adapters/get-outline (the injected
   IOutlineProvider over hive-knowledge.structural.core/outline) feeding
   collect/forms->entries and parser-pool worker/collect-from-outline.
   When the outline provider is unavailable (cold deps.edn without
   hive-knowledge) the outline-driven assertions are skipped."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.parser-pool.worker :as worker]
            [hive-carto.cartography.scan.adapters :as adapters]
            [hive-carto.cartography.scan.collect :as collect]
            [hive-carto.cartography.scan.digest :as digest]))

(def ^:private cljs-source
  (str "(ns payment-flow.auth\n"
       "  (:require [re-frame.core :as rf]\n"
       "            [clojure.spec.alpha :as s]))\n\n"
       "(rf/reg-event-db :payment-flow.auth/set-user\n"
       "  (fn [db [_ u]] (assoc db :user u)))\n\n"
       "(rf/reg-event-fx ::fetch-user\n"
       "  (fn [{:keys [db]} [_ id]] {:db db}))\n\n"
       "(rf/reg-sub :auth/current-user\n"
       "  (fn [db _] (:user db)))\n\n"
       "(rf/reg-event-db ::load-user\n"
       "  (fn [db [_ id]] (assoc db :loading id)))\n\n"
       "(rf/reg-sub ::load-user\n"
       "  (fn [db _] (:loading db)))\n\n"
       "(rf/reg-fx :navigate\n"
       "  (fn [[_ route]] (js/console.log route)))\n\n"
       "(rf/reg-cofx :now\n"
       "  (fn [cofx _] (assoc cofx :now 1)))\n\n"
       "(defn helper [x] (inc x))\n\n"
       "(s/def ::parcela int?)\n\n"
       "(println \"boot\")\n"))

(defn- temp-cljs-file
  [content]
  (let [f (doto (java.io.File/createTempFile "scan-cljs-reg-" ".cljs")
            .deleteOnExit)]
    (spit f content)
    (.getAbsolutePath f)))

(deftest form->qn-contract
  (testing "plain defs index as <ns>/<name>"
    (is (= "payment-flow.auth/helper"
           (digest/form->qn "payment-flow.auth" {:type :defn :name "helper"})))
    (is (= "payment-flow.auth/parcela"
           (digest/form->qn "payment-flow.auth" {:type :def :name "parcela"}))))
  (testing "registration forms index head-qualified as <ns>/<head>:<kw-name>"
    (is (= "payment-flow.auth/reg-event-db:set-user"
           (digest/form->qn "payment-flow.auth" {:type :reg-event-db :name "set-user"})))
    (is (= "payment-flow.auth/reg-sub:set-user"
           (digest/form->qn "payment-flow.auth" {:type :reg-sub :name "set-user"}))))
  (testing "registration kinds sharing a keyword never collapse"
    (is (not= (digest/form->qn "payment-flow.auth" {:type :reg-event-db :name "load-user"})
              (digest/form->qn "payment-flow.auth" {:type :reg-sub :name "load-user"})))))

(deftest cljs-registrations-index-through-carto-scan-path
  (let [path    (temp-cljs-file cljs-source)
        outline (adapters/get-outline path)]
    (if (nil? outline)
      (println "SKIP cljs-registrations-index-through-carto-scan-path:"
               "hive-knowledge.structural.core/outline unavailable"
               "(cold deps.edn without hive-knowledge)")
      (let [ns-name (:ns outline)
            entries (collect/forms->entries (:forms outline) path ns-name)]
        (is (= "payment-flow.auth" ns-name))
        (testing "every registration form produces a qn-addressable snippet entry"
          (is (some? (get entries "payment-flow.auth/reg-event-db:set-user")))
          (is (some? (get entries "payment-flow.auth/reg-event-fx:fetch-user")))
          (is (some? (get entries "payment-flow.auth/reg-sub:current-user")))
          (is (some? (get entries "payment-flow.auth/reg-fx:navigate")))
          (is (some? (get entries "payment-flow.auth/reg-cofx:now"))))
        (testing "same-keyword event + sub both survive (was a 2->1 collapse)"
          (is (some? (get entries "payment-flow.auth/reg-event-db:load-user")))
          (is (some? (get entries "payment-flow.auth/reg-sub:load-user"))))
        (testing "entry tags carry the synthesized qn and the form head"
          (let [entry (get entries "payment-flow.auth/reg-event-db:set-user")
                tags  (set (:tags entry))]
            (is (contains? tags "qn:payment-flow.auth/reg-event-db:set-user"))
            (is (contains? tags "form:reg-event-db"))
            (is (contains? tags "name:reg-event-db:set-user"))))
        (testing "plain defn and keyword spec keep their bare qns"
          (is (some? (get entries "payment-flow.auth/helper")))
          (is (some? (get entries "payment-flow.auth/parcela"))))
        (testing "form count is exact: 9 named forms + the ns form, anonymous call unindexed"
          (is (= 10 (count entries)))
          (is (= #{"payment-flow.auth/ns"
                   "payment-flow.auth/reg-event-db:set-user"
                   "payment-flow.auth/reg-event-fx:fetch-user"
                   "payment-flow.auth/reg-sub:current-user"
                   "payment-flow.auth/reg-event-db:load-user"
                   "payment-flow.auth/reg-sub:load-user"
                   "payment-flow.auth/reg-fx:navigate"
                   "payment-flow.auth/reg-cofx:now"
                   "payment-flow.auth/helper"
                   "payment-flow.auth/parcela"}
                 (set (keys entries)))))
        (testing "the parser-pool worker path synthesizes the same qns"
          (let [worker-entries (worker/collect-from-outline
                                {:outline      outline
                                 :ns-name      ns-name
                                 :signature-fn digest/form->signature
                                 :file         path})]
            (is (= (set (keys entries)) (set (keys worker-entries))))
            (is (some? (get worker-entries "payment-flow.auth/reg-sub:load-user")))))))))
