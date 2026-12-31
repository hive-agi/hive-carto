;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.boundary-fn-trifecta-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.artisan.action-algebra.action :as action]
            [hive-carto.artisan.action-algebra.derive :as derive]
            [hive-carto.artisan.action-algebra.invert :as invert]
            [hive-carto.artisan.action-algebra.homoiconic :as fixture]))

(def source "(defn charge [amount]\n  (send-payment! amount)\n  :ok)")

(defn boundary-name [name]
  (let [act (action/action :action/extract-effect-to-boundary
                           {:qn "demo/charge" :effects #{:io}
                            :boundary-ns "demo.boundary" :boundary-fn name})
        derived (derive/extract-effect-bodies
                 {:source source :effects (:effects act) :boundary-fn (:boundary-fn act)})
        fixture-ctx (fixture/derive-ctx :extract-effect
                                      {:action act
                                       :ctx {:file-of {"demo/charge" "src/demo.clj"
                                                       "demo.boundary" "src/boundary.clj"}}}
                                      {"src/demo.clj" (str "(ns demo)\n" source)})]
    {:action-name (:boundary-fn act)
     :derived-name (:boundary-fn derived)
     :fixture-name (invert/def-name (get-in fixture-ctx [:proposed "demo.boundary"]))
     :created-qn (first (:created (invert/state-for act fixture-ctx)))}))

(deftrifecta explicit-boundary-name
  boundary-name
  {:golden-path "test/golden/action-algebra/boundary-fn.edn"
   :cases {:default nil :custom "send-payment"}
   :gen (gen/elements [nil "send-payment" "audit-payment"])
   :pred (fn [{:keys [derived-name fixture-name created-qn]}]
           (and (= derived-name fixture-name)
                (= created-qn (str "demo.boundary/" derived-name))))
   :num-tests 30
   :mutations [["ignore-explicit-name"
                (fn [name] (boundary-name nil))]
               ["undo-default-only"
                (fn [name] (assoc (boundary-name name)
                                  :created-qn "demo.boundary/charge-io"))]]})

(deftest explicit-name-differs-from-default
  (is (= "send-payment" (:derived-name (boundary-name "send-payment"))))
  (is (= "demo.boundary/charge-io" (:created-qn (boundary-name nil)))))
