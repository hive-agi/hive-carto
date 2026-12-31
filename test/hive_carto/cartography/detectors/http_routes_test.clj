;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.http-routes-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [hive-carto.cartography.tools :as carto])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- with-checkout [f]
  (let [root (.toFile (Files/createTempDirectory "carto-mounted-http-"
                                               (make-array FileAttribute 0)))
        source (io/file root "server.clj")]
    (try
      (f (str root) source)
      (finally
        (io/delete-file source true)
        (io/delete-file root true)))))

(defn- query [scope extra]
  (carto/handle-codebase-map
   (merge {:command "carto_detect" :detector "action-coverage/http-routes"
           :scope scope :qn "demo.routes/mount" :paths ["server.clj"] :limit 20}
          extra)))

(defn- payload [answer]
  (json/read-str (:text answer) :key-fn keyword))

(defn- mounted [path]
  (str "(ns demo.routes)\n"
       "(defn handler [ctx] ctx)\n"
       "(defn mount [ctx] #{[" (pr-str path) " :post (conj [] (handler ctx))]})\n"))

(deftest checkout-detector-rereads-source-through-the-native-command
  (with-checkout
    (fn [scope source]
      (spit source (mounted "/before"))
      (let [listed (payload (carto/handle-codebase-map {:command "carto_detect_list"}))
            initial (payload (query scope {}))
            clipped (payload (query scope {:limit 1}))
            before (into {} (map (juxt :kind identity)) (:results initial))]
        (is (some #(= "action-coverage/http-routes" (:key %)) (:detectors listed)))
        (is (= "checkout" (get-in initial [:cache :source])))
        (is (false? (:partial initial)))
        (is (nil? (:coverage initial)))
        (is (= {:path "/before" :method "post" :handler "demo.routes/handler"}
               (select-keys (get before "route") [:path :method :handler])))
        (is (= (:sha256 (get before "route")) (:sha256 (get before "source"))))
        (is (= 64 (count (:sha256 (get before "source")))))
        (is (true? (:partial clipped)))
        (is (= [2 1] ((juxt :total :count) clipped)))
        (spit source (mounted "/after"))
        (let [after (payload (query scope {}))
              rows (into {} (map (juxt :kind identity)) (:results after))]
          (is (= "/after" (:path (get rows "route"))))
          (is (not= (:sha256 (get before "source")) (:sha256 (get rows "source")))))))))

(deftest checkout-detector-keeps-gaps-and-refuses-outside-inputs
  (with-checkout
    (fn [scope source]
      (spit source (str "(ns demo.routes)\n"
                        "(defn mount [ctx] #{[\"/unknown\" :post (conj [] (:run ctx))]})\n"))
      (let [answer (payload (query scope {}))
            gap (some #(when (= "unresolved" (:kind %)) %) (:results answer))]
        (is (true? (:partial answer)))
        (is (= ["/unknown" "post" "unresolved-handler"]
               ((juxt :path :method :diagnostic) gap)))
        (is (some #(= "source" (:kind %)) (:results answer)))
        (is (re-find #"inside the scope" (:text (query scope {:paths ["../server.clj"]}))))
        (is (re-find #"Expected unique scope-relative" (:text (query scope {:paths []}))))))))
