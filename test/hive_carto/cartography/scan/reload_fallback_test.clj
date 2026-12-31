;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.reload-fallback-test
  "A swap seam that reverts a stale instance to the default says so once,
   naming the dropped instance's class, through the hive-spi log port.
   Witnessed through a stub ILogger installed on the port, never by
   redefining a concretion."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.scan.cljel-addon :as cljel-addon]
            [hive-carto.cartography.scan.reload-fallback :as fallback]
            [hive-carto.cartography.scan.render.parser :as parser]
            [hive-spi.log.ports :as log]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private instances [nil "a-string" 42 {:custom :parser} :kw])

(deftrifecta drop-warning
  hive-carto.cartography.scan.reload-fallback/drop-warning
  {:golden-path "test/golden/cartography/scan/reload-fallback-drop-warning.edn"
   :apply?      true
   :cases       {"parser-string" [:render-parser "ICartoParser" "a-string"]
                 "cljel-map"     [:cljel-source "ICljelAnalysisSource" {:custom :parser}]
                 "nil-instance"  [:render-parser "ICartoParser" nil]}
   :gen         (gen/tuple (gen/elements [:render-parser :cljel-source])
                           (gen/elements ["ICartoParser" "ICljelAnalysisSource"])
                           (gen/elements instances))
   :pred        (fn [s] (and (string? s) (str/includes? s "reverted to the default")))
   :num-tests   30
   :mutations   [["no-class"    (fn [seam proto _] (str "carto " (name seam) ": " proto " reverted to the default."))]
                 ["no-protocol" (fn [seam _ inst] (str "carto " (name seam) ": active " (some-> inst class .getName)))]]})

(defn- recording-logger
  "A stub ILogger that records every [level message] it is handed."
  [sink]
  (reify log/ILogger
    (log-event [_ level message] (swap! sink conj [level message]) nil)
    (logger-levels [_] #{:debug :info :warn :error})))

(defn- with-recording-logger
  "Run F with a recording logger installed on the port and restore the prior
   port state after. Returns the recorded events."
  [f]
  (let [sink  (atom [])
        prior (when (log/logger-set?) (log/get-logger))]
    (log/set-logger! (recording-logger sink))
    (try (f)
         (finally (if prior (log/set-logger! prior) (log/clear-logger!))))
    @sink))

(defn- warns [events] (filter #(= :warn (first %)) events))

(deftest render-parser-drop-warns-once-with-the-class
  (let [prior (parser/current-parser)]
    (try
      (let [events (with-recording-logger
                     (fn []
                       (parser/set-parser! "not-a-parser")
                       (is (= parser/default-parser (parser/current-parser)))
                       (is (= parser/default-parser (parser/current-parser)))))
            ws     (warns events)]
        (testing "one warn for one drop; the second read finds the default"
          (is (= 1 (count ws))))
        (is (str/includes? (second (first ws)) "java.lang.String"))
        (is (str/includes? (second (first ws)) "ICartoParser")))
      (finally (parser/set-parser! prior)))))

(deftest cljel-source-drop-warns-once-with-the-class
  (try
    (let [events (with-recording-logger
                   (fn []
                     (cljel-addon/set-source! {:not :a-source})
                     (cljel-addon/current-source)
                     (cljel-addon/current-source)))
          ws     (warns events)]
      (is (= 1 (count ws)))
      (is (str/includes? (second (first ws)) "PersistentArrayMap"))
      (is (str/includes? (second (first ws)) "ICljelAnalysisSource")))
    (finally (cljel-addon/set-source! nil))))

(deftest a-satisfying-instance-logs-nothing
  (let [events (with-recording-logger
                 (fn []
                   (parser/set-parser! parser/default-parser)
                   (parser/current-parser)
                   (cljel-addon/set-source! nil)
                   (cljel-addon/current-source)))]
    (is (empty? (warns events)))))

(deftest drop-warning-names-the-class
  (is (str/includes? (fallback/drop-warning :render-parser "ICartoParser" 42) "java.lang.Long")))
