;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.unknown-param-seam-test
  "An undeclared carto_search param, and an unknown read-file mode, are
   refused at the public dispatch boundary (`tools/handle-codebase-map`) and
   nothing runs. Before: `search pattern=...`
   enumerated the scope as if it were matches, and `read-file mode=outline`
   answered a whole-file `auto` read."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.tools :as tools]))

(defn- dispatch
  "Run PARAMS through the boundary with a handler port that records whether it
   was reached. Answers [decoded-payload ran?]."
  [params]
  (let [ran? (atom false)]
    (binding [tools/*handler-of* (fn [_] (fn [_] (reset! ran? true)
                                           {:type "text" :text "{\"ran\":true}"}))]
      [(json/read-str (:text (tools/handle-codebase-map params)) :key-fn keyword)
       @ran?])))

(deftest search-refuses-a-pattern-without-query
  (let [[out ran?] (dispatch {:command "carto_search" :scope "hive-carto"
                              :pattern "BB_MCP_NREPL_PORT|HIVE_LAB_NREPL_PORT"})]
    (is (false? ran?) "nothing was searched")
    (is (= ["pattern"] (:unknown-params out)))
    (is (str/includes? (:error out) "pattern"))
    (is (str/includes? (:error out) "Accepted: "))
    (is (str/includes? (:error out) "name-pattern"))
    (is (not (some #{"pattern"}
                   (-> (:error out) (str/split #"Accepted: ") last
                       (str/split #"\. ") first (str/split #", "))))
        "pattern is not advertised as accepted for a tag search")))

(deftest search-still-takes-multi-search-params-with-a-query
  (let [[out ran?] (dispatch {:command "carto_search" :scope "hive-carto"
                              :query "scope guard" :pattern "(swap! ?a ?f)"
                              :modes ["semantic"]})]
    (is (nil? (:error out)))
    (is ran?)))

(deftest search-tag-params-pass
  (let [[out ran?] (dispatch {:command "carto_search" :scope "hive-carto"
                              :name-pattern "/scope/" :ns-pattern "hive-carto"
                              :form-type "defn" :limit 3})]
    (is (nil? (:error out)))
    (is ran?)))

(deftest read-file-refuses-an-unknown-mode
  (let [[out ran?] (dispatch {:command "read-file" :scope "hive-carto"
                              :file "/tmp/x.clj" :mode "outline"})]
    (is (false? ran?) "nothing was read")
    (is (str/includes? (:error out) "outline"))
    (doseq [m ["auto" "full" "minimal" "raw"]]
      (is (str/includes? (:error out) m) (str "names valid mode " m)))))

(deftest read-file-known-and-absent-modes-pass
  (doseq [m ["auto" "full" "minimal" "raw" :raw nil ""]]
    (testing (pr-str m)
      (let [[out ran?] (dispatch (cond-> {:command "read-file" :scope "hive-carto"
                                          :file "/tmp/x.clj"}
                                   (some? m) (assoc :mode m)))]
        (is (nil? (:error out)))
        (is ran?)))))
