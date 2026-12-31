;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.pedestal-routes-test
  (:require [clojure.test :refer [deftest is]]
            [hive-carto.cartography.detectors.pedestal-routes :as pedestal]))

(def ^:private handlers
  {:file "/fixture/flowers.clj"
   :sha256 "flower-source-digest"
   :text "(ns demo.flowers)
          (defn record-usage [ctx] (fn [_] ctx))
          (defn delete-usage [ctx] (fn [_] ctx))
          (defn routes [ctx]
            (let [chain []]
              #{[\"/api/flowers/usage\" :post (conj chain (record-usage ctx)) :route-name :usage]
                [\"/api/flowers/usage/:id\" :delete [chain (delete-usage ctx)] :route-name :delete-usage]
                [\"/api/flowers/usage\" :get [chain (record-usage ctx)]]}))
          (defn unmounted [ctx]
            #{[\"/api/flowers/unused\" :post [ctx (record-usage ctx)]]})"})

(def ^:private mount
  {:file "/fixture/server.clj"
   :sha256 "server-source-digest"
   :text "(ns demo.server
            (:require [clojure.set :as sets]
                      [demo.flowers :as flowers]
                      [io.pedestal.http.route :as route]))
          (defn preflight [path cors]
            [path :options [cors] :route-name :cors])
          (defn with-preflight [rows cors]
            (let [declared (remove #(= :options (second %)) rows)]
              (into (vec declared) (map #(preflight % cors)) (map first declared))))
          (defn mount [repo]
            (let [unused (flowers/unmounted repo)
                  inline #{[\"/flowers\" :post (conj [] (flowers/record-usage repo)) :route-name :legacy]}]
              (route/expand-routes
               (set (with-preflight (sets/union (flowers/routes repo) inline) ::route/cors)))))"})

(deftest follows-only-mounted-tables-with-aliased-handlers
  (let [{:keys [routes unresolved]}
        (pedestal/mounted-mutations [mount handlers] 'demo.server/mount)]
    (is (= [] unresolved))
    (is (= [[:post "/api/flowers/usage" 'demo.flowers/record-usage :usage]
            [:delete "/api/flowers/usage/:id" 'demo.flowers/delete-usage :delete-usage]
            [:post "/flowers" 'demo.flowers/record-usage :legacy]]
           (mapv (juxt :method :path :handler :route-name) routes)))
    (is (= ["/fixture/flowers.clj" "/fixture/flowers.clj" "/fixture/server.clj"]
           (mapv (comp :file :source) routes)))
    (is (= ["flower-source-digest" "flower-source-digest" "server-source-digest"]
           (mapv (comp :sha256 :source) routes)))
    (is (every? pos-int? (map (comp :line :source) routes)))))

(deftest reports-unknown-route-shapes-without-conjuring-actions
  (let [source (assoc mount :text
                     "(ns demo.server (:require [demo.flowers :as flowers]))
                      (defn mount [repo]
                        (concat (remove user-filter (flowers/routes repo))
                                (into [] user-transducer (flowers/routes repo))
                                (tenant-routes repo)))")
        {:keys [routes unresolved]}
        (pedestal/mounted-mutations [source handlers] 'demo.server/mount)]
    (is (empty? routes))
    (is (= #{:unknown-route-filter :unknown-route-transducer :unknown-route-builder}
           (set (map :reason unresolved))))))

(deftest an-interceptor-wrapper-preserves-the-mounted-action
  (let [prefix "(ns demo.server (:require [demo.flowers :as flowers]))
                (defn wrap [routes]
                  (into #{}
                        (map (fn [[path method chain & options]]
                               (if (vector? chain)
                                 (into [path method (conj (pop chain) filter-cost "
        suffix ")] options)
                                 (into [path method chain] options))))
                        routes))
                (defn mount [ctx] (wrap (flowers/routes ctx)))"
        inspect (fn [terminal]
                  (pedestal/mounted-mutations
                   [(assoc mount :text (str prefix terminal suffix)) handlers]
                   'demo.server/mount))
        normal (inspect "(peek chain)")
        changed (inspect "(first chain)")]
    (is (empty? (:unresolved normal)))
    (is (= [[:post "/api/flowers/usage" 'demo.flowers/record-usage :usage]
            [:delete "/api/flowers/usage/:id" 'demo.flowers/delete-usage :delete-usage]]
           (mapv (juxt :method :path :handler :route-name) (:routes normal))))
    (is (empty? (:routes changed)))
    (is (= [:unknown-route-transducer] (mapv :reason (:unresolved changed))))))

(deftest unresolved-routes-retain-their-http-target
  (let [source (assoc mount :text
                      "(ns demo.server)
                       (defn create-routes [operations]
                         #{[\"/photos\" :post (conj [] (:upload operations))]
                           [\"/unknown\" :any (conj [] some-handler)]})")
        {:keys [routes unresolved]}
        (pedestal/mounted-mutations [source] 'demo.server/create-routes)]
    (is (empty? routes))
    (is (= #{["/photos" :post :unresolved-handler]
             ["/unknown" nil :unknown-route-method]}
           (set (map (juxt :path :method :reason) unresolved))))))

(deftest source-paths-stay-inside-the-scope
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"scope-relative"
                        (pedestal/mutations-in-files "." ["/other/server.clj"] 'demo.server/mount)))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"inside the scope"
                        (pedestal/mutations-in-files "." ["../server.clj"] 'demo.server/mount))))

(deftest refuses-incomplete-source
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Could not read route source"
                        (pedestal/mounted-mutations
                         [(update mount :text str "\n(") handlers] 'demo.server/mount))))
