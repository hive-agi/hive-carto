;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.verification-target-worker-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.formulas.emit :as emit]
            [hive-carto.cartography.formulas.verification-target-worker
             :as worker]
            [hive-spi.schema.registry :as reg])
  (:import [java.nio.file FileVisitOption Files Path]
           [java.nio.file.attribute FileAttribute]))

(defn- delete-tree!
  [^Path root]
  (with-open [paths (Files/walk root (make-array FileVisitOption 0))]
    (doseq [^Path path
            (reverse
             (sort-by #(.getNameCount ^Path %)
                      (iterator-seq (.iterator paths))))]
      (Files/deleteIfExists path))))

(defn- render-loader-case
  [base-ns]
  (let [base-path (str/replace base-ns "." "/")
        value-key (keyword base-ns "value")
        port-key (keyword base-ns "catalog")
        bindings
        {:base-ns base-ns
         :base-path base-path
         :port-name 'Catalog
         :methods [{:name 'fetch
                    :args '[id]
                    :in-schema value-key
                    :out-schema value-key}]
         :adapters []
         :value-objects {value-key [:int {:min 1 :max 10}]}}
        ctx {:bindings bindings :mode :greenfield}
        port-row
        {:role :port
         :slot :port
         :ns "?base-ns.port"
         :file "?src-dir/?base-path/port.clj"
         :forms [{:gen :poly/defprotocol}]}
        schema-row
        {:role :value-objects
         :slot :schema
         :ns "?base-ns.schema"
         :file "?src-dir/?base-path/schema.cljc"
         :forms [{:gen :schema/register-all}]}]
    {:value-key value-key
     :port-key port-key
     :port (:ok (emit/render-ns port-row ctx))
     :schema (:ok (emit/render-ns schema-row ctx))}))

(defn- materialized-files
  [root rendered order]
  (mapv
   (fn [slot]
     (let [{:keys [ns source]} (get rendered slot)
           path (io/file (str root) (str (name slot) ".clj"))]
       (spit path source)
       {:ns ns :path (str path) :role slot}))
   order))

(deftest target-worker-honors-closed-registry-load-order-and-global-collisions
  (let [id (str/replace (str (random-uuid)) "-" "")
        good-base (str "worker.formula.good" id)
        bad-base (str "worker.formula.bad" id)
        good (render-loader-case good-base)
        bad (render-loader-case bad-base)
        root (Files/createTempDirectory
              "formula-target-registry"
              (make-array FileAttribute 0))
        guarded-keys [(:value-key good) (:port-key good)]
        global-before (select-keys (reg/registered) guarded-keys)
        sentinels {(:value-key good) [:enum ::global-value]
                   (:port-key good) [:enum ::global-port]}
        loaded-nses
        [(symbol (get-in good [:schema :ns]))
         (symbol (get-in good [:port :ns]))
         (symbol (get-in bad [:schema :ns]))
         (symbol (get-in bad [:port :ns]))]]
    (try
      (reg/register-all! sentinels)
      (testing "declared port->schema order loads and never overwrites globals"
        (let [files (materialized-files root good [:port :schema])
              results (worker/load-files! files)
              schema-ns (symbol (get-in good [:schema :ns]))
              validate (ns-resolve schema-ns 'validate)]
          (is (= [:ok :ok] (mapv :status results)))
          (is (validate (:value-key good) 7))
          (is (validate (:port-key good)
                        ((ns-resolve schema-ns 'generate)
                         (:port-key good)
                         {:seed 42 :size 5})))
          (is (= sentinels
                 (select-keys (reg/registered) guarded-keys)))))
      (testing "reversed dependency order exposes the schema load error"
        (let [files (materialized-files root bad [:schema :port])
              results (worker/load-files! files)]
          (is (= [:error :ok] (mapv :status results)))
          (is (= "clojure.lang.Compiler$CompilerException"
                 (get-in results [0 :error :class])))))
      (finally
        (doseq [ns-sym loaded-nses]
          (when (find-ns ns-sym)
            (remove-ns ns-sym)))
        (reg/deregister-all! guarded-keys)
        (when (seq global-before)
          (reg/register-all! global-before))
        (delete-tree! root)))))