;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.crystallize-test
  "Trifecta for crystallizing an applied formula-instance behind the memory
   port (hive-carto.cartography.formulas.crystallize), plus the handler seam:
   a landed apply on the canonical Clock port reaches the memory store, and a
   failing or absent store never changes the apply.

   Subject: `run-crystallize` takes an envelope, a scope and flags and answers
   what `crystallize!` returned (id elided: it is minted) together with what
   the in-memory store (`hive-spi.memory.stub`, the reference IMemoryStore)
   holds afterwards. No host store, no filesystem, no port 7910.

   Facets:
   - golden: applied, duplicate, preview-not-written, no-store
   - property: for any applied instance exactly one tagged entry is stored,
     and storing the same instance again adds none
   - mutation: writing a preview, skipping the duplicate check and dropping
     the instance tag must each break a golden case"
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-dsl.result :as r]
            [hive-spi.memory.ports :as ports]
            [hive-spi.memory.stub :as stub]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.formulas.crystallize :as crystallize]
            [hive-carto.cartography.handlers.formulas :as formulas]))

(def ^:private clock-bindings-edn
  "The canonical W3 clock port, as the wire-EDN string an MCP caller sends."
  (str "{:base-ns \"acme.time\" :base-path \"acme/time\" "
       ":src-dir \"src\" :test-dir \"test\" :port-name Clock "
       ":methods [{:name now-millis :args [] :in-schema [:map] "
       ":out-schema [:int {:min 1}] :doc \"Epoch millis.\"}] "
       ":adapters [{:key :system}] "
       ":value-objects {:acme.time/millis [:int {:min 1}]}}"))

(defn- applied-envelope [formula]
  {:command "carto_formula"
   :status :applied
   :preview? false
   :formula formula
   :delta {:mode :greenfield
           :bindings {:base-ns "acme.time" :port-name 'Clock}
           :ops [{:op :create-ns :file "src/acme/time/port.clj"
                  :ns "acme.time.port" :source "(ns acme.time.port)"}]}
   :certificate {:tier :malli :verdict :proven}
   :requirements {:tier :malli :facets #{}}
   :apply {:ok? true :files-changed ["src/acme/time/port.clj"]}})

(defn run-crystallize
  [{:keys [envelope scope seed? store?]}]
  (let [store (when store? (stub/create-store))
        _ (when (and store seed?) (crystallize/crystallize! store envelope scope))
        result (crystallize/crystallize! store envelope scope)
        held (if store
               (mapv #(select-keys % [:type :tags :project-id :duration])
                     (ports/query-entries store {}))
               [])]
    {:result (dissoc result :id)
     :id? (contains? result :id)
     :held held}))

(def ^:private cases
  {:applied   {:envelope (applied-envelope :dip-port) :scope "acme"
               :store? true :seed? false}
   :duplicate {:envelope (applied-envelope :dip-port) :scope "acme"
               :store? true :seed? true}
   :preview   {:envelope (assoc (applied-envelope :dip-port) :status :preview)
               :scope "acme" :store? true :seed? false}
   :no-store  {:envelope (applied-envelope :dip-port) :scope "acme"
               :store? false :seed? false}
   :no-scope  {:envelope (applied-envelope :multi-dispatch) :scope nil
               :store? true :seed? false}})

(def ^:private gen-input
  (gen/let [formula (gen/elements [:dip-port :multi-dispatch :demo])
            scope (gen/elements ["acme" "other" nil])
            seed? gen/boolean]
    {:envelope (applied-envelope formula) :scope scope
     :store? true :seed? seed?}))

(defn- one-tagged-entry?
  "However often the same instance is offered, the store holds exactly one
   entry, carrying the instance tag."
  [{:keys [held id?]}]
  (and (= 1 (count held))
       (boolean id?)
       (some #{crystallize/instance-tag} (:tags (first held)))))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta crystallize-contract
  hive-carto.cartography.formulas.crystallize-test/run-crystallize
  {:golden-path   "test/golden/cartography/formulas/crystallize.edn"
   :cases         cases
   :gen           gen-input
   :pred          (fn [out] (or (one-tagged-entry? out)
                                (= :duplicate (get-in out [:result :status]))))
   :property-type :pred
   :num-tests     100
   :mutations
   [["writes-a-preview"
     (fn [_] {:result {:status :stored} :id? true
              :held [{:tags [crystallize/instance-tag]}]})]
    ["no-duplicate-check"
     (fn [{:keys [seed?]}]
       {:result {:status :stored} :id? true
        :held (vec (repeat (if seed? 2 1) {:tags [crystallize/instance-tag]}))})]
    ["drops-instance-tag"
     (fn [_] {:result {:status :stored} :id? true
              :held [{:tags ["formula:dip-port"]}]})]]})

(deftest entry-is-deterministic-and-scoped
  (let [e (applied-envelope :dip-port)]
    (is (= (crystallize/instance-entry e "acme")
           (crystallize/instance-entry e "acme"))
        "no clock or id leaks into the content, so the hash is stable")
    (is (= "acme" (:project-id (crystallize/instance-entry e "acme"))))
    (is (not (contains? (crystallize/instance-entry e nil) :project-id)))
    (is (some #{"tier:malli" "verdict:proven" "formula:dip-port"
                "mode:greenfield"}
              (:tags (crystallize/instance-entry e "acme"))))))

(deftest a-store-that-throws-is-data-not-a-failure
  (let [boom (reify ports/IMemoryStore
               (find-duplicate [_ _ _ _] nil)
               (add-entry! [_ _] (throw (ex-info "store down" {}))))
        out (crystallize/crystallize! boom (applied-envelope :dip-port) "acme")]
    (is (= :failed (:status out)))
    (is (= "store down" (:error out)))))

(defn- clock-deps
  "Injected ports for a landed Clock apply: every certifier and the apply
   itself are stubs, the memory store is the reference store."
  [store crystallize-fn]
  {:pre-certify-fn (fn [_]
                     (r/ok {:certificate {:tier :malli :verdict :proven
                                          :obligations #{} :anchors #{}
                                          :evidence {}}
                            :facet-coverage {:covered #{}}}))
   :gate-fn (fn [_ _] (r/ok {:passed? true}))
   :resolve-scope-fn (fn [scope]
                       (r/ok {:scope scope
                              :project-dir (System/getProperty "java.io.tmpdir")}))
   :post-certify-fn (fn [_]
                      (r/ok {:certificate {:tier :malli :verdict :proven}
                             :gate {:pass? true}}))
   :apply-fn (fn [_ opts]
               (let [v ((:post-verify opts) {:files-changed ["src/acme/time/port.clj"]})]
                 (r/ok {:ok? true :post-verify (:ok v)
                        :files-changed ["src/acme/time/port.clj"]})))
   :crystallize-fn (or crystallize-fn
                       (fn [envelope scope]
                         (crystallize/crystallize! store envelope scope)))})

(def ^:private clock-request
  {:formula "dip-port" :mode "greenfield"
   :scope "acme-time" :bindings clock-bindings-edn
   :apply? true :preview? false})

(deftest landed-clock-apply-is-crystallized-through-the-port
  (let [store (stub/create-store)
        out (formulas/run-formula clock-request (clock-deps store nil))
        held (ports/query-entries store {})]
    (is (= :applied (:status out)))
    (is (= :stored (get-in out [:crystallized :status])))
    (is (= 1 (count held)))
    (let [entry (first held)]
      (is (some #{"formula-instance" "formula:dip-port" "mode:greenfield"}
                (:tags entry)))
      (is (= "acme-time" (:project-id entry)))
      (is (re-find #"acme\.time" (:content entry))
          "the clock bindings are in the remembered instance"))
    (testing "applying the identical instance again does not pile up entries"
      (let [again (formulas/run-formula clock-request (clock-deps store nil))]
        (is (= :duplicate (get-in again [:crystallized :status])))
        (is (= 1 (count (ports/query-entries store {}))))))))

(deftest crystallization-never-changes-the-apply
  (let [throwing (formulas/run-formula
                  clock-request
                  (clock-deps nil (fn [_ _] (throw (ex-info "memory down" {})))))
        preview (formulas/run-formula
                 (assoc clock-request :apply? false :preview? true)
                 (clock-deps nil (fn [& _] (throw (AssertionError. "must not run")))))
        refused (formulas/run-formula
                 clock-request
                 (assoc (clock-deps nil (fn [& _]
                                          (throw (AssertionError. "must not run"))))
                        :gate-fn (fn [_ _] (r/err :certificate/refused {}))))]
    (testing "a throwing memory port is reported, the apply stands"
      (is (= :applied (:status throwing)))
      (is (= :failed (get-in throwing [:crystallized :status])))
      (is (= "memory down" (get-in throwing [:crystallized :error]))))
    (testing "only a landed apply is crystallized"
      (is (= :preview (:status preview)))
      (is (not (contains? preview :crystallized)))
      (is (= :refused (:status refused)))
      (is (not (contains? refused :crystallized))))))
