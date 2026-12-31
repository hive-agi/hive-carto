;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formula-mcp-surface-test
  "Trust-boundary contract for the blueprint-formula MCP command."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.formulas :as formulas]
            [hive-carto.cartography.op-schemas :as op-schemas]
            [hive-carto.cartography.tools :as tools]
            [hive-spi.schema.derive :as der]
            [hive-dsl.result :as r]
            [hive-spi.wire.edn :as wire]
            [hive-carto.cartography.handlers.common :as common]))

(defn- formula-op []
  (op-schemas/install!)
  (der/compile-op :carto/formula-args))

(deftest canonical-formula-command-is-dispatched-and-advertised
  (let [handlers @(requiring-resolve
                   'hive-carto.cartography.tools/handlers)
        commands (get-in tools/tool-def
                         [:inputSchema :properties "command" :enum])]
    (testing "one canonical command key reaches the formula handler"
      (is (identical? #'formulas/handle-formula (get handlers "formula")))
      (is (not (contains? handlers "carto_formula"))))
    (testing "tool schema advertises the canonical key"
      (is (some #{"formula"} commands))
      (is (not (some #{"carto_formula"} commands))))
    (testing "a scope-less formula is refused by name, never dispatched to cwd"
      (let [{:keys [text]} (tools/handle-codebase-map
                            {:command "carto_formula" :smell {}})]
        (is (string? text))
        (is (not (str/includes? text "Unknown command")))
        (is (str/includes? text "formula: refusing to write without an explicit scope"))))
    (testing "help exposes the public command"
      (is (str/includes? (:text (tools/handle-codebase-map {:command "help"}))
                         "formula")))))

(deftest formula-args-accept-explicit-and-rule-selection
  (let [{:keys [validate coerce->result]} (formula-op)
        explicit {:formula "dip-port"
                  :mode "brownfield"
                  :bindings "{:base-ns \"acme.orders\" :port-name OrderStore}"
                  :facts "{:carto/qns [\"acme.legacy/save!\"]}"
                  :scope "hive-knowledge"
                  :preview? true
                  :required-tier "generative"
                  :required-facets "#{:test/property :test/mutation}"}
        realized (assoc explicit
                        :bindings {:base-ns "acme.orders"
                                   :port-name 'OrderStore}
                        :facts {:carto/qns ["acme.legacy/save!"]}
                        :required-facets #{:test/property :test/mutation})
        selected {:smell
                  "{:smell/kind :case-on-kind :dispatch-key :kind}"
                  :threshold 0.85
                  :apply? false
                  :verification
                  {:samples-by-qn
                   {"acme.orders/route" [[{"kind" "new"}] [{"kind" "old"}]]}}}]
    (doseq [formula ["dip-port" "multi-dispatch"]]
      (is (validate (assoc explicit :formula formula)) formula))
    (is (validate realized))
    (is (validate selected))
    (testing "EDN wire values remain source text for safe boundary decoding"
      (let [result (coerce->result explicit)
            decoded-bindings
            (wire/read-edn-param (get-in result [:ok :bindings]))
            decoded-facets
            (wire/read-edn-param (get-in result [:ok :required-facets]))]
        (is (r/ok? result))
        (is (= "dip-port" (get-in result [:ok :formula])))
        (is (= "brownfield" (get-in result [:ok :mode])))
        (is (= "generative" (get-in result [:ok :required-tier])))
        (is (= {:base-ns "acme.orders" :port-name 'OrderStore}
               (:ok decoded-bindings)))
        (is (= #{:test/property :test/mutation}
               (:ok decoded-facets)))))))

(deftest formula-args-reject-forged-runtime-evidence-and-hooks
  (let [{:keys [validate]} (formula-op)
        forbidden [{:test-profile {:required-facets #{:test/property}}}
                   {:facet-coverage {:statuses {:test/property :ok}}}
                   {:test-result {:pass 999}}
                   {:post-test-profile {}}
                   {:post-facet-coverage {}}
                   {:post-test-result {}}
                   {:certificate {:tier :proof :verdict :proven}}
                   {:evidence {:claimed :proof}}
                   {:materializer identity}
                   {:ladder-runner identity}
                   {:test-runner identity}
                   {:pre-certify-fn identity}
                   {:post-certify-fn identity}
                   {:gate-fn identity}
                   {:apply-fn identity}
                   {:verification {:post-verify identity}}
                   {:verification {:post-verify :forged}}
                   {:verification {:scope "different-project"}}
                   {:verification
                    {:samples-by-qn {"acme.orders/route" [[identity]]}}}
                   {:bindings {:runtime-hook identity}}
                   {:required-tier :none}
                   {:skip-rescan? true}
                   {:verify-load? false}
                   {:rollback-on-load-fail? false}]]
    (doseq [request forbidden]
      (is (not (validate request)) (pr-str request)))))

(deftest formula-schema-is-closed-and-derived-for-mcp
  (let [schema (der/input-schema :carto/formula-args)
        props (:properties schema)]
    (is (= false (:additionalProperties schema)))
    (is (every? #(contains? props %)
                [:formula :mode :bindings :facts :smell :threshold :scope
                 :preview? :apply? :required-tier :required-facets
                 :verification]))
    (testing "non-JSON Clojure values advertise safe EDN source strings"
      (doseq [k [:bindings :facts :smell :required-facets]]
        (is (= "string" (get-in props [k :allOf 0 :type])) (name k))
        (is (= "application/edn"
               (get-in props [k :allOf 0 :contentMediaType]))
            (name k))))
    (testing "runtime evidence and callbacks never appear on the MCP surface"
      (is (not-any? #(contains? props %)
                    [:test-profile :facet-coverage :test-result
                     :post-test-result :materializer :post-verify])))))

(deftest the-mcp-injected-key-set-no-longer-makes-formula-unreachable
  ;; CARTO-FORMULA-PARAMS. Observed live: every key
  ;; below is stamped on by the MCP tool boundary, never sent by the caller, and
  ;; formula's closed check reported all eight as :formula/unexpected-params —
  ;; so the command answered nothing but that error for ANY argument set.
  (let [{:keys [text]} (tools/handle-codebase-map
                        {:command "formula"
                         :scope "hive-shape"
                         :smell "{:kind :case-ladder}"
                         :threshold 0.5
                         :preview? true
                         :agent_id "coordinator"
                         :_caller_id "coordinator"
                         :_caller_cwd "/home/charlie/PP/hive"})]
    (is (string? text))
    (is (not (str/includes? text "unexpected-params"))
        "the boundary's own keys are not caller params")
    (testing "the answer is now about the SMELL, not about the transport"
      (is (str/includes? text "selection")
          "input validation is past — the request reached its selector")
      (is (str/includes? text "invalid-smell")
          "a coordinate-less smell is refused on its own merits"))))

(deftest a-formula-batched-through-multi-is-not-refused-for-its-budget
  ;; multi.budget sets :timeout-ms on every op it dispatches; formula's closed
  ;; check refused it as :formula/unexpected-params.
  (doseq [budget [{:timeout-ms 30000} {:timeout 30}]]
    (let [{:keys [text]} (formulas/handle-formula
                          (merge {:scope "hive-shape"
                                  :smell "{:kind :case-ladder}"
                                  :preview? true}
                                 budget))]
      (is (string? text))
      (is (not (str/includes? text "unexpected-params")) (pr-str budget text))))
  (testing "through multi"
    (let [{:keys [text]} (tools/handle-multi
                          {:scope "hive-shape"
                           :ops [{:command "formula"
                                  :smell "{:kind :case-ladder}"
                                  :preview? true}]})]
      (is (string? text))
      (is (not (str/includes? text "unexpected-params")) text))))

(deftest accepted-params-are-the-schema-projection-not-a-second-list
  (let [declared (into #{}
                       (comp (filter vector?) (map first))
                       (get op-schemas/schemas :carto/formula-args))
        accepted @(requiring-resolve
                   'hive-carto.cartography.handlers.formulas/formula-param-keys)]
    (testing "the closed trust boundary is described ONCE"
      (is (= accepted (into declared (concat common/derived-param-keys
                                             common/budget-param-keys)))
          "the runtime check projects :carto/formula-args; it does not re-list it"))
    (testing "a key the handler reads must be declared, or it is dead over MCP"
      (is (contains? declared :post-tier)
          "run-formula folds a caller :post-tier into the gate, but the closed
           schema never declared it — undeclared, it could not be sent"))))
