;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.emit-test
  "Formula-kernel emitter tests: golden renderers, kondo teeth, hygiene lint
   (unit + generative), delta->patch monoid laws, greenfield sublattice
   property, required-entries coherence, and ?var substitution."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-dsl.result :as r]
            [hive-carto.artisan.carto.kernel.patch :as kp]
            [hive-carto.cartography.formulas.emit :as emit]
            [hive-carto.cartography.verify.rungs :as rungs]
            [hive-schemas.test :as hst]
            [hive-spi.schema.registry :as reg]
            [hive-test.golden :as golden]
            [malli.generator :as mg]
            [malli.core :as m]
            [hive-carto.cartography.formulas.faults :as faults]
            [hive-dsl.adt :as adt]))

;; =============================================================================
;; Fixed exemplar — the Clock dip-port
;; =============================================================================

(def clock-bindings
  "Fixed dip-port exemplar bindings (single no-arg method, one stub adapter)."
  {:base-ns "acme.time"
   :base-path "acme/time"
   :port-name 'Clock
   :methods [{:name 'now-millis
              :args []
              :in-schema [:map]
              :out-schema :acme.time/millis
              :doc "Epoch millis."}]
   :adapters [{:key :system}]
   :value-objects {:acme.time/millis [:int {:min 1}]}})

(def dip-port-nses
  "Hand-inlined greenfield dip-port blueprint rows (as in the formula EDN)."
  [{:role :port :slot :port
    :ns "?base-ns.port" :file "?src-dir/?base-path/port.clj"
    :forms [{:gen :poly/defprotocol}]}
   {:role :value-objects :slot :schema
    :ns "?base-ns.schema" :file "?src-dir/?base-path/schema.cljc"
    :forms [{:gen :schema/register-all}]}
   {:role :adapter :slot :in-memory
    :ns "?base-ns.adapters.in-memory"
    :file "?src-dir/?base-path/adapters/in_memory.clj"
    :forms [{:gen :poly/in-memory-adapter}]}
   {:role :adapter :slot :adapter
    :ns "?base-ns.adapters.?adapter-key"
    :file "?src-dir/?base-path/adapters/?adapter_key.clj"
    :for-each :adapters
    :forms [{:gen :poly/defrecord-stub} {:gen :poly/factory-fn}]}
   {:role :pipeline :slot :core
    :ns "?base-ns.core" :file "?src-dir/?base-path/core.clj"
    :forms [{:gen :cppb/pipeline-fns}]}
   {:role :boundary :slot :boundary
    :ns "?base-ns.boundary" :file "?src-dir/?base-path/boundary.clj"
    :forms [{:gen :cppb/boundary-fn}]}
   {:role :test :slot :core-test
    :ns "?base-ns.core-test" :file "?test-dir/?base-path/core_test.clj"
    :forms [{:gen :test/trifecta} {:gen :test/lsp-doseq}]}])

(defn- render-all
  "slot -> render-ns ok-value for every blueprint row over `bindings`.
   Rows with ns-level :for-each expand per adapter (keyed :adapter-<key>)."
  [bindings]
  (let [ctx {:bindings bindings :mode :greenfield}]
    (into {}
          (mapcat (fn [row]
                    (if (:for-each row)
                      (map (fn [ad]
                             [(keyword (str "adapter-" (name (:key ad))))
                              (:ok (emit/render-ns row (assoc ctx :adapter ad)))])
                           (:adapters bindings))
                      [[(:slot row) (:ok (emit/render-ns row ctx))]])))
          dip-port-nses)))

(defn- read-top-level-forms [source]
  (with-open [reader (java.io.PushbackReader.
                      (java.io.StringReader. source))]
    (binding [*read-eval* false]
      (loop [forms []]
        (let [form (read {:eof ::eof} reader)]
          (if (= ::eof form)
            forms
            (recur (conj forms form))))))))

(defn- security-case []
  (let [id (str/replace (str (random-uuid)) "-" "")
        base-ns (str "security.formula.case" id)]
    {:base-ns base-ns
     :base-path (str/replace base-ns "." "/")
     :marker (str (System/getProperty "java.io.tmpdir")
                  "/hive-formula-pwn-" id)}))

(defn- load-without-marker! [source ns-name marker]
  (let [marker-file (io/file marker)
        ns-sym (symbol ns-name)]
    (is (false? (.exists marker-file)))
    (try
      (load-string source)
      (is (false? (.exists marker-file)))
      (finally
        (when (find-ns ns-sym)
          (remove-ns ns-sym))
        (.delete marker-file)))))

(deftest protocol-doc-source-injection-is-inert
  (let [{:keys [base-ns base-path marker]} (security-case)
        payload (str "\") ) (spit " (pr-str marker)
                     " \"owned\") (defprotocol Replacement (safe [this] \"")
        bindings {:base-ns base-ns
                  :base-path base-path
                  :port-name 'SecurePort
                  :methods [{:name 'check
                             :args []
                             :in-schema :any
                             :out-schema :any
                             :doc payload}]
                  :adapters [{:key :memory}]
                  :value-objects
                  {(keyword base-ns "value") :any}}
        rendered (emit/render-ns (first dip-port-nses)
                                 {:bindings bindings :mode :greenfield})
        source (get-in rendered [:ok :source])
        forms (read-top-level-forms source)
        protocol-form (some #(when (= 'defprotocol (first %)) %) forms)
        method-form (last protocol-form)
        symbols (filter symbol? (tree-seq coll? seq forms))]
    (is (r/ok? rendered))
    (is (= '[ns defprotocol] (mapv first forms)))
    (is (= payload (last method-form)))
    (is (not-any? #{'spit} symbols))
    (load-without-marker! source (str base-ns ".port") marker)))

(deftest fallback-method-doc-escapes-schema-strings
  (let [{:keys [base-ns base-path marker]} (security-case)
        payload (str ":kind) (spit " (pr-str marker)
                     " \"owned\") (defmulti replacement \"")
        in-schema [:enum payload]
        bindings {:base-ns base-ns
                  :base-path base-path
                  :port-name 'SecurePort
                  :methods [{:name 'check
                             :args []
                             :in-schema in-schema
                             :out-schema :any}]
                  :adapters [{:key :memory}]
                  :value-objects
                  {(keyword base-ns "value") :any}}
        rendered (emit/render-ns (first dip-port-nses)
                                 {:bindings bindings :mode :greenfield})
        source (get-in rendered [:ok :source])
        forms (read-top-level-forms source)
        protocol-form (some #(when (= 'defprotocol (first %)) %) forms)
        method-form (last protocol-form)
        expected-doc (str "Contract: " (pr-str in-schema) " -> :any.")
        symbols (filter symbol? (tree-seq coll? seq forms))]
    (is (r/ok? rendered))
    (is (= expected-doc (last method-form)))
    (is (not-any? #{'spit} symbols))
    (load-without-marker! source (str base-ns ".port") marker)))

(deftest defmulti-doc-source-injection-is-inert
  (let [{:keys [base-ns base-path marker]} (security-case)
        payload (str ":kind) (spit " (pr-str marker)
                     " \"owned\") (defmulti replacement \"")
        in-schema [:enum payload]
        row {:role :port
             :slot :multi
             :ns "?base-ns.multi"
             :file "?src-dir/?base-path/multi.clj"
             :forms [{:gen :poly/defmulti-open}]}
        bindings {:base-ns base-ns
                  :base-path base-path
                  :multi-name 'route
                  :dispatch-key :kind
                  :in-schema in-schema
                  :out-schema :any
                  :variants [{:key :alpha}]
                  :value-objects
                  {(keyword base-ns "value") :any}}
        rendered (emit/render-ns row
                                 {:bindings bindings :mode :greenfield})
        source (get-in rendered [:ok :source])
        forms (read-top-level-forms source)
        multi-form (some #(when (= 'defmulti (first %)) %) forms)
        err-kw (keyword base-ns "unhandled")
        expected-doc
        (str "Open dispatch port on :kind. Contract: "
             (pr-str in-schema) " -> :any.\n"
             "Unhandled dispatch -> r/err " (pr-str err-kw)
             ". Extend via defmethod.")
        symbols (filter symbol? (tree-seq coll? seq forms))]
    (is (r/ok? rendered))
    (is (= '[ns defmulti defmethod] (mapv first forms)))
    (is (= expected-doc (nth multi-form 2)))
    (is (not-any? #{'spit} symbols))
    (load-without-marker! source (str base-ns ".multi") marker)))

(deftest a-harvested-default-branch-becomes-the-fallback-method
  ;; CARTO-MULTI-DISPATCH-DROPS-DEFAULT. `case` with a
  ;; default answers EVERY dispatch value. Converting it to an open multi whose
  ;; fallback returns r/err silently inverts the semantics of the unanticipated
  ;; case — the one the ladder was most deliberate about.
  (let [row {:role :port
             :slot :multi
             :ns "?base-ns.multi"
             :file "?src-dir/?base-path/multi.clj"
             :forms [{:gen :poly/defmulti-open}]}
        bindings {:base-ns "acme.orders"
                  :base-path "acme/orders"
                  :multi-name 'route
                  :dispatch-key :kind
                  :in-schema [:map [:kind :keyword]]
                  :out-schema :any
                  :variants [{:key :alpha}]
                  :value-objects {}
                  :harvest-arg 'order
                  :harvest-requires []}
        render (fn [b] (get-in (emit/render-ns row {:bindings b :mode :greenfield})
                               [:ok :source]))
        carried (render (assoc bindings :default-body "{:lane :manual}"))
        no-default (render bindings)]
    (testing "the ladder's own default branch is carried verbatim"
      (is (str/includes? carried "{:lane :manual}"))
      (is (str/includes? carried "[order]")
          "and is bound to the harvested argument, not the generic subject")
      (is (not (str/includes? carried "r/err"))
          "the error fallback is REPLACED, not added alongside")
      (is (not (str/includes? carried "hive-dsl.result"))
          "and its require goes with it"))
    (testing "a ladder with no default keeps the r/err fallback"
      (is (str/includes? no-default "r/err"))
      (is (str/includes? no-default "hive-dsl.result")))
    (testing "the docstring states which fallback the reader actually got"
      (is (str/includes? carried "the source ladder's own default branch"))
      (is (str/includes? no-default "Unhandled dispatch -> r/err")))))

(deftest render-time-generation-failure-surfaces-as-err
  (let [row {:role :test
             :slot :multi-test
             :ns "?base-ns.multi-test"
             :file "?test-dir/?base-path/multi_test.clj"
             :forms [{:gen :test/multi-contract}]}
        bindings {:base-ns "acme.orders"
                  :base-path "acme/orders"
                  :multi-name 'route
                  :dispatch-key :kind
                  :in-schema [:and :int [:> 10] [:< 5]]
                  :out-schema :any
                  :variants [{:key :alpha}]
                  :value-objects {(keyword "acme.orders" "value") :any}}
        rendered (emit/render-ns row {:bindings bindings :mode :greenfield})]
    (is (r/err? rendered))
    (is (= :formula/invalid-method-schema (:error rendered)))
    (is (some? (faults/fault-of rendered))
        "the refusal carries its FormulaFault")
    (is (= :formula/invalid-method-schema (:adt/variant rendered))
        ":error is the fault's variant, so adt-case dispatches on the result")))

(deftest unsafe-render-bindings-fail-closed-before-source-emission
  (let [{:keys [marker]} (security-case)
        executable-schema
        (list 'do (list 'spit marker "owned") :any)
        params-schema (reg/schema :hive.formula/dip-port-params)
        cases
        [[:namespace
          (assoc clock-bindings
                 :base-ns "safe) (spit \"/tmp/pwn\" \"owned\")")
          false]
         [:path
          (assoc clock-bindings :base-path "../../tmp")
          false]
         [:identifier
          (assoc clock-bindings
                 :port-name (symbol "Clock) (spit"))
          false]
         [:schema
          (assoc-in clock-bindings [:methods 0 :out-schema]
                    executable-schema)
          false]
         [:reserved-namespace
          (assoc clock-bindings
                 :base-ns "clojure.core"
                 :base-path "clojure/core")
          true]
         [:namespace-path-mismatch
          (assoc clock-bindings :base-path "acme/other")
          true]]]
    (doseq [[label bindings schema-valid?] cases]
      (is (= schema-valid? (m/validate params-schema bindings))
          (str label " schema boundary"))
      (let [rendered
            (emit/render-ns (second dip-port-nses)
                            {:bindings bindings :mode :greenfield})]
        (is (r/err? rendered) (str label " renderer boundary"))
        (is (= :formula/unsafe-binding (:error rendered)) (str label))))
    (is (false? (.exists (io/file marker))))))

;; =============================================================================
;; g1 — GOLDEN per rendered file (covers all 9 emit-form gens)
;; =============================================================================

(deftest golden-renderers
  (let [rendered (render-all clock-bindings)]
    (doseq [[slot fname] [[:schema "schema.edn"]
                          [:port "port.edn"]
                          [:in-memory "in_memory.edn"]
                          [:adapter-system "system.edn"]
                          [:core "core.edn"]
                          [:boundary "boundary.edn"]
                          [:core-test "core_test.edn"]]]
      (let [rendered-ns (get rendered slot)]
        (is (some? rendered-ns) (str slot " must render ok"))
        (golden/assert-golden (str "test/golden/formulas/dip_port/" fname)
                              (:source rendered-ns))))))

;; =============================================================================
;; g2 — KONDO TEETH: every rendered file passes the :structural rung
;; =============================================================================

(deftest kondo-teeth
  (let [tmp (str (java.nio.file.Files/createTempDirectory
                  "formulas-emit"
                  (make-array java.nio.file.attribute.FileAttribute 0)))]
    (doseq [[slot rendered-ns] (render-all clock-bindings)]
      (let [f (io/file tmp (:file rendered-ns))]
        (io/make-parents f)
        (spit f (:source rendered-ns))
        (let [report (rungs/run-ladder {:file (str f)} {:rungs #{:structural}})]
          (is (:all-ok report)
              (str slot " structural rung: " (pr-str (:reports report)))))))))

;; =============================================================================
;; g3 — HYGIENE unit: doctored alias flagged, golden sources clean
;; =============================================================================

(deftest hygiene-lint-teeth
  (let [rendered (render-all clock-bindings)
        core-src (:source (:core rendered))]
    (is (seq (emit/hygiene-lint (str/replace core-src "port/" "prt/")))
        "doctored alias must be flagged")
    (is (seq (emit/hygiene-lint "(ns a.b)\n\n(foo.bar/baz 1)\n"))
        "unrequired dotted qualifier must be flagged")
    (doseq [[slot rendered-ns] rendered]
      (is (empty? (emit/hygiene-lint (:source rendered-ns))) (str slot)))))

;; =============================================================================
;; g4 — MONOID LAWS: delta->patch is a monoid homomorphism into CartoPatch
;; =============================================================================

(def ^:private c1
  {:op :create-ns :slot :port :role :port :ns "acme.time.port"
   :file "src/acme/time/port.clj" :source "(ns acme.time.port)" :requires []})

(def ^:private c2
  {:op :create-ns :slot :core :role :pipeline :ns "acme.time.core"
   :file "src/acme/time/core.clj" :source "(ns acme.time.core)" :requires []})

(def ^:private n1
  {:op :noop :slot :schema :reason :already-converged})

(def ^:private a1
  {:op :add-require :file "src/acme/time/core.clj" :ns "acme.time.port" :as "port"})

(defn- delta-of
  "Minimal valid :hive.formula/delta wrapping `ops`."
  [ops]
  {:formula :dip-port
   :mode :greenfield
   :bindings {}
   :ops ops
   :allowed-new-edges []
   :obligation-audit {:allowed #{} :rejected #{}}})

(defn- flat
  [ops]
  (kp/flatten-patch (:ok (emit/delta->patch (delta-of ops)))))

(deftest delta->patch-laws
  (testing "identity: empty ops -> empty patch"
    (is (= [] (flat []))))
  (testing "noop unit: noop contributes nothing"
    (is (= (flat [c1]) (flat [c1 n1]))))
  (testing "homomorphism: patch of concat = concat of patches"
    (let [v1 [c1]
          v2 [c2 a1]]
      (is (= (flat (into v1 v2))
             (kp/flatten-patch
              (kp/concat-patch (:ok (emit/delta->patch (delta-of v1)))
                               (:ok (emit/delta->patch (delta-of v2)))))))))
  (testing "unknown op shape is rejected by delta validation"
    (let [res (emit/delta->patch (delta-of [{:op :never-op :slot :x}]))]
      (is (r/err? res))
      (is (= :formula/invalid-delta (:error res)))))
  (testing "move-forms lowers to delete+insert pairs targeting the new file"
    (let [mv {:op :move-forms :slot :port :qns ["acme.time.legacy/now"]
              :target-ns "acme.time.port" :target-file "src/acme/time/port.clj"
              :moves [{:qn "acme.time.legacy/now"
                       :file "src/acme/time/legacy.clj"
                       :source "(defn now [] 1)"}]}
          ops (flat [mv])]
      (is (= [:patch/delete-form :patch/insert-form] (mapv :adt/variant ops)))
      (is (= "src/acme/time/legacy.clj" (:file (first ops))))
      (is (= "src/acme/time/port.clj" (:file (second ops))))
      (is (= "(defn now [] 1)" (:body (second ops))))))
  (testing "rewrite-form lowers to replace-form"
    (let [rw {:op :rewrite-form :qn "acme.time.legacy/now"
              :file "src/acme/time/legacy.clj"
              :source "(defn now [] (port/now-millis))"}
          ops (flat [rw])]
      (is (= [:patch/replace-form] (mapv :adt/variant ops)))
      (is (= "(defn now [] (port/now-millis))" (:new-body (first ops)))))))

(deftest insert-before-create-not-additive
  (let [ins {:op :insert-form :slot :port :role :port :ns "acme.time.port"
             :file "src/acme/time/port.clj" :source "(defn f [] 1)" :requires []}]
    (testing "insert AFTER create of the same file is additive"
      (is (true? (emit/greenfield-additive?
                  (:ok (emit/delta->patch (delta-of [c1 ins])))))))
    (testing "insert BEFORE create of the same file is NOT additive"
      (is (false? (emit/greenfield-additive?
                   (:ok (emit/delta->patch (delta-of [ins c1])))))))
    (testing "insert into a never-created file is NOT additive"
      (is (false? (emit/greenfield-additive?
                   (:ok (emit/delta->patch (delta-of [c2 ins])))))))))

;; =============================================================================
;; g5 — SUBLATTICE property: greenfield ops lower to an additive patch
;; =============================================================================

(def ^:private gen-greenfield-ops
  (mg/generator (reg/schema [:vector {:max 6} :hive.formula/greenfield-op])))

(defn- coherentize-ops
  "Rewrite each :insert-form to target a file created by a PRECEDING
   :create-ns; drops insert-forms with no preceding create."
  [ops]
  (loop [remaining ops
         created []
         out []]
    (if-let [op (first remaining)]
      (case (:op op)
        :create-ns (recur (rest remaining) (conj created (:file op)) (conj out op))
        :insert-form (if (seq created)
                       (recur (rest remaining) created
                              (conj out (assoc op :file (first created))))
                       (recur (rest remaining) created out))
        (recur (rest remaining) created (conj out op)))
      out)))

(defn- never-created-file
  "A file provably not created by any :create-ns in `ops`."
  [ops]
  (let [created (into #{}
                      (comp (filter #(= :create-ns (:op %))) (map :file))
                      ops)]
    (loop [candidate "src/never/created.clj"]
      (if (contains? created candidate)
        (recur (str candidate ".x"))
        candidate))))

(def ^:private gen-sublattice-case
  (gen/let [ops gen-greenfield-ops
            coherent? gen/boolean]
    (let [coherent-ops (vec (coherentize-ops ops))]
      (if coherent?
        {:ops coherent-ops :coherent? true}
        {:ops (conj coherent-ops
                    {:op :insert-form :slot :extra :role :port :ns "never.created"
                     :file (never-created-file coherent-ops)
                     :source "(defn x [] 1)" :requires []})
         :coherent? false}))))

(defspec greenfield-sublattice 50
  (prop/for-all [{:keys [ops coherent?]} gen-sublattice-case]
    (let [res (emit/delta->patch (delta-of ops))]
      (and (r/ok? res)
           (= coherent? (emit/greenfield-additive? (:ok res)))
           (= (count (filter #(= :create-ns (:op %)) ops))
              (count (filter #(= :patch/create-file (:adt/variant %))
                             (kp/flatten-patch (:ok res)))))))))

;; =============================================================================
;; g6 — HYGIENE generative: every rendered blueprint file is alias-clean
;; =============================================================================

(def ^:private form-pool
  [[:int {:min 1}] :string [:map [:v :int]] [:vector :int]])

(def ^:private gen-bindings
  (gen/let [port-sym (gen/elements '[Clock Store Notifier])
            n-methods (gen/choose 1 3)
            argss (gen/vector (gen/elements [[] '[x]]) n-methods)
            ins (gen/vector (gen/elements form-pool) n-methods)
            outs (gen/vector (gen/elements form-pool) n-methods)
            n-adapters (gen/choose 1 2)
            vo-form (gen/elements form-pool)]
    (let [method-names (take n-methods '[m-alpha m-beta m-gamma])
          methods (mapv (fn [nm args in out]
                          {:name nm :args args :in-schema in :out-schema out})
                        method-names argss ins outs)
          adapters (mapv (fn [k] {:key k}) (take n-adapters [:system :redis]))]
      {:base-ns "acme.gen"
       :base-path "acme/gen"
       :port-name port-sym
       :methods methods
       :adapters adapters
       :value-objects {:acme.gen/vo vo-form}})))

(defspec render-hygiene-generative 25
  (prop/for-all [bindings gen-bindings]
    (let [ctx {:bindings bindings :mode :greenfield}]
      (every? (fn [row]
                (if (:for-each row)
                  (every? (fn [ad]
                            (let [res (emit/render-ns row (assoc ctx :adapter ad))]
                              (and (r/ok? res)
                                   (empty? (emit/hygiene-lint (:source (:ok res)))))))
                          (:adapters bindings))
                  (let [res (emit/render-ns row ctx)]
                    (and (r/ok? res)
                         (empty? (emit/hygiene-lint (:source (:ok res))))))))
              dip-port-nses))))

;; =============================================================================
;; g7 — COHERENCE: local map-required-entries agrees with hst/required-entries
;; =============================================================================

(deftest required-entries-coherence
  (doseq [f [[:map [:a :int]]
             [:map [:a {:optional true} :int]]
             [:and [:map [:a :int]] [:map [:b :int]]]
             :int
             [:vector :int]]]
    (is (= (map first (emit/map-required-entries f))
           (map first (hst/required-entries f)))
        (pr-str f))))

;; =============================================================================
;; g8 — subst-vars unit
;; =============================================================================

(deftest subst-vars-unit
  (testing "underscored token resolves kebab twin and re-underscores the value"
    (is (= "src/acme/time/adapters/in_memory.clj"
           (:ok (emit/subst-vars "?src-dir/?base-path/adapters/?adapter_key.clj"
                                 {:src-dir "src"
                                  :base-path "acme/time"
                                  :adapter-key "in-memory"})))))
  (testing "unknown var -> r/err :formula/unbound-var"
    (let [res (emit/subst-vars "?unknown-var/x" {})]
      (is (r/err? res))
      (is (= :formula/unbound-var (:error res))))))

(defn- def-value
  "Value of `(def <sym> <value>)` among `forms`."
  [forms sym]
  (some #(when (and (seq? %) (= 'def (first %)) (= sym (second %)))
           (nth % 2))
        forms))

(defn- head-form
  "First form in `forms` whose head symbol is `head`."
  [forms head]
  (some #(when (and (seq? %) (= head (first %))) %) forms))

(deftest formula-local-registry-resolves-multi-value-object-contracts
  (let [bindings
        (assoc clock-bindings
               :methods
               [{:name 'echo-millis
                 :args '[value]
                 :in-schema :acme.time/millis
                 :out-schema :acme.time/millis}]
               :value-objects
               {:acme.time/amount [:int {:min 1 :max 10}]
                :acme.time/millis
                [:map [:amount [:ref :acme.time/amount]]]})
        rendered (render-all bindings)
        schema-forms (read-top-level-forms (get-in rendered [:schema :source]))
        core-forms (read-top-level-forms (get-in rendered [:core :source]))
        test-forms (read-top-level-forms (get-in rendered [:core-test :source]))
        schema-source (get-in rendered [:schema :source])]
    (is (every? some? (map :source (vals rendered))))
    (testing "value objects load in dependency order"
      (is (= [:acme.time/amount :acme.time/millis]
             (def-value schema-forms 'value-object-load-order))))
    (testing "the dependency edge millis -> amount is emitted"
      (is (= #{:acme.time/amount}
             (get (def-value schema-forms 'value-object-dependencies)
                  :acme.time/millis))))
    (testing "the pipeline contract threads both value objects"
      (is (= '[:=> [:cat :acme.time/clock :acme.time/millis] :acme.time/millis]
             (second (nth (head-form core-forms 'm/=>) 2)))))
    (testing "the trifecta out-contract resolves the value object"
      (is (= '(schema/schema :acme.time/millis)
             (:out (nth (head-form test-forms 'hst/deftrifecta-from-schema) 3)))))
    (is (not (str/includes? schema-source "reg/register")))
    (is (r/ok?
         (emit/render-ns
          (second dip-port-nses)
          {:bindings
           (update clock-bindings
                   :value-objects
                   assoc
                   :acme.time/registry-map
                   [:map [:registry :string]])
           :mode :greenfield}))
        "a DDD map field named :registry is data, not a registry capability")))

(deftest emitted-schema-dependencies-are-explicit
  (let [rendered (render-all clock-bindings)
        required-nses
        (fn [slot]
          (into #{} (map :ns) (:requires (rendered slot))))]
    (is (not (contains? (required-nses :port) "acme.time.schema")))
    (is (contains? (required-nses :schema) "acme.time.port"))
    (doseq [slot [:in-memory :core :core-test]]
      (is (contains? (required-nses slot) "acme.time.schema")
          (str slot)))
    (is (= [:port :schema :in-memory :adapter
            :core :boundary :core-test]
           (mapv :slot dip-port-nses)))))

(deftest unbound-for-each-unit
  (let [row {:role :port :slot :port :ns "?base-ns.port"
             :file "?src-dir/?base-path/port.clj"
             :forms [{:gen :poly/defprotocol :for-each :widgets}]}
        res (emit/render-ns row {:bindings clock-bindings :mode :greenfield})]
    (is (r/err? res))
    (is (= :formula/unbound-for-each (:error res)))
    (is (= :widgets (:for-each res)))
    (is (some? (faults/fault-of res))
        "the refusal carries its FormulaFault")
    (is (= :formula/unbound-for-each (:adt/variant res))
        ":error is the fault's variant, so adt-case dispatches on the result")))

;; =============================================================================
;; FormulaFault taxonomy + render-stage precedence (data-driven gate chain)
;; =============================================================================

(def ^:private harvest-bindings
  "multi-dispatch bindings whose :variant-bodies are raw-spliced verbatim by
   :poly/defmethod-stub — the only renderer that injects caller-owned text, so
   the only lever that reaches the source-integrity gate."
  {:base-ns "acme.orders"
   :base-path "acme/orders"
   :multi-name 'route
   :dispatch-key :kind
   :harvest-arg 'subject
   :variants [{:key :alpha}]
   :value-objects {}})

(defn- harvest-row
  "methods-ns blueprint row rendering one raw variant body."
  []
  {:role :model
   :slot :methods
   :ns "?base-ns.methods"
   :file "?src-dir/?base-path/methods.clj"
   :forms [{:gen :poly/defmethod-stub :for-each :variants}]})

(defn- render-harvest [row bindings]
  (emit/render-ns row {:bindings bindings :mode :greenfield}))

(defn- fault-label
  "EXHAUSTIVE consumer of the FormulaFault sum. Adding or dropping a variant
   breaks THIS form at macro-expansion time — that is the whole point of the
   closed ADT."
  [fault]
  (adt/adt-case faults/FormulaFault fault
                :formula/unsafe-binding        :binding
                :formula/unsafe-render-target  :target
                :formula/invalid-method-schema :schema
                :formula/unbound-for-each      :for-each
                :formula/unparsable            :parse
                :formula/hygiene               :hygiene))

(defn- assert-typed-refusal
  "A render-ns refusal must (1) read as an error Result and NEVER as ok,
   (2) carry the FormulaFault whose :adt/variant IS the :error category, and
   (3) dispatch under the exhaustive adt-case consumer."
  [res variant label]
  (is (r/err? res) (str label " fails closed"))
  (is (false? (r/ok? res)) (str label " never reads as ok"))
  (is (nil? (:ok res)) (str label " carries no ok payload"))
  (is (= variant (:error res)) (str label " error category"))
  (is (some? (faults/fault-of res)) (str label " carries a FormulaFault"))
  (is (= variant (:adt/variant res)) (str label " :error = :adt/variant"))
  (is (keyword? (fault-label res)) (str label " dispatches under adt-case")))

(deftest render-stage-precedence-is-inspectable-data
  (testing "gate order is a literal ordered vector, not let-ok nesting"
    (is (= [:unsafe-binding :unsafe-render-target :emit-failure
            :unsafe-require-target :source-integrity]
           (mapv :id emit/render-stages))))
  (testing "every gate names a callable stage var and the key it produces"
    (is (every? var? (map :stage emit/render-stages)))
    (is (= [:ctx :target :emitted :requires :source]
           (mapv :produces emit/render-stages))))
  (testing "the chain's fault closure IS the closed FormulaFault sum"
    (is (= faults/fault-variants
           (into #{} (mapcat :faults) emit/render-stages)))))

(deftest unsafe-render-target-fails-closed
  (let [bindings (assoc harvest-bindings :variant-bodies {:alpha "subject"})
        bad-ns   (render-harvest (assoc (harvest-row) :ns "acme.orders/methods")
                                 bindings)
        bad-file (render-harvest (assoc (harvest-row) :file "methods.clj")
                                 bindings)]
    (assert-typed-refusal bad-ns :formula/unsafe-render-target :bad-ns)
    (is (= {:field :ns :reason :unsafe-namespace}
           (select-keys bad-ns [:field :reason])))
    (assert-typed-refusal bad-file :formula/unsafe-render-target :bad-file)
    (is (= {:field :file :reason :unsafe-path}
           (select-keys bad-file [:field :reason])))
    (is (r/ok? (render-harvest (harvest-row) bindings))
        "the same body renders clean once both targets are legal")))

(deftest unparsable-source-fails-closed
  (testing "a require alias smuggling a delimiter cannot reach disk"
    (let [bindings (assoc harvest-bindings
                          :harvest-requires [{:ns "clojure.string" :as "s]"}]
                          :variant-bodies {:alpha "(str \"s]/\" subject)"})
          res      (render-harvest (harvest-row) bindings)]
      (assert-typed-refusal res :formula/unparsable :bracket-injection)
      (is (= "acme.orders.methods" (:ns res)))
      (is (string? (:message res)) "the reader's own message is preserved")
      (is (nil? (:source res)) "a refused render never carries source"))))

(deftest hygiene-violation-fails-closed
  (testing "a raw body naming an unjustified alias is refused"
    (let [bindings (assoc harvest-bindings
                          :variant-bodies {:alpha "(zzz/boom subject)"})
          res      (render-harvest (harvest-row) bindings)]
      (assert-typed-refusal res :formula/hygiene :undeclared-alias)
      (is (= "acme.orders.methods" (:ns res)))
      (is (= #{"zzz"} (into #{} (map :alias) (:violations res))))
      (is (nil? (:source res)) "a refused render never carries source"))))

(deftest earlier-gate-wins-when-several-are-violated
  (testing "unsafe bindings (gate 1) outrank an unsafe render target (gate 2)"
    (let [both (render-harvest
                (assoc (harvest-row) :ns "acme.orders/methods")
                (assoc harvest-bindings
                       :base-path "acme/other"
                       :variant-bodies {:alpha "subject"}))]
      (assert-typed-refusal both :formula/unsafe-binding :binding-over-target)
      (is (= :namespace-path-mismatch (:reason both)))))
  (testing "an unsafe render target (gate 2) outranks an unbound :for-each (gate 3)"
    (let [both (render-harvest
                (-> (harvest-row)
                    (assoc :ns "acme.orders/methods")
                    (assoc :forms [{:gen :poly/defmethod-stub
                                    :for-each :widgets}]))
                (assoc harvest-bindings :variant-bodies {:alpha "subject"}))]
      (assert-typed-refusal both :formula/unsafe-render-target
                            :target-over-for-each)))
  (testing "an unsafe render target (gate 2) outranks a hygiene violation (gate 5)"
    (let [both (render-harvest
                (assoc (harvest-row) :ns "acme.orders/methods")
                (assoc harvest-bindings
                       :variant-bodies {:alpha "(zzz/boom subject)"}))]
      (assert-typed-refusal both :formula/unsafe-render-target
                            :target-over-hygiene))))

(deftest unbound-var-is-outside-the-taxonomy-but-still-fails-closed
  (testing "subst-vars owns :formula/unbound-var; it carries NO FormulaFault"
    (let [res (render-harvest (assoc (harvest-row) :ns "?no-such-name.methods")
                              (assoc harvest-bindings
                                     :variant-bodies {:alpha "subject"}))]
      (is (r/err? res) "still an error Result")
      (is (false? (r/ok? res)) "never reads as ok")
      (is (= :formula/unbound-var (:error res)))
      (is (nil? (faults/fault-of res))
          "absence of a FormulaFault is not a success signal")
      (is (nil? (:adt/variant res))))))

(deftest dip-port-target-qa-plan-is-closed
  (let [source (:source (:core-test (render-all clock-bindings)))
        manifest-form
        (some #(when (= '(def formula-test-manifest) (take 2 %)) %)
              (read-top-level-forms source))
        manifest (nth manifest-form 2)
        tests (:tests manifest)
        facets (set (map :facet tests))]
    (is (= 2 (:version manifest)))
    (is (= :planned (:status manifest))
        "emitter plan is not observed evidence")
    (is (= 200 (:planned-cases manifest)))
    (is (= :materialized-file (:cover-anchor-kind manifest)))
    (is (= :qualified-var (:subject-kind manifest)))
    (is (= #{:test/conformance :test/relation :test/contract
             :test/property :test/mutation :test/golden :test/integration}
           facets))
    (is (= {:reason :throwing-adapter-stubs
            :adapters #{:system}}
           (get-in manifest [:skips :test/lsp])))
    (is (not (contains? facets :test/lsp)))
    (is (every? (fn [{:keys [test-var engine subjects covers]}]
                  (and (string? test-var)
                       (keyword? engine)
                       (set? subjects)
                       (seq subjects)
                       (set? covers)
                       (seq covers)
                       (every? #(str/starts-with? % "file:") covers)))
                tests))
    (is (every? #(= 200 (:planned-cases %))
                (filter (comp #{:test.check} :engine) tests)))
    (is (= #{:malli.generator/check}
           (into #{} (comp (filter #(= :test/contract (:facet %)))
                           (map :engine))
                 tests)))
    (is (= #{:hive-test.mutation}
           (into #{} (comp (filter #(= :test/mutation (:facet %)))
                           (map :engine))
                 tests)))
    (is (= #{:hive-test.golden}
           (into #{} (comp (filter #(= :test/golden (:facet %)))
                           (map :engine))
                 tests)))
    (is (every? #(contains? (:covers %)
                            "file:src/acme/time/adapters/in_memory.clj")
                (filter (comp #{:test/conformance
                                :test/relation
                                :test/contract}
                              :facet)
                        tests)))
    (is (every? #(contains? (:covers %)
                            "file:src/acme/time/schema.cljc")
                tests))
    (is (some #(contains? (:subjects %)
                          "acme.time.schema/generator")
              tests))
    (is (some #(contains? (:subjects %)
                          "acme.time.schema/validate")
              tests))
    (is (some #(contains? (:subjects %)
                          "acme.time.schema/port-schema")
              tests))
    (is (not (re-find #"(?i)typed|ansatz|recife" (pr-str manifest))))))

(deftest dip-port-target-qa-source-has-teeth
  (let [rendered (render-all clock-bindings)
        source (:source (:core-test rendered))
        schema-source (:source (:schema rendered))
        memory-source (:source (:in-memory rendered))
        core-source (:source (:core rendered))
        golden-form
        (some #(when (= '(deftest now-millis-golden) (take 2 %)) %)
              (read-top-level-forms source))
        golden-source (pr-str golden-form)]
    (is (str/includes? source ":num-tests 200"))
    (is (str/includes? source ":rel (fn [qa-port qa-out]"))
    (is (str/includes? source
                       "(defspec now-millis-delegation-property 200"))
    (is (str/includes? source "(reify port/Clock"))
    (is (str/includes? source
                       "(swap! qa-calls conj [:now-millis])"))
    (is (str/includes? source
                       "(= [[:now-millis]] @qa-calls)"))
    (is (str/includes? source
                       "(hmut/deftest-mutations now-millis-mutation"))
    (is (str/includes? source "(gstore/memory-store"))
    (is (str/includes? golden-source "(ad/make-in-memory"))
    (is (not (str/includes? golden-source "(reify")))
    (is (not (str/includes? golden-source "qa-calls")))
    (is (str/includes? source
                       "(defspec now-millis-boundary-integration 200"))
    (is (not (str/includes? source "clock-lsp")))
    (is (not (str/includes? source "(catch")))
    (is (str/includes? source
                       "(schema/generator :acme.time/millis)"))
    (is (str/includes? source
                       "(schema/validate :acme.time/millis qa-actual)"))
    (is (str/includes? core-source "(schema/schema [:=>"))
    (is (str/includes? memory-source "(schema/schema [:map"))
    (is (str/includes? memory-source "(schema/generator seed-schema)"))
    (is (str/includes? schema-source "(mr/composite-registry"))
    (is (not (str/includes? schema-source "reg/register")))
    (is (not (re-find #"(?i)typed|ansatz|recife" source)))))

(deftest dip-port-semantic-collisions-fail-closed
  (let [method (first (:methods clock-bindings))
        cases
        [[:port-arg
          (assoc clock-bindings
                 :methods [(assoc method :args '[clock] :in-schema :int)])
          :port-arg-collision]
         [:duplicate-args
          (assoc clock-bindings
                 :methods [(assoc method :args '[x x] :in-schema :int)])
          :duplicate-method-args]
         [:generated-test-vars
          (assoc clock-bindings :methods [method method])
          :generated-test-var-collision]
         [:normalized-method-name
          (assoc clock-bindings
                 :methods [(assoc method :name 'readValue)
                           (assoc method :name 'read-value)])
          :normalized-method-name-collision]
         [:foreign-registry-key
          (assoc clock-bindings :value-objects {:other.project/millis :int})
          :registry-key-outside-base-namespace]
         [:builtin-registry-key
          (assoc clock-bindings
                 :base-ns "malli.core"
                 :base-path "malli/core"
                 :methods
                 [(assoc method :out-schema :malli.core/schema)]
                 :value-objects {:malli.core/schema :int})
          :builtin-registry-key-collision]
         [:generated-port-registry-key
          (assoc clock-bindings :value-objects {:acme.time/clock :int})
          :registry-key-collision]]]
    (doseq [[label bindings reason] cases]
      (let [rendered
            (emit/render-ns (second dip-port-nses)
                            {:bindings bindings :mode :greenfield})]
        (is (r/err? rendered) (str label))
        (is (= :formula/unsafe-binding (:error rendered)) (str label))
        (is (= reason (:reason rendered)) (str label))))
    (is (r/ok?
         (emit/render-ns
          (second dip-port-nses)
          {:bindings
           (assoc clock-bindings
                  :methods [(assoc method :out-schema
                                   :acme.time.domain/millis)]
                  :value-objects
                  {:acme.time.domain/millis :int})
           :mode :greenfield}))
        "base child namespace owns its registry keys")))

(deftest closed-registry-rejects-foreign-unknown-cyclic-and-executable-forms
  (let [method (first (:methods clock-bindings))
        cases
        [[:unknown-value-object
          (assoc clock-bindings
                 :value-objects
                 {:acme.time/millis :acme.time/missing})
          :unknown-schema-ref
          :acme.time/missing]
         [:cross-project-value-object
          (assoc clock-bindings
                 :value-objects
                 {:acme.time/millis :other.project/missing})
          :cross-project-schema-ref
          :other.project/missing]
         [:cycle
          (assoc clock-bindings
                 :value-objects
                 {:acme.time/a :acme.time/b
                  :acme.time/b :acme.time/a})
          :cyclic-schema-refs
          nil]
         [:explicit-ref-cycle
          (assoc clock-bindings
                 :value-objects
                 {:acme.time/a [:ref :acme.time/b]
                  :acme.time/b [:ref :acme.time/a]})
          :cyclic-schema-refs
          nil]
         [:unknown-explicit-ref
          (assoc clock-bindings
                 :value-objects
                 {:acme.time/millis [:ref :acme.time/missing]})
          :unknown-schema-ref
          :acme.time/missing]
         [:cross-project-explicit-ref
          (assoc clock-bindings
                 :value-objects
                 {:acme.time/millis [:ref :other.project/missing]})
          :cross-project-schema-ref
          :other.project/missing]
         [:nested-schema-registry
          (assoc clock-bindings
                 :value-objects
                 {:acme.time/millis
                  [:schema
                   {:registry
                    {:other.project/predicate [:fn :keyword]}}
                   :other.project/predicate]})
          :nested-schema-registry
          nil]
         [:nested-cyclic-registry
          (assoc clock-bindings
                 :value-objects
                 {:acme.time/millis
                  [:schema
                   {:registry
                    {:other.project/value :other.project/value}}
                   :other.project/value]})
          :nested-schema-registry
          nil]
         [:nested-ref-registry
          (assoc clock-bindings
                 :value-objects
                 {:acme.time/millis
                  [:ref
                   {:registry
                    {:other.project/predicate [:fn :keyword]}}
                   :other.project/predicate]})
          :nested-schema-registry
          nil]
         [:executable-predicate
          (assoc clock-bindings
                 :value-objects
                 {:acme.time/millis [:fn :keyword]})
          :executable-predicate-form
          nil]
         [:unknown-method-contract
          (assoc clock-bindings
                 :methods [(assoc method
                                  :out-schema :acme.time/missing)])
          :unknown-schema-ref
          :acme.time/missing]
         [:cross-project-method-contract
          (assoc clock-bindings
                 :methods [(assoc method
                                  :out-schema :other.project/millis)])
          :cross-project-schema-ref
          :other.project/millis]]]
    (doseq [[label bindings reason reference] cases]
      (let [rendered
            (emit/render-ns (first dip-port-nses)
                            {:bindings bindings :mode :greenfield})]
        (is (r/err? rendered) (str label))
        (is (= :formula/unsafe-binding (:error rendered)) (str label))
        (is (= reason (:reason rendered)) (str label))
        (when reference
          (is (= reference (:reference rendered)) (str label)))))))

(deftest emitted-dip-port-qa-runs-with-local-reference-generators
  (let [id (str/replace (str (random-uuid)) "-" "")
        base-ns (str "qa.formula.case" id)
        base-path (str/replace base-ns "." "/")
        id-key (keyword base-ns "id")
        value-key (keyword base-ns "value")
        count-key (keyword base-ns "count")
        port-key (keyword base-ns "catalog")
        guarded-keys [id-key value-key count-key port-key]
        global-before (select-keys (reg/registered) guarded-keys)
        bindings
        {:base-ns base-ns
         :base-path base-path
         :port-name 'Catalog
         :methods [{:name 'fetch
                    :args '[id]
                    :in-schema id-key
                    :out-schema value-key}
                   {:name 'entry-count
                    :args []
                    :in-schema [:map]
                    :out-schema count-key}]
         :adapters [{:key :system :fields '[endpoint]}]
         :value-objects
         {id-key [:int {:min 0 :max 20}]
          value-key [:string {:min 1 :max 8}]
          count-key [:int {:min 0 :max 20}]}}
        rendered (render-all bindings)
        order [:port :schema :in-memory :core :boundary :core-test]
        nses (mapv (comp symbol :ns rendered) order)
        schema-ns (symbol (str base-ns ".schema"))
        test-ns (symbol (str base-ns ".core-test"))]
    (try
      (doseq [slot order]
        (load-string (:source (rendered slot))))
      (let [manifest
            (var-get (ns-resolve test-ns 'formula-test-manifest))
            declared-vars (map (comp find-var symbol :test-var)
                               (:tests manifest))
            generate (ns-resolve schema-ns 'generate)
            validate (ns-resolve schema-ns 'validate)
            generated-value (generate value-key {:seed 42 :size 5})
            generated-port (generate port-key {:seed 42 :size 5})
            summary
            (binding [clojure.test/*test-out* (java.io.StringWriter.)]
              (clojure.test/run-tests test-ns))]
        (is (= generated-value
               (generate value-key {:seed 42 :size 5})))
        (is (validate value-key generated-value))
        (is (validate port-key generated-port))
        (is (= 14 (:test summary)))
        (is (zero? (:fail summary)))
        (is (zero? (:error summary)))
        (is (every? #(and (var? %) (:test (meta %))) declared-vars))
        (is (nil? (ns-resolve test-ns 'catalog-lsp)))
        (is (= :throwing-adapter-stubs
               (get-in manifest [:skips :test/lsp :reason])))
        (is (= global-before
               (select-keys (reg/registered) guarded-keys))))
      (finally
        (doseq [ns-sym (reverse nses)]
          ;; malli m/=> registrations are global and keyed by ns; remove-ns does not clear them
          (swap! @#'m/-function-schemas* update :clj dissoc ns-sym)
          (when (find-ns ns-sym)
            (remove-ns ns-sym)))))))