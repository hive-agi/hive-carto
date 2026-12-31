;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.plan-test
  "Planner tests: greenfield create-ns lowering + additive sublattice,
   greenfield collision refusal, brownfield noop/rewrite/move planning for
   the case-ladder -> multi-dispatch refactor, and refusal teeth."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-carto.artisan.carto.kernel.patch :as kp]
            [hive-carto.cartography.formulas.emit :as emit]
            [hive-carto.cartography.formulas.emit-test :as emit-test]
            [hive-carto.cartography.formulas.plan :as plan]
            [hive-carto.cartography.formulas.registry :as registry]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]
            [hive-carto.cartography.formulas.rewrites :as rewrites]
            [hive-carto.cartography.formulas.laws :as flaws]))

(defn- shipped-entry
  "Parse a shipped formula resource -> validated entry (assert ok)."
  [fname]
  (let [res (registry/parse-entry (slurp (io/resource (str "carto/formulas/" fname))))]
    (is (r/ok? res) (str fname " must parse: " (pr-str (:error res))))
    (:ok res)))

;; =============================================================================
;; p1 — greenfield dip-port: 7 create-ns ops, additive, family edges
;; =============================================================================

(deftest greenfield-dip-port-plan
  (let [entry (shipped-entry "dip_port.edn")
        res (plan/plan entry {:bindings emit-test/clock-bindings
                              :mode :greenfield})
        delta (:ok res)]
    (is (r/ok? res) (pr-str (:error res)))
    (is (m/validate (reg/schema :hive.formula/delta) delta))
    (is (= 7 (count (:ops delta))))
    (is (every? #(= :create-ns (:op %)) (:ops delta)))
    (doseq [op (:ops delta)]
      (is (str/starts-with? (:source op) (str "(ns " (:ns op)))
          (str (:slot op) " source must open with its ns form")))
    (is (emit/greenfield-additive? (:ok (emit/delta->patch delta))))
    (is (seq (:allowed-new-edges delta)))
    (is (every? (fn [{:keys [from to]}]
                  (and (str/starts-with? from "acme.time")
                       (str/starts-with? to "acme.time")))
                (:allowed-new-edges delta)))
    (is (= {:allowed #{:hive.formula.law/additive-fresh-ns} :rejected #{}}
           (:obligation-audit delta)))))

;; =============================================================================
;; p2 — refusal teeth: collision, unsupported mode, rewrite misuse
;; =============================================================================

(deftest greenfield-collision-refused
  (let [entry (shipped-entry "dip_port.edn")
        res (plan/plan entry {:bindings emit-test/clock-bindings
                              :mode :greenfield
                              :facts {:nses #{"acme.time.port"} :forms {}}})]
    (is (r/err? res))
    (is (= :formula/ns-collision (:error res)))
    (is (= "acme.time.port" (:ns res)))))

(deftest unsupported-mode-refused
  (let [entry (shipped-entry "dip_port.edn")
        res (plan/plan entry {:bindings emit-test/clock-bindings
                              :mode :brownfield})]
    (is (r/err? res))
    (is (= :formula/unsupported-mode (:error res)))))

;; =============================================================================
;; p3 — brownfield multi-dispatch: the case-ladder refactor plan
;; =============================================================================

(def legacy-source
  "The brownfield exemplar: a case ladder switching on :event/kind."
  (str "(defn handle-event\n"
       "  [event]\n"
       "  (case (:event/kind event)\n"
       "    :created {:ok true}\n"
       "    :deleted {:ok true}))"))

(def event-facts
  {:nses #{"acme.events.legacy"}
   :forms {"acme.events.legacy/handle-event"
           {:file "src/acme/events/legacy.clj"
            :source legacy-source
            :args '[event]}}})

(def brown-bindings
  "Brownfield multi-dispatch bindings targeting the legacy case ladder."
  {:base-ns "acme.events"
   :base-path "acme/events"
   :multi-name 'handle-event
   :dispatch-key :event/kind
   :in-schema [:map [:event/kind :keyword]]
   :out-schema [:map [:ok :boolean]]
   :variants [{:key :created} {:key :deleted}]
   :value-objects {:acme.events/kind :keyword}
   :rewrites [{:qn "acme.events.legacy/handle-event"}]})

(deftest brownfield-multi-dispatch-plan
  (let [entry (shipped-entry "multi_dispatch.edn")
        res (plan/plan entry {:bindings brown-bindings
                              :mode :brownfield
                              :facts event-facts})
        delta (:ok res)]
    (is (r/ok? res) (pr-str (:error res)))
    (is (m/validate (reg/schema :hive.formula/delta) delta))
    (is (= 4 (count (filter #(= :create-ns (:op %)) (:ops delta)))))
    (let [rw (first (filter #(= :rewrite-form (:op %)) (:ops delta)))
          req (first (filter #(= :add-require (:op %)) (:ops delta)))]
      (is (some? rw))
      (is (= "src/acme/events/legacy.clj" (:file rw)))
      (is (str/includes? (:source rw) "multi/handle-event"))
      (is (str/includes? (:source rw) "[event]"))
      (is (= {:op :add-require :file "src/acme/events/legacy.clj"
              :ns "acme.events.multi" :as "multi"} req)))
    (is (some #(= {:from "acme.events.legacy" :to "acme.events.multi"} %)
              (:allowed-new-edges delta)))
    (is (some #(= {:from "acme.events.methods" :to "acme.events.multi"} %)
              (:allowed-new-edges delta)))
    (is (= #{:hive.formula.law/additive-fresh-ns}
           (get-in delta [:obligation-audit :rejected])))
    (let [patch (:ok (emit/delta->patch delta))]
      (is (false? (emit/greenfield-additive? patch)))
      (is (= 1 (count (filter #(= :patch/replace-form (:adt/variant %))
                              (kp/flatten-patch patch))))))))

(deftest brownfield-noop-for-existing-ns
  (let [entry (shipped-entry "multi_dispatch.edn")
        facts (update event-facts :nses conj "acme.events.schema")
        res (plan/plan entry {:bindings brown-bindings
                              :mode :brownfield
                              :facts facts})
        delta (:ok res)]
    (is (r/ok? res) (pr-str (:error res)))
    (is (= 3 (count (filter #(= :create-ns (:op %)) (:ops delta)))))
    (is (= [{:op :noop :slot :schema :reason :ns-exists}]
           (filterv #(= :noop (:op %)) (:ops delta))))))

;; =============================================================================
;; p3b — brownfield :on-exists :insert generates INTO an existing ns
;; =============================================================================

(defn- with-insert-on
  "Entry whose blueprint row at `slot` declares `:on-exists :insert`."
  [entry slot]
  (update-in entry [:blueprint :nses]
             (fn [rows]
               (mapv #(cond-> % (= slot (:slot %)) (assoc :on-exists :insert))
                     rows))))

(deftest brownfield-insert-into-existing-ns
  (let [entry (with-insert-on (shipped-entry "multi_dispatch.edn") :methods)
        facts (update event-facts :nses conj "acme.events.methods")
        res (plan/plan entry {:bindings brown-bindings
                              :mode :brownfield
                              :facts facts})
        delta (:ok res)
        ops (:ops delta)
        ins (first (filter #(= :insert-form (:op %)) ops))]
    (is (r/ok? res) (pr-str (:error res)))
    (is (m/validate (reg/schema :hive.formula/delta) delta))
    (testing "the existing ns is generated into, not skipped"
      (is (empty? (filter #(= :noop (:op %)) ops)))
      (is (some? ins))
      (is (= "acme.events.methods" (:ns ins)))
      (is (= :methods (:slot ins)))
      (is (= 3 (count (filter #(= :create-ns (:op %)) ops)))))
    (testing "inserted source is forms-only — the ns form is never re-emitted"
      (is (not (str/starts-with? (str/trim (:source ins)) "(ns ")))
      (is (str/includes? (:source ins) "defmethod")))
    (testing "the inserted forms' requires land on the existing file"
      (is (= [{:op :add-require :file "src/acme/events/methods.clj"
               :ns "acme.events.multi" :as "multi"}]
             (filterv #(and (= :add-require (:op %))
                            (= (:file ins) (:file %)))
                      ops))))
    (testing "the delta lowers to an insert-form patch"
      (let [patch (:ok (emit/delta->patch delta))]
        (is (some #(= :patch/insert-form (:adt/variant %))
                  (kp/flatten-patch patch)))))))

(deftest insert-row-without-on-exists-still-noops
  (let [entry (shipped-entry "multi_dispatch.edn")
        facts (update event-facts :nses conj "acme.events.methods")
        res (plan/plan entry {:bindings brown-bindings
                              :mode :brownfield
                              :facts facts})
        ops (:ops (:ok res))]
    (is (r/ok? res) (pr-str (:error res)))
    (is (= [{:op :noop :slot :methods :reason :ns-exists}]
           (filterv #(= :noop (:op %)) ops)))
    (is (empty? (filter #(= :insert-form (:op %)) ops)))))

(deftest insert-does-not-relax-greenfield-collision
  (let [entry (with-insert-on (shipped-entry "multi_dispatch.edn") :methods)
        res (plan/plan entry {:bindings (dissoc brown-bindings :rewrites)
                              :mode :greenfield
                              :facts {:nses #{"acme.events.methods"} :forms {}}})]
    (is (r/err? res))
    (is (= :formula/ns-collision (:error res)))))

;; =============================================================================
;; p4 — rewrite refusal teeth
;; =============================================================================

(deftest rewrite-teeth
  (let [entry (shipped-entry "multi_dispatch.edn")]
    (testing "rewrite in greenfield refused"
      (let [res (plan/plan entry {:bindings brown-bindings
                                  :mode :greenfield
                                  :facts event-facts})]
        (is (r/err? res))
        (is (= :formula/rewrite-in-greenfield (:error res)))))
    (testing "rewrite qn absent from facts refused"
      (let [res (plan/plan entry {:bindings (assoc brown-bindings :rewrites
                                                   [{:qn "acme.events.legacy/nope"}])
                                  :mode :brownfield
                                  :facts event-facts})]
        (is (r/err? res))
        (is (= :formula/unknown-qn (:error res)))))
    (testing "rewrite target without recorded args refused"
      (let [facts (update-in event-facts
                             [:forms "acme.events.legacy/handle-event"]
                             dissoc :args)
            res (plan/plan entry {:bindings brown-bindings
                                  :mode :brownfield
                                  :facts facts})]
        (is (r/err? res))
        (is (= :formula/missing-args (:error res)))))
    (testing "invalid params refused"
      (let [res (plan/plan entry {:bindings (dissoc brown-bindings :variants)
                                  :mode :brownfield
                                  :facts event-facts})]
        (is (r/err? res))
        (is (= :formula/invalid-params (:error res)))))))

(deftest harvested-brownfield-plan
  (let [entry (shipped-entry "multi_dispatch.edn")
        src (str "(defn- avail?\n"
                 "  \"Secret present?\"\n"
                 "  [spec]\n"
                 "  (case (:impl spec)\n"
                 "    :openrouter (some? (cfg/secret :openrouter))\n"
                 "    true))")
        facts {:nses #{"acme.emb.service"}
               :forms {"acme.emb.service/avail?"
                       {:file "src/acme/emb/service.clj"
                        :source src
                        :args '[spec]
                        :requires [{:ns "acme.emb.cfg" :as "cfg"}]}}}
        bindings {:base-ns "acme.emb" :base-path "acme/emb"
                  :multi-name 'secret-ok? :dispatch-key :impl
                  :in-schema [:map [:impl :keyword]] :out-schema :boolean
                  :variants [{:key :ollama} {:key :openrouter}]
                  :value-objects {:acme.emb/impl :keyword}
                  :rewrites [{:qn "acme.emb.service/avail?"}]}
        res (plan/plan entry {:bindings bindings :mode :brownfield :facts facts})
        delta (:ok res)]
    (is (r/ok? res) (pr-str (:error res)))
    (let [methods-op (first (filter #(= "acme.emb.methods" (:ns %)) (:ops delta)))
          rw (first (filter #(= :rewrite-form (:op %)) (:ops delta)))]
      (testing "harvested branch becomes the defmethod body"
        (is (str/includes? (:source methods-op)
                           "(some? (cfg/secret :openrouter))")))
      (testing "branchless variant takes the ladder default, not a stub"
        (is (str/includes? (:source methods-op) ":ollama\n  [spec]\n  true"))
        (is (not (str/includes? (:source methods-op) "not-implemented"))))
      (testing "harvested alias rides into the methods ns requires"
        (is (str/includes? (:source methods-op) "[acme.emb.cfg :as cfg]")))
      (testing "delegation wrapper preserves defn- visibility"
        (is (str/starts-with? (:source rw) "(defn- avail?"))))
    (testing "ladderless rewrite target refused"
      (let [facts' (assoc-in facts
                             [:forms "acme.emb.service/avail?" :source]
                             "(defn- avail?\n  [spec]\n  true)")
            res' (plan/plan entry {:bindings bindings :mode :brownfield
                                   :facts facts'})]
        (is (r/err? res'))
        (is (= :formula/no-ladder (:error res')))))))

(deftest a-planned-ladder-conversion-is-body-faithful
  (let [entry (shipped-entry "multi_dispatch.edn")
        src (str "(defn- avail?\n  [spec]\n  (case (:impl spec)\n"
                 "    :openrouter (some? (cfg/secret :openrouter))\n"
                 "    :gift (+ 1 2)\n    true))")
        facts {:nses #{"acme.emb.service"}
               :forms {"acme.emb.service/avail?"
                       {:file "src/acme/emb/service.clj" :source src :args '[spec]
                        :requires [{:ns "acme.emb.cfg" :as "cfg"}]}}}
        bindings {:base-ns "acme.emb" :base-path "acme/emb"
                  :multi-name 'secret-ok? :dispatch-key :impl
                  :in-schema [:map [:impl :keyword]] :out-schema :boolean
                  :variants [{:key :ollama} {:key :openrouter} {:key :gift}]
                  :value-objects {:acme.emb/impl :keyword}
                  :rewrites [{:qn "acme.emb.service/avail?"}]}
        delta (:ok (plan/plan entry {:bindings bindings :mode :brownfield :facts facts}))
        law #{:hive.formula.law/preserves-total-domain}
        ;; `op-pred` judges the OP; only ops carrying a :source are rewritten.
        edit-src (fn [op-pred f]
                   (update delta :ops
                           (fn [ops]
                             (mapv #(if (and (:source %) (op-pred %))
                                      (update % :source f)
                                      %)
                                   ops))))
        in-methods (partial edit-src #(= "acme.emb.methods" (:ns %)))
        permuted (in-methods #(str/replace % "(+ 1 2)" "(some? (cfg/secret :openrouter))"))
        fallback-form "(defmethod secret-ok? ::unhandled"
        ;; The fallback is emitted into the multi ns, not the methods ns. Match
        ;; the defmethod FORM, not the `:default ::unhandled` in the defmulti, so
        ;; the emitted fallback itself is what goes away.
        no-fallback (edit-src #(str/includes? (:source %) fallback-form)
                              (fn [s] (subs s 0 (str/index-of s fallback-form))))
        wrong-fallback (edit-src #(str/includes? (:source %) fallback-form)
                                 (fn [s]
                                   (str (subs s 0 (+ (str/index-of s fallback-form)
                                                     (count fallback-form)))
                                        " [spec] (r/err :nope {}))")))]
    (testing "the delta records what each ladder branch answered"
      (is (= {:openrouter "(some? (cfg/secret :openrouter))" :gift "(+ 1 2)"}
             (get-in delta [:harvest :ladder-bodies])))
      (is (= "true" (get-in delta [:harvest :ladder-default])))
      (is (= "spec" (get-in delta [:harvest :harvest-arg]))))
    (testing "the planned methods AND the carried fallback answer what the ladder answered"
      (is (empty? (flaws/unsatisfied law {:delta delta}))))
    (testing "the same plan with :gift answering :openrouter's body is refused"
      (is (= law (flaws/unsatisfied law {:delta permuted}))))
    (testing "a fallback that stopped answering the ladder's default is refused"
      (is (= law (flaws/unsatisfied law {:delta wrong-fallback}))))
    (testing "no emitted fallback at all, where the ladder answered a default, is refused"
      (is (= law (flaws/unsatisfied law {:delta no-fallback}))))))

(def meta-private-source
  "Same ladder as the defn- exemplar, private via NAME metadata."
  (str "(defn ^:private avail?\n"
       "  \"Secret present?\"\n"
       "  [spec]\n"
       "  (case (:impl spec)\n"
       "    :openrouter (some? (cfg/secret :openrouter))\n"
       "    true))"))

(deftest metadata-private-visibility-preserved
  (let [entry (shipped-entry "multi_dispatch.edn")
        facts {:nses #{"acme.emb.service"}
               :forms {"acme.emb.service/avail?"
                       {:file "src/acme/emb/service.clj"
                        :source meta-private-source
                        :args '[spec]
                        :requires [{:ns "acme.emb.cfg" :as "cfg"}]}}}
        bindings {:base-ns "acme.emb" :base-path "acme/emb"
                  :multi-name 'secret-ok? :dispatch-key :impl
                  :in-schema [:map [:impl :keyword]] :out-schema :boolean
                  :variants [{:key :ollama} {:key :openrouter}]
                  :value-objects {:acme.emb/impl :keyword}
                  :rewrites [{:qn "acme.emb.service/avail?"}]}
        res (plan/plan entry {:bindings bindings :mode :brownfield :facts facts})
        rw (first (filter #(= :rewrite-form (:op %)) (:ops (:ok res))))]
    (is (r/ok? res) (pr-str (:error res)))
    (testing "harvest-ladder reads ^:private off the name, not the defn head"
      (is (true? (:private? (:ok (rewrites/harvest-ladder meta-private-source
                                                      :impl))))))
    (testing "delegation wrapper must not widen visibility"
      (is (str/starts-with? (:source rw) "(defn- avail?"))
      (is (not (str/starts-with? (:source rw) "(defn avail?"))))
    (testing "defn- syntax stays private too"
      (is (true? (:private? (:ok (rewrites/harvest-ladder
                                  (str/replace meta-private-source
                                               "(defn ^:private avail?"
                                               "(defn- avail?")
                                  :impl))))))
    (testing "a plain public defn stays public"
      (is (false? (:private? (:ok (rewrites/harvest-ladder
                                   (str/replace meta-private-source
                                                "(defn ^:private avail?"
                                                "(defn avail?")
                                   :impl))))))))
