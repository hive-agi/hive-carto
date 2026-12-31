;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.rules.builtin
  "The refusal rules the relocation planner ships with, plus the ordered chain
   registry the pure pipeline folds. One rule per refusal reason:

     :rule/target-clean      the target repo has uncommitted work (UNWAIVABLE)
     :rule/no-cycles         a dependency cycle among the moved namespaces
     :rule/all-rooted        a claimed file whose path contradicts its namespace
     :rule/on-target-layout  a target path off the target repo's source-roots

   Every built-in is :block, and none declares :rule/waivable?, so no waiver can
   downgrade one to a warning. A new refusal reason is a `register-rule!` call —
   never an edit to `build-manifest`.

   Contract:
     register-rule!  Rule -> Rule   (idempotent by :rule/id, order preserved;
                                     throws on a rule that fails core.rules/Rule)
     rule-chain      -> [Rule..]    (ordered snapshot)"
  (:require [clojure.string :as str]
            [hive-carto.relocate.core.rules :as rules]))

;; ---------------------------------------------------------------------------
;; registry (the OCP seam)
;; ---------------------------------------------------------------------------

(defonce ^:private registry (atom []))

(defn register-rule!
  "Add `rule` to the chain, idempotent by :rule/id: an existing id is replaced
   in place (chain order preserved), a new one appended. Throws when `rule`
   does not conform to core.rules/Rule. Returns the rule."
  [rule]
  (when-not (rules/valid-rule? rule)
    (throw (ex-info "invalid relocation rule" {:rule (dissoc rule :rule/check)})))
  (swap! registry
         (fn [chain]
           (if (some #(= (:rule/id rule) (:rule/id %)) chain)
             (mapv #(if (= (:rule/id rule) (:rule/id %)) rule %) chain)
             (conj chain rule))))
  rule)

(defn rule-chain
  "Ordered snapshot of the registered rule-chain."
  []
  @registry)

;; ---------------------------------------------------------------------------
;; the built-in rules
;; ---------------------------------------------------------------------------

(def target-clean-rule
  "Fires when the target repo carries uncommitted work. UNWAIVABLE: it declares
   no :rule/waivable?, so it always keeps :block."
  {:rule/id       :rule/target-clean
   :rule/severity :block
   :rule/check    (fn [draft]
                    (when-not (:manifest/target-clean? draft)
                      [{:violation/message  "the target repo has uncommitted work"
                        :violation/subjects []}]))})

(def no-cycles-rule
  "Fires when :manifest/cycles reports a dependency cycle among the moved
   namespaces. Subjects are the namespaces in the cycles."
  {:rule/id       :rule/no-cycles
   :rule/severity :block
   :rule/check    (fn [draft]
                    (when-let [cycles (seq (:manifest/cycles draft))]
                      [{:violation/message
                        (str "dependency cycle among moved namespaces: "
                             (str/join "; " (map #(str/join " -> " %) cycles)))
                        :violation/subjects
                        (into [] (distinct) (apply concat cycles))}]))})

(def all-rooted-rule
  "Fires when :manifest/unrooted lists a claimed file whose path is not
   consistent with its namespace, so no target path is derivable for it."
  {:rule/id       :rule/all-rooted
   :rule/severity :block
   :rule/check    (fn [draft]
                    (when-let [unrooted (seq (:manifest/unrooted draft))]
                      [{:violation/message
                        (str (count unrooted)
                             " claimed file(s) have no derivable source-root")
                        :violation/subjects (vec unrooted)}]))})

(def on-target-layout-rule
  "Fires when :manifest/off-target-layout lists a relocation whose target path
   lands off the target repo's declared source-roots."
  {:rule/id       :rule/on-target-layout
   :rule/severity :block
   :rule/check    (fn [draft]
                    (when-let [off (seq (:manifest/off-target-layout draft))]
                      [{:violation/message
                        (str (count off)
                             " relocation(s) land off the target repo's declared source-roots")
                        :violation/subjects (vec off)}]))})

(def registered
  "Load-time registration of the built-in chain, in report order."
  (mapv register-rule!
        [target-clean-rule no-cycles-rule all-rooted-rule on-target-layout-rule]))
