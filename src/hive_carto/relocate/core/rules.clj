;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.core.rules
  "The relocation refusal rule-chain — pure. A Rule pairs an id and a severity
   with a check over a DRAFT manifest (the manifest before :manifest/violations
   and :manifest/refuse? are attached). `apply-rules` folds a rule-seq over one
   draft into an ordered violation vector; `refuse?` reduces that vector to the
   gate decision.

   Contract:
     Rule         {:rule/id qualified-kw
                   :rule/severity :block | :warn
                   :rule/waivable? boolean (optional, default false)
                   :rule/check (fn [draft] -> [violation..])}
     apply-rules  [Rule..] draft ?waived -> [Violation..]
     blocking?    Violation -> boolean
     refuse?      [Violation..] -> boolean

   Two invariants:

     Severity provenance is the RULE. `apply-rules` stamps :rule/id and the
     rule's effective severity onto every violation and keeps only the
     Violation keys, so a check can neither downgrade itself nor smuggle extra
     keys into the manifest.

     The gate is fail-closed. Only :warn is advisory: any other severity —
     unknown, nil, or a check that throws, is missing, or answers with a
     non-violation value — blocks. A waiver downgrades a rule to :warn ONLY
     when that rule declares :rule/waivable? true; an unwaivable rule keeps its
     declared severity."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-carto.relocate.core.schema :as schema]))

(def Rule
  "A refusal rule value. :rule/check is a pure fn of the draft manifest
   returning a (possibly empty) collection of raw violations."
  [:map {:closed true}
   [:rule/id        :qualified-keyword]
   [:rule/severity  schema/Severity]
   [:rule/waivable? {:optional true} :boolean]
   [:rule/check     [:fn fn?]]])

(defn valid-rule?
  "True when `rule` conforms to Rule."
  [rule]
  (m/validate Rule rule))

;; ---------------------------------------------------------------------------
;; the gate decision
;; ---------------------------------------------------------------------------

(defn blocking?
  "True unless `violation` is explicitly advisory. Only :warn is advisory — a
   missing, nil or unrecognized severity blocks."
  [violation]
  (not= :warn (:rule/severity violation)))

(defn refuse?
  "True when any of `violations` blocks."
  [violations]
  (boolean (some blocking? violations)))

;; ---------------------------------------------------------------------------
;; folding a chain over a draft
;; ---------------------------------------------------------------------------

(defn- effective-severity
  "The severity `rule`'s violations carry. A waiver downgrades to :warn only a
   rule that declares :rule/waivable? true; every other rule keeps its declared
   severity."
  [rule waived]
  (if (and (true? (:rule/waivable? rule)) (contains? waived (:rule/id rule)))
    :warn
    (:rule/severity rule)))

(defn- ->violation
  "One raw check result, stamped with `rule-id` and `severity` and narrowed to
   the Violation keys."
  [rule-id severity raw]
  (let [msg  (:violation/message raw)
        subs (:violation/subjects raw)]
    {:rule/id            rule-id
     :rule/severity      severity
     :violation/message  (if (and (string? msg) (not (str/blank? msg)))
                           msg
                           (str "rule " rule-id " refused the plan"))
     :violation/subjects (if (coll? subs) (vec subs) [])}))

(defn- run-rule
  "Apply one rule to `draft`, yielding its violations. A check that throws, is
   missing, or answers with something other than a violation collection yields
   a single :block violation."
  [rule draft waived]
  (let [rule-id  (or (:rule/id rule) :rule/unknown)
        severity (effective-severity rule waived)]
    (try
      (let [check (:rule/check rule)
            _     (when-not (fn? check)
                    (throw (ex-info "rule carries no :rule/check fn" {:rule/id rule-id})))
            raw   (check draft)
            found (cond
                    (nil? raw)        []
                    (map? raw)        [raw]
                    (sequential? raw) raw
                    :else (throw (ex-info "rule check answered with a non-violation value"
                                          {:rule/id rule-id :value (pr-str raw)})))]
        (mapv #(->violation rule-id severity %) found))
      (catch Throwable t
        [{:rule/id            rule-id
          :rule/severity      :block
          :violation/message  (str "rule " rule-id " could not be evaluated: "
                                   (or (ex-message t) (.getName (class t))))
          :violation/subjects []}]))))

(defn apply-rules
  "Fold `rules` over the draft manifest in chain order, concatenating each
   rule's violations. `waived` is a coll of rule ids (default none) and
   downgrades only rules that declare :rule/waivable? true."
  ([rules draft] (apply-rules rules draft #{}))
  ([rules draft waived]
   (let [waived (set waived)]
     (into [] (mapcat #(run-rule % draft waived)) rules))))

;; ---------------------------------------------------------------------------
;; m/=> contract spine
;; ---------------------------------------------------------------------------

(def ^:private WaivedIds
  [:maybe [:or [:set :qualified-keyword] [:sequential :qualified-keyword]]])

(m/=> valid-rule? [:=> [:cat :any] :boolean])
(m/=> blocking?   [:=> [:cat :map] :boolean])
(m/=> refuse?     [:=> [:cat [:sequential :map]] :boolean])
(m/=> apply-rules
      [:function
       [:=> [:cat [:sequential Rule] :map] [:vector schema/Violation]]
       [:=> [:cat [:sequential Rule] :map WaivedIds] [:vector schema/Violation]]])
