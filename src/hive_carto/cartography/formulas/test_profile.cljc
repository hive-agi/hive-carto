;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.test-profile
  "Pure QA policy for proof-carrying formula runs.

   A TestProfile says which executed test facets are mandatory. FacetCoverage
   records the evidence actually observed. `assess` derives shortfalls rather
   than trusting callers to submit redundant :missing/:uncovered fields."
  (:require [clojure.set :as set]
            [clojure.string :as str]))

(def NonBlankString
  [:and
   :string
   [:fn {:error/message "must contain non-whitespace characters"}
    (fn [s] (and (string? s) (not (str/blank? s))))]])

(def FacetStatus
  [:enum :ok :fail :skip])

(def TestProfile
  "Closed formula QA policy. Facets are qualified keywords so addons may extend
   the vocabulary without editing a central enum. A waiver must explain why the
   facet is inapplicable; it documents a shortfall but never enables auto-apply."
  [:map {:closed true}
   [:required-facets [:set {:min 1} :qualified-keyword]]
   [:min-generative-cases [:int {:min 1}]]
   [:waivers {:optional true} [:map-of :qualified-keyword NonBlankString]]])

(def FacetCoverage
  "Executed QA evidence. `covered-by` maps a successful facet to the changed
   qualified names it exercised. Coverage attached to absent/failed/skipped
   statuses is ignored by `assess`."
  [:map {:closed true}
   [:changed-qns [:set :string]]
   [:statuses [:map-of :qualified-keyword FacetStatus]]
   [:covered-by [:map-of :qualified-keyword [:set :string]]]
   [:generative-cases [:int {:min 0}]]])

(defn- facets-with-status
  [statuses wanted]
  (into #{}
        (keep (fn [[facet status]]
                (when (= wanted status) facet)))
        statuses))

(defn- uncovered-by-facet
  [changed-qns effective-required statuses covered-by]
  (into {}
        (keep (fn [facet]
                (when (= :ok (get statuses facet))
                  (let [uncovered
                        (set/difference changed-qns
                                        (set (get covered-by facet #{})))]
                    (when (seq uncovered)
                      [facet uncovered])))))
        effective-required))

(defn assess
  "Derive the QA verdict for `coverage` under `profile`.

   Rules:
   - no changed qns is the identity case: complete and identity-eligible;
   - any observed :fail refutes;
   - absent/skipped required facets, an undersized generative run, uncovered
     changed qns, or any waiver require review;
   - waived facets are removed from missing/skipped calculation, but a waiver
     itself remains a loud human-review gate."
  [{:keys [required-facets min-generative-cases waivers]}
   {:keys [changed-qns statuses covered-by generative-cases]}]
  (let [changed-qns (set changed-qns)]
    (if (empty? changed-qns)
      {:complete? true
       :identity-eligible? true
       :verdict :proven
       :missing-facets #{}
       :skipped-facets #{}
       :failed-facets #{}
       :waived-facets #{}
       :under-run? false
       :uncovered-by-facet {}
       :uncovered-qns #{}}
      (let [required-facets (set required-facets)
            statuses (or statuses {})
            covered-by (or covered-by {})
            waived-facets (set (keys waivers))
            effective-required (set/difference required-facets waived-facets)
            present-facets (set (keys statuses))
            missing-facets (set/difference effective-required present-facets)
            skipped-facets (set/intersection
                            effective-required
                            (facets-with-status statuses :skip))
            failed-facets (facets-with-status statuses :fail)
            under-run? (< (long (or generative-cases 0))
                          (long (or min-generative-cases 1)))
            uncovered-by-facet (uncovered-by-facet
                                  changed-qns effective-required
                                  statuses covered-by)
            uncovered-qns (reduce set/union #{} (vals uncovered-by-facet))
            review? (or (seq missing-facets)
                        (seq skipped-facets)
                        (seq waived-facets)
                        under-run?
                        (seq uncovered-qns))
            verdict (cond
                      (seq failed-facets) :refuted
                      review? :needs-review
                      :else :proven)]
        {:complete? (= :proven verdict)
         :identity-eligible? false
         :verdict verdict
         :missing-facets missing-facets
         :skipped-facets skipped-facets
         :failed-facets failed-facets
         :waived-facets waived-facets
         :under-run? under-run?
         :uncovered-by-facet uncovered-by-facet
         :uncovered-qns uncovered-qns}))))
