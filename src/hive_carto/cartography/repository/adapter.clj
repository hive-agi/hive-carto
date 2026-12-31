;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.repository.adapter
  "DefaultCartoAdapter: satisfies the full carto Repository protocol family,
   delegating each verb to `inner` when it implements the capability, else
   returning a typed :carto/capability-unsupported Result. Deferred planes
   (snippet/semantic/temporal/recursive/composed) land here as errors until a
   granular adapter is injected."
  (:require [hive-dsl.result :as r]
            [hive-carto.cartography.locator :as loc]
            [hive-carto.cartography.repository :as repo]
            [hive-carto.cartography.repository.granular :as gran]))

(defn- unsupported [cap] (r/err :carto/capability-unsupported {:cap cap}))

(defmacro ^:private delegate-or-err
  "Call (proto-fn inner & args) if inner satisfies proto, else unsupported."
  [proto proto-fn cap inner & args]
  `(if (satisfies? ~proto ~inner)
     (~proto-fn ~inner ~@args)
     (unsupported ~cap)))

(defrecord DefaultCartoAdapter [inner]
  repo/ICartoRepositoryRead
  (definition [_ qn sc] (delegate-or-err repo/ICartoRepositoryRead repo/definition :definition inner qn sc))
  (callers [_ qn sc] (delegate-or-err repo/ICartoRepositoryRead repo/callers :callers inner qn sc))
  (callers [_ qn sc rel] (delegate-or-err repo/ICartoRepositoryRead repo/callers :callers inner qn sc rel))
  (callees [_ qn sc] (delegate-or-err repo/ICartoRepositoryRead repo/callees :callees inner qn sc))
  (callees [_ qn sc rel] (delegate-or-err repo/ICartoRepositoryRead repo/callees :callees inner qn sc rel))
  (implements-of [_ qn sc] (delegate-or-err repo/ICartoRepositoryRead repo/implements-of :implements-of inner qn sc))
  (namespace-surface [_ n sc] (delegate-or-err repo/ICartoRepositoryRead repo/namespace-surface :namespace-surface inner n sc))
  (impact [_ qn sc d] (delegate-or-err repo/ICartoRepositoryRead repo/impact :impact inner qn sc d))

  repo/ICartoRepositoryWrite
  (assert-edge! [_ e sc] (delegate-or-err repo/ICartoRepositoryWrite repo/assert-edge! :assert-edge! inner e sc))
  (retract-edge! [_ id sc c] (delegate-or-err repo/ICartoRepositoryWrite repo/retract-edge! :retract-edge! inner id sc c))
  (transact-rows! [_ rows sc] (delegate-or-err repo/ICartoRepositoryWrite repo/transact-rows! :transact-rows! inner rows sc))

  repo/ICartoRawDatalog
  (-query [_ spec] (delegate-or-err repo/ICartoRawDatalog repo/-query :raw-datalog inner spec))

  repo/IGroundingRead
  (grounding [_ p sc] (delegate-or-err repo/IGroundingRead repo/grounding :grounding inner p sc))
  (grounding-batch [_ ps sc] (delegate-or-err repo/IGroundingRead repo/grounding-batch :grounding-batch inner ps sc))

  repo/IAnalyticRead
  (centrality [_ qn sc m] (delegate-or-err repo/IAnalyticRead repo/centrality :centrality inner qn sc m))
  (community [_ qn sc] (delegate-or-err repo/IAnalyticRead repo/community :community inner qn sc))

  repo/ISnippetRead
  (locate [_ qn sc] (delegate-or-err repo/ISnippetRead repo/locate :locate inner qn sc))
  (namespace-snippets [_ n sc] (delegate-or-err repo/ISnippetRead repo/namespace-snippets :namespace-snippets inner n sc))
  (form-content [_ eid] (delegate-or-err repo/ISnippetRead repo/form-content :form-content inner eid))

  repo/ISemanticRead
  (search-similar [_ t k o] (delegate-or-err repo/ISemanticRead repo/search-similar :search-similar inner t k o))
  (similar-to-form [_ eid k] (delegate-or-err repo/ISemanticRead repo/similar-to-form :similar-to-form inner eid k))

  repo/ITemporalCartoRead
  (as-of [_ spec t] (delegate-or-err repo/ITemporalCartoRead repo/as-of :as-of inner spec t))
  (history [_ eid] (delegate-or-err repo/ITemporalCartoRead repo/history :history inner eid))

  repo/IRecursiveTraversal
  (impact-recursive [_ qn sc] (delegate-or-err repo/IRecursiveTraversal repo/impact-recursive :impact-recursive inner qn sc))

  repo/IComposedRead
  (neighbors-ranked [_ qn sc o] (delegate-or-err repo/IComposedRead repo/neighbors-ranked :neighbors-ranked inner qn sc o))
  (concept-search [_ t sc o] (delegate-or-err repo/IComposedRead repo/concept-search :concept-search inner t sc o)))

(defn make-repository
  "Build the full carto Repository for `slot`: a SlotRepository wrapped in a
   DefaultCartoAdapter that satisfies every protocol.

   `:granular` is the ISnippetRead/ISemanticRead injection. When the key is
   ABSENT it defaults to the live KgSnippetSemanticAdapter (snippet/semantic
   planes wired). Pass `:granular nil` explicitly to force the degraded path
   (definition returns the :carto/capability-unsupported content marker,
   namespace-surface returns :carto/capability-unsupported)."
  [slot {:keys [locator analytic-slot] :as opts}]
  (let [granular (if (contains? opts :granular) (:granular opts) (gran/->granular))
        base (repo/->slot-repository slot {:locator (or locator (loc/kg-locator))
                                           :granular granular
                                           :analytic-slot analytic-slot})]
    (assert (every? #(satisfies? % base)
                    [repo/ICartoRepositoryRead repo/ICartoRepositoryWrite repo/ICartoRawDatalog
                     repo/IGroundingRead repo/IAnalyticRead]))
    (->DefaultCartoAdapter base)))
