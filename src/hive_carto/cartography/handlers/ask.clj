;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.ask
  "Handlers for the `ask` / `understand` commands.

   Thin by construction, like `handlers.patterns`: both are one call into
   `cartography.ask`, which is the same call `q/ask` and `q/understand` make.
   The [CARTO-QUERY] epic's acceptance is that the two surfaces cannot answer
   differently, and the only way to guarantee that is for neither to hold logic.

   The wire carries strings, so the two EDN-shaped params — the question and a
   sample argument list — are read here and nowhere else."
  (:require [clojure.edn :as edn]
            [hive-carto.cartography.ask :as ask]
            [hive-carto.cartography.handlers.common
             :refer [text-result error-result coerce-int]]))

(defn- read-question
  "A question arrives as text. Read it as EDN when it reads as a collection or a
   keyword — that is how a saved-pattern key or an AST template survives the
   wire — and otherwise keep the string, which is what prose and a qn are."
  [s]
  (if-not (string? s)
    s
    (let [v (try (edn/read-string s) (catch Exception _ ::unreadable))]
      (if (or (keyword? v) (coll? v))
        v
        s))))

(def ^:private edn-rendered-params
  "Routed params that hold EDN data rather than text. JSON would print a keyword
   as its bare name, so these go back over the wire as EDN source."
  [:pattern :pattern-key])

(defn- render-params
  "Print the EDN-valued routed params with `pr-str`, so `:block/frontier` in a
   template is echoed as a keyword and not as the symbol-looking `block/frontier`."
  [params]
  (reduce (fn [m k] (if (contains? m k) (update m k pr-str) m))
          params
          edn-rendered-params))

(defn handle-ask
  "Answer one question, letting carto pick the modality."
  [{:keys [question scope limit] :as params}]
  (if-not question
    (error-result "ask needs :question — a saved-pattern keyword, an s-expression, a ns/name, or prose")
    (try
      (let [answer (ask/ask (read-question question)
                            (cond-> (assoc params :scope scope)
                              (coerce-int limit) (assoc :limit (coerce-int limit))))]
        (text-result (-> answer
                         (update :params render-params)
                         (assoc :command "ask"))))
      (catch clojure.lang.ExceptionInfo e
        (error-result (str (ex-message e) " " (pr-str (ex-data e)))))
      (catch Exception e
        (error-result (str "ask failed: " (ex-message e)))))))

(defn handle-understand
  "Definition, edges, blast radius and observed runtime behaviour for one qn.

   `:sample` is EDN source text for a vector of argument vectors. Supplying it
   INVOKES the function once per entry; omitting it invokes nothing, and the
   response says so rather than silently reporting structure alone."
  [{:keys [qn scope sample] :as params}]
  (if-not qn
    (error-result "understand needs :qn")
    (try
      (let [samples (when sample
                      (let [v (try (edn/read-string sample)
                                   (catch Exception _ ::unreadable))]
                        (when (sequential? v) v)))]
        (if (and sample (nil? samples))
          (error-result "understand :sample must be EDN source for a vector of argument vectors, e.g. \"[[1 2] [3 4]]\"")
          (text-result (assoc (ask/understand qn (cond-> (assoc params :scope scope)
                                                   samples (assoc :sample samples)))
                              :command "understand"))))
      (catch clojure.lang.ExceptionInfo e
        (error-result (str (ex-message e) " " (pr-str (ex-data e)))))
      (catch Exception e
        (error-result (str "understand failed: " (ex-message e)))))))
