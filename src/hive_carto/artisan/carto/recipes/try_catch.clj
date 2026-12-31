;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.recipes.try-catch
  "Built-in recipes for try/catch → hive-dsl sugar transformations.

   Patterns replaced:
   - (try X (catch Exception _ nil))    → (r/rescue nil X)
   - (try X (catch Exception _ {}))     → (r/rescue {} X)
   - (try X (catch Exception _ []))     → (r/rescue [] X)
   - (try X (catch Exception _ false))  → (r/rescue false X)

   Requires hive-dsl.result in affected files."
  (:require [hive-carto.carto-editing.recipe :refer [defrecipe find-and-rewrite]]))

;; =============================================================================
;; Silent try-catch → r/rescue
;; =============================================================================

(defrecipe replace-silent-try-catch
  "Replace (try X (catch Exception _ FALLBACK)) with (r/rescue FALLBACK X).

   Only nil, false, {}, and [] fallbacks are automatic. Named exception vars,
   complex handlers, Throwable catches, and non-literal fallbacks remain manual
   review because narrowing or discarding them could change semantics."
  {:tags [:cleanup :try-catch :hive-dsl :rescue]}
  [{:keys [paths]}]
  (find-and-rewrite
   {:pattern '(try ?body (catch Exception _ ?fallback))
    :paths   (or paths ["."])
    :rewrite-fn
    (fn [{:keys [bindings]}]
      (let [fallback (:fallback bindings)]
        (when (#{"nil" "false" "{}" "[]"} fallback)
          (str "(r/rescue " fallback " " (:body bindings) ")"))))
    :require-add {:ns "hive-dsl.result" :as "r"}}))

;; =============================================================================
;; try-effect sugar
;; =============================================================================

(defrecipe replace-try-effect
  "Replace (try (do-effect!) (catch Exception e {:error (ex-message e)}))
   with (r/try-effect (do-effect!)).

   Matches the common pattern where catch wraps the error in a map
   with :error key containing ex-message."
  {:tags [:cleanup :try-catch :hive-dsl :try-effect]}
  [{:keys [paths]}]
  (find-and-rewrite
   {:pattern     '(try ?body (catch Exception ?e {:error (ex-message ?e)}))
    :paths       (or paths ["."])
    :rewrite-fn  (fn [{:keys [bindings]}]
                   (str "(r/try-effect " (:body bindings) ")"))
    :require-add {:ns "hive-dsl.result" :as "r"}}))
