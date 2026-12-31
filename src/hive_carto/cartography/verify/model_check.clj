(ns hive-carto.cartography.verify.model-check
  "ORTHOGONAL CARTO-VERIFY rung — recife (TLA+/TLC) model-checking.

   Model-checking verifies a TEMPORAL/behavioral property of a stateful spec by
   bounded exhaustive state exploration — a different AXIS from the linear
   strengthening ladder (structural < ... < proof), not a strengthening of it. It
   applies only to a target that carries a `:model-spec`; for a pure-function
   target it :skips. So it registers with :ladder? false: it RUNS and records its
   verdict in evidence, but a :skip here never caps the contiguous ladder (a pure
   fn proven at :proof is not regressed by an inapplicable model-check).

   DIP boundary: the recife adapter (`hive-recife.core/check!`, public MIT) is
   resolved lazily via requiring-resolve, so hive-knowledge never hard-depends on
   recife/TLC. Tests inject `:run-fn` instead. `check!` already returns
   {:status :ok|:fail|:skip :details ...}, a VerifyStatus verbatim.

   Requiring this ns self-registers the tier (vocabulary) + the verifier (rungs)
   — the IAddon opt-in seam, zero edits to core rungs/schema.

   Not opted into rung 3; an earlier design decision."
  (:require [hive-dsl.result :refer [rescue]]
            [hive-carto.cartography.verify.port :as port]
            [hive-carto.cartography.verify.rungs :as rungs]
            [hive-carto.cartography.verify.vocabulary :as vocab]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ^:private info
  "VerifierInfo self-description. :rung 5 is display order (it sorts alongside the
   proof rung); the orthogonal RANK 4.5 lives in the vocabulary, out of the
   contiguous ladder."
  {:rung 5 :key :model-check :label "recife TLA+/TLC model-check"
   :requires #{'hive-recife.core/check!}})

(defn- resolve-check
  "The recife check! fn: the injected `:run-fn` (DIP/test seam) if present, else
   the lazily-resolved public adapter, else nil (rung skips)."
  [config]
  (or (:run-fn config)
      (rescue nil (requiring-resolve 'hive-recife.core/check!))))

(defrecord ModelCheckVerifier [config]
  port/ICompileVerifier
  (report [_]
    (assoc info :available (some? (resolve-check config))))
  (verify [_ target]
    (let [spec  (or (:model-spec target) (get-in target [:opts :model-spec]))
          check (resolve-check config)
          rpt   (fn [status details]
                  {:rung 5 :key :model-check :status status :target target :details details})]
      (cond
        (nil? check) (rpt :skip {:reason :dependency-missing})
        (nil? spec)  (rpt :skip {:reason :no-model-spec})
        :else
        (let [{:keys [status details]}
              (rescue {:status :fail :details {:error :check-threw}} (check spec))]
          (rpt (or status :fail) (or details {})))))))

;; --- IAddon opt-in: requiring this ns wires the orthogonal rung, no core edit --
(vocab/register-tier!
 {:key :model-check :rank 4.5 :ladder? false :verifier? true
  :label "recife TLA+/TLC model-check"})

(rungs/register! (:key info) (->ModelCheckVerifier {}))
