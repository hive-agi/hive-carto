;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.common-trifecta-test
  "Schema-derived facets for the handler param-coercion layer, driven by the
   `m/=>` contracts in `handlers.common`."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: coerce-bool answers the boolean the text names, nil for anything else.
(hst/deftrifecta-from-schema coerce-bool-reads-the-named-boolean
  common/coerce-bool
  {:in  (cio/in #'common/coerce-bool)
   :out (cio/out #'common/coerce-bool)
   :rel (fn [[v] out]
          (cond (boolean? v) (= v out)
                (string? v)  (= out (get {"true" true "false" false} (str/lower-case v)))
                :else        (nil? out)))
   :num-tests 200})

;; THEOREM: a preview flag is false only for nil, false and the text "false".
(hst/deftrifecta-from-schema preview-flag-fails-safe
  common/preview-flag
  {:in  (cio/in #'common/preview-flag)
   :out (cio/out #'common/preview-flag)
   :rel (fn [[v] out]
          (= out (not (or (nil? v) (false? v)
                          (and (string? v) (= "false" (str/lower-case v)))))))
   :num-tests 200})

;; THEOREM: coerce-int is the identity on ints, parses decimal text, nil otherwise.
(hst/deftrifecta-from-schema coerce-int-parses-or-nil
  common/coerce-int
  {:in  (cio/in #'common/coerce-int)
   :out (cio/out #'common/coerce-int)
   :rel (fn [[v] out]
          (cond (int? v)    (= v out)
                (string? v) (= out (try (Integer/parseInt v) (catch Exception _ nil)))
                :else       (nil? out)))
   :num-tests 200})

;; THEOREM: coerce-string-vec keeps exactly the trimmed non-blank strings, in order.
(hst/deftrifecta-from-schema coerce-string-vec-keeps-trimmed-strings
  common/coerce-string-vec
  {:in  (cio/in #'common/coerce-string-vec)
   :out (cio/out #'common/coerce-string-vec)
   :rel (fn [[v] out]
          (let [src (cond (string? v) [v] (sequential? v) v :else [])]
            (= out (->> src (filter string?) (map str/trim) (remove str/blank?) vec))))
   :num-tests 200})

;; THEOREM: truthy / falsey flags see only an explicit true / false, as bool or text.
(hst/deftrifecta-from-schema truthy-param-sees-explicit-true
  common/truthy-param?
  {:in  (cio/in #'common/truthy-param?)
   :out (cio/out #'common/truthy-param?)
   :rel (fn [vs out] (= out (boolean (some #{true "true"} vs))))
   :num-tests 200})

(hst/deftrifecta-from-schema falsey-param-sees-explicit-false
  common/falsey-param?
  {:in  (cio/in #'common/falsey-param?)
   :out (cio/out #'common/falsey-param?)
   :rel (fn [vs out] (= out (boolean (some #(or (false? %) (= "false" %)) vs))))
   :num-tests 200})

;; THEOREM: a preview is requested exactly when a dry-run spelling is truthy or
;; :preview? reads as a preview flag.
(hst/deftrifecta-from-schema preview-requested-reads-every-spelling
  common/preview-requested?
  {:in  (cio/in #'common/preview-requested?)
   :out (cio/out #'common/preview-requested?)
   :rel (fn [[p] out]
          (= out (or (boolean (some #(true? (common/coerce-bool (get p %))) common/dry-run-keys))
                     (and (contains? p :preview?) (common/preview-flag (:preview? p))))))
   :num-tests 200})

;; THEOREM: parse-seq-param yields a non-empty vector or nil; a lone map is wrapped.
(hst/deftrifecta-from-schema parse-seq-param-wraps-or-nils
  common/parse-seq-param
  {:in  (cio/in #'common/parse-seq-param)
   :out (cio/out #'common/parse-seq-param)
   :rel (fn [[v] out]
          (cond (map? v)    (= out [v])
                (vector? v) (= out (not-empty v))
                (nil? v)    (nil? out)
                :else       (or (nil? out) (vector? out))))
   :num-tests 200})

;; THEOREM: iso-gate-opts asserts :skip-verify? / :verify? false only on an explicit flag.
(hst/deftrifecta-from-schema iso-gate-opts-forwards-only-supplied-controls
  common/iso-gate-opts
  {:in  (cio/in #'common/iso-gate-opts)
   :out (cio/out #'common/iso-gate-opts)
   :rel (fn [[p] out]
          (and (= (contains? out :skip-verify?) (common/truthy-param? (:skip-verify? p)))
               (= (contains? out :verify?) (common/falsey-param? (:verify_ p)))
               (= (:allowed-new-edges out) (common/parse-seq-param (:allowed-new-edges p)))))
   :num-tests 200})

;; THEOREM: normalize-params keywordizes every key and never drops a canonical one.
(hst/deftrifecta-from-schema normalize-params-keeps-canonical-keys
  common/normalize-params
  {:in  (cio/in #'common/normalize-params)
   :out (cio/out #'common/normalize-params)
   :rel (fn [[p] out]
          ;; A string key and a keyword key that name the same keyword collide;
          ;; only one value can survive, so only non-colliding keys are claimed.
          (let [kw    #(if (string? %) (keyword %) %)
                freqs (frequencies (map kw (keys p)))]
            (every? (fn [[k v]] (or (< 1 (freqs (kw k))) (= v (get out (kw k))))) p)))
   :num-tests 200})

(deftest-golden handler-param-coercions
  "test/golden/hive-carto/handlers-common-coercions.edn"
  {:normalize (into (sorted-map) (common/normalize-params {"preview_" true "required_tier" "malli"
                                                           :scope "s" :dry_run_? "x"}))
   :caller    [(common/caller-actor-id {:agent-id " ling-1 "})
               (common/caller-actor-id {:_caller_id "coordinator:42"})
               (common/caller-actor-id {})]
   :coerce-qn [(common/coerce-qn "a.b/f&gt;") (:reason (:error (common/coerce-qn "nope")))
               (common/coerce-qn "short" {:allow-short? true})]
   :iso-gate  (common/iso-gate-opts {:allowed_new_edges "[{:from \"a/b\" :to \"c/d\"}]"
                                     :skip_verify "true" :verify? false})
   :strip     (common/strip-transport-params {:command "x" :agent_id "a" :scope "s"})
   :dry-run   [(common/dry-run-as-preview {:dry_run "true"})
               (common/dry-run-as-preview {:preview? "false"})]
   :payload   [(common/result-payload (common/text-result {:a 1}))
               (common/result-payload {:text "not json"})
               (common/merge-payload (common/text-result {:a 1}) {:b :x/y})]})

(deftest merge-payload-keeps-an-undecodable-leg
  (let [plain {:type "text" :text "plain"}]
    (is (= plain (common/merge-payload plain {:b 1})))
    (is (= plain (common/merge-payload plain {})))))
