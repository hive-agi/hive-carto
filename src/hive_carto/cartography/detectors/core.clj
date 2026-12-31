;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.core
  "Detector registry + dispatcher for cartography static-analysis recipes.

   A *detector* is a named static-analysis pass over a cartography scope
   (KG + carto-store) that yields suggestion candidates for `carto_detect`.

   Examples (registered by sibling namespaces):
     :cycle-detect        — namespace dependency cycles
     :dead-code           — defs with no callers, no exports
     :api-bloat           — public surface > N callers
     :inline-cand         — single-call-site privates worth inlining
     :move-cand           — forms whose neighbours live elsewhere
     :struct-dup          — structurally-similar form clusters
     :churn               — high-edit-frequency hotspots
     :test-cov            — code paths missing test coverage
     :protocol-impl-gap   — protocols missing implementations

   ## Registry contract

   Each detector is registered as an entry in `detectors`:

     {:name        \"cycle-detect\"   ;; stringy id used by MCP
      :description \"Find ns-level dependency cycles.\"
      :rank-by     :confidence       ;; optional; :confidence or :score
      :run-fn      (fn [{:keys [scope limit min-confidence] :as params}]
                     ;; → vec of result maps (see below)
                     ...)}

   ## Run-fn contract (downstream detector authors)

   Inputs (params map):
     :scope          (str)  — project-id like \"hive-knowledge\". Required.
     :limit          (int)  — caller's cap on result count. Optional.
     :min-confidence (num)  — caller's confidence threshold. Optional.
     ;; Detectors may accept additional, detector-specific keys. Unknown
     ;; keys must be ignored gracefully.

   Output: a vector of result maps. Each map MUST contain:
     :qn          (str)  — qualified name \"ns/form-name\" of the suggestion
                           target (or just the namespace if form-level
                           doesn't apply).
     :file        (str)  — absolute path to the offending file.
     :line        (int)  — 1-based line number for navigation.
     :reason      (str)  — human-readable explanation.
     :confidence  (num)  — float in [0.0, 1.0]. Higher = more confident
                           the suggestion is actionable.

   Detectors MAY include additional keys (e.g. numeric :score, :evidence,
   :related-qns).

   ## Ranking convention

   `carto_detect` filters by :min-confidence, ranks by the caller's rank_by
   override or the registered :rank-by (default :confidence), then applies
   :limit. The primary key and the other metric are descending; :qn is the
   final ascending tie-breaker. A missing :score counts as zero."
  (:require [clojure.string :as str]
            [hive-carto.runtime.ports :as ports]
            [malli.core :as m]
            [hive-carto.cartography.admission :as admission]))

;; =============================================================================
;; Registry
;; =============================================================================

(defonce ^:private detectors
  (atom {}))

(defonce ^:private registrations
  ;; Monotonic count of register! calls. Each registration stamps its entry
  ;; with the next value as :code-version, so re-registering a detector (which
  ;; a namespace reload does, by re-running its top-level register!) yields a
  ;; new code version that the detector cache keys on.
  (atom 0))

(defn register!
  "Register (or replace) a detector under key `k` (keyword or string).

   `entry` shape:
     {:name        str    — stringy id (defaults to the full key without its colon)
      :description str    — short human description
      :run-fn      fn     — (fn [params]) → vec of result maps
      :rank-by     kw     — optional :confidence (default) or :score
      :input-source       — optional :checkout for detectors reading current source bytes
      :footprint   map    — OPTIONAL dependency declaration for cache
                            invalidation + scheduling. Open map; all
                            keys optional. Recognized:
        :ns-pattern-honored?   bool — detector uses :ns-pattern param
        :form-types            set<str> — form-types read (nil = all)
        :relations             set<kw>  — KG edge relations traversed
                                          (nil = all). E.g. #{:depends-on
                                          :implements}
        :params-keys           set<kw>  — params that affect result
                                          identity (drive the cache key).
                                          Default: #{:scope :ns-pattern}.

      An absent or empty :footprint means \"unknown — invalidate
      conservatively\" (treat as touching everything in scope).

   The stored entry also carries :code-version, a value that changes on
   every registration (see `detector-code-version`).

   Returns the normalized entry that was stored. Throws ex-info for an
   invalid :run-fn, :rank-by, or :footprint."
  [k entry]
  (let [key   (if (keyword? k) k (keyword (str k)))
        name' (or (:name entry) (subs (str key) 1))
        norm  (-> entry
                  (assoc :name name')
                  (update :description (fnil identity ""))
                  (update :rank-by (fnil identity :confidence))
                  (update :footprint (fnil identity {})))]
    (when-not (ports/invokable? (:run-fn norm))
      (throw (ex-info "Detector :run-fn must be a function"
                      {:key key :entry entry})))
    (when-not (#{:confidence :score} (:rank-by norm))
      (throw (ex-info "Detector :rank-by must be :confidence or :score"
                      {:key key :rank-by (:rank-by norm)})))
    (when-not (map? (:footprint norm))
      (throw (ex-info "Detector :footprint must be a map (or absent)"
                      {:key key :footprint (:footprint norm)})))
    (let [stamped (assoc norm :code-version (swap! registrations inc))]
      (swap! detectors assoc key stamped)
      stamped)))

(defn detector-code-version
  "The code version of detector `k`: the registration stamp of its current
   entry, or nil when `k` is not registered. A reload of the detector's
   namespace re-runs its register! and so changes this value, which is what
   lets the detector cache tell an answer from the old code apart from one
   from the new code."
  [k]
  (let [key (if (keyword? k) k (keyword (str k)))]
    (:code-version (get @detectors key))))

(defn unregister!
  "Remove a detector from the registry (mostly for tests)."
  [k]
  (let [key (if (keyword? k) k (keyword (str k)))]
    (swap! detectors dissoc key)
    nil))

(defn list-detectors
  "Return a sorted vector of {:key :name :description :footprint} for
   every registered detector. Stable order keyed by :name for
   predictable MCP output. :footprint surfaces the cache/invalidation
   metadata declared at registration (see register! docstring)."
  []
  (->> @detectors
       (map (fn [[k entry]]
              {:key         (subs (str k) 1)
               :name        (:name entry)
               :description (:description entry)
               :footprint   (:footprint entry {})}))
       (sort-by :name)
       vec))

(defn get-detector
  "Look up a detector entry by key (keyword or string). nil if missing."
  [k]
  (cond
    (nil? k)     nil
    (keyword? k) (get @detectors k)
    (string? k)  (or (get @detectors (keyword k))
                     ;; tolerate exact-string-key lookup as a fallback
                     (get @detectors k))
    :else        nil))

(defn detector-footprint
  "Return the dependency footprint map for detector key `k`, or `{}`
   when the detector exists but declared no footprint, or `nil` when
   the detector is not registered. Pure read accessor.

   Footprint keys (per register! docstring): :ns-pattern-honored?,
   :form-types, :relations, :params-keys."
  [k]
  (when-let [entry (get-detector k)]
    (or (:footprint entry) {})))

(defn cache-key
  "Project `params` to the canonical cache-key shape for detector `k`.
   Returns `[detector-id projected-params]` where `projected-params` is
   `(select-keys params (or (:params-keys footprint) #{:scope :ns-pattern}))`.

   The full storage cache key is `[detector-id projected-params content-hash]`
   — the third component is computed by the cache layer from the carto
   store's per-form hash and combined with this projection.

   Returns nil when the detector is not registered."
  [k params]
  (when-let [fp (detector-footprint k)]
    (let [det-id (if (keyword? k) (name k) (str k))
          pkeys  (or (:params-keys fp) #{:scope :ns-pattern})]
      [det-id (select-keys params pkeys)])))

;; =============================================================================
;; Dispatch
;; =============================================================================

(defn- coerce-confidence
  "Clamp confidence to [0.0, 1.0]. Non-numeric → 0.0."
  [c]
  (cond
    (not (number? c)) 0.0
    (< c 0.0)         0.0
    (> c 1.0)         1.0
    :else             (double c)))

(defn test-source?
  "True when `file` lives under a test source root. Detectors that rank
   production forms use it to skip test code unless asked."
  [file]
  (boolean (and (string? file)
                (or (str/includes? file "/test/")
                    (str/ends-with? file "_test.clj")
                    (str/ends-with? file "_test.cljc")
                    (str/ends-with? file "_test.cljs")))))

(defn- normalize-result
  "Best-effort normalization of a detector's raw result map. Detectors
   ought to emit canonical shape; we coerce confidence and drop entries
   missing the load-bearing keys (`:qn`)."
  [m]
  (when (and (map? m) (string? (:qn m)) (not (str/blank? (:qn m))))
    (update m :confidence coerce-confidence)))

(defn run-detector
  "Invoke a registered detector by key.

   `params` is forwarded verbatim to the detector's :run-fn (after
   :scope/:limit/:min-confidence pass-through). Returns the detector's
   ranked vector with each entry's :confidence clamped to [0.0, 1.0]
   and missing-:qn entries dropped.

   Throws ex-info {:type ::unknown-detector :key k} when `k` is not
   registered. Detector :run-fn exceptions propagate to the caller as
   ::run-fn-failed — the MCP handler is responsible for wrapping in
   error-result. A schema gate's refusal (ex-data :error :schema/invalid)
   carries its :explanation, also folded into :cause, so the caller learns
   which param was refused."
  [k params]
  (if-let [entry (get-detector k)]
    (let [_   (admission/check-cancelled!)
          raw (try ((:run-fn entry) params)
                   (catch Exception e
                     (when (= :carto/cancelled (:tag (ex-data e)))
                       (throw e))
                     (let [explanation (when (= :schema/invalid (:error (ex-data e)))
                                         (:explanation (ex-data e)))]
                       (throw (ex-info "Detector run-fn threw"
                                       (cond-> {:type     ::run-fn-failed
                                                :key      k
                                                :detector (:name entry)
                                                :cause    (cond-> (ex-message e)
                                                            explanation (str ": " (pr-str explanation)))}
                                         explanation (assoc :explanation explanation))
                                       e)))))]
      (->> (or raw [])
           (keep normalize-result)
           vec))
    (throw (ex-info (str "Unknown detector: " k)
                    {:type      ::unknown-detector
                     :key       k
                     :available (mapv :key (list-detectors))}))))

;; =============================================================================
;; Test/REPL utilities
;; =============================================================================

(defn ^:no-doc reset-registry!
  "Wipe the detector registry. Test-only. Production code should use
   register!/unregister! to mutate individual entries."
  []
  (reset! detectors {})
  nil)

(defn detector-input-properties*
  "Deterministic per-param union of (:properties (:input-schema entry)) across
   all registered detectors, plus the merge report.

   Walks (sort-by key @detectors) rather than `vals`, so the outcome does not
   depend on registration order: the LOWEST sorted detector key publishes a
   param, and every later detector declaring it non-equally is reported.

   -> {:properties {param-kw json-prop}
       :conflicts  [{:param param-kw :winner detector-key
                     :losers [detector-key ...]}]}

   Never throws. Empty until a defcarto-op op is registered."
  []
  (let [claims (->> (sort-by key @detectors)
                    (mapcat (fn [[k entry]]
                              (map (fn [[param prop]]
                                     {:detector k :param param :prop prop})
                                   (:properties (:input-schema entry)))))
                    (group-by :param))]
    {:properties (reduce-kv (fn [m param cs] (assoc m param (:prop (first cs))))
                            {}
                            claims)
     :conflicts  (->> claims
                      (keep (fn [[param [winner & others]]]
                              (let [losers (into []
                                                 (comp (remove #(= (:prop %) (:prop winner)))
                                                       (map :detector))
                                                 others)]
                                (when (seq losers)
                                  {:param  param
                                   :winner (:detector winner)
                                   :losers (vec (sort losers))}))))
                      (sort-by :param)
                      vec)}))

(defn detector-input-properties
  "Union of (:properties (:input-schema entry)) across all registered
   detectors — the JSON-Schema param properties advertised by every
   `defcarto-op`-defined op, keyed identically to op-schemas/input-properties
   (keyword param names). The :properties half of `detector-input-properties*`;
   a param more than one detector declares differently is settled there and
   reported under :conflicts."
  []
  (:properties (detector-input-properties*)))

;; =============================================================================
;; Contracts
;; =============================================================================

(def DetectorKey
  "A detector key as callers spell it: keyword or string."
  [:or [:keyword {:gen/elements [:t-a :t-b :cycle-detect]}]
   [:string {:gen/elements ["t-a" "t-b" "absent"]}]])

(def Footprint
  "Open footprint map (see `register!`)."
  [:map
   [:ns-pattern-honored? {:optional true} :boolean]
   [:form-types {:optional true} [:set :string]]
   [:relations {:optional true} [:set :keyword]]
   [:params-keys {:optional true} [:set :keyword]]])

(def DetectorEntry
  "A stored detector entry."
  [:map
   [:name :string]
   [:description :string]
   [:run-fn [:fn ports/invokable?]]
   [:input-source {:optional true} [:= :checkout]]
   [:footprint Footprint]
   [:code-version pos-int?]])

(def DetectorSummary
  "One row of `list-detectors`."
  [:map {:closed true}
   [:key :string] [:name :string] [:description :string] [:footprint Footprint]])

(def DetectorResult
  "A normalized detector result: a non-blank :qn and a confidence in [0, 1]."
  [:map
   [:qn [:string {:min 1}]]
   [:confidence [:double {:min 0.0 :max 1.0}]]])

(m/=> register! [:=> [:cat DetectorKey [:map
                                        [:name {:optional true} :string]
                                        [:description {:optional true} :string]
                                        [:run-fn [:fn {:gen/elements [(fn [_] [])]} ports/invokable?]]
                                        [:input-source {:optional true} [:= :checkout]]
                                        [:footprint {:optional true} Footprint]]]
                 DetectorEntry])
(m/=> detector-code-version [:=> [:cat DetectorKey] [:maybe pos-int?]])
(m/=> unregister! [:=> [:cat DetectorKey] :nil])
(m/=> list-detectors [:=> [:cat] [:vector DetectorSummary]])
(m/=> get-detector [:=> [:cat [:or :nil DetectorKey :int]] [:maybe DetectorEntry]])
(m/=> detector-footprint [:=> [:cat [:or :nil DetectorKey]] [:maybe Footprint]])
(m/=> cache-key [:=> [:cat DetectorKey [:map-of :keyword :any]]
                 [:maybe [:tuple :string [:map-of :keyword :any]]]])
(m/=> run-detector [:=> [:cat DetectorKey [:map-of :keyword :any]] [:vector DetectorResult]])
(m/=> reset-registry! [:=> [:cat] :nil])
(m/=> detector-input-properties* [:=> [:cat] [:map {:closed true}
                                              [:properties [:map-of :keyword :any]]
                                              [:conflicts [:vector [:map
                                                                    [:param :keyword]
                                                                    [:winner :keyword]
                                                                    [:losers [:vector :keyword]]]]]]])
(m/=> detector-input-properties [:=> [:cat] [:map-of :keyword :any]])
