;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.common
  "Shared utilities for carto handler namespaces.
   MCP response wrappers + param coercion."
  (:require [hive-carto.resolve :as lazy]
            [clojure.string :as str]
            [hive-dsl.result :as r :refer [rescue]]
            [malli.core :as m]
            [hive-carto.cartography.anchor-annotate :as annotate]
            [hive-dsl.context.identity :as caller-identity]
            [hive-carto.cartography.form-qn :as form-qn]
            [hive-carto.cartography.graph-freshness :as graph]
            [clojure.edn :as edn]
            [hive-carto.cartography.param-alias :as param-alias]))

;; =============================================================================
;; Symbol Resolution
;; =============================================================================

(def try-resolve
  "Re-export of `hive-carto.resolve/try-resolve`. Stays a var: handlers reach
   it by :refer and tests rebind it."
  #'lazy/try-resolve)

;; =============================================================================
;; MCP Response Wrappers
;; =============================================================================

(defn- faithful-json-value
  "Restore a namespaced keyword/symbol VALUE to its \"ns/name\" form before JSON
   serialization: clojure.data.json renders keyword values via `name`, silently
   dropping the namespace, so identity-bearing values (relation types, dispatch
   keys, tx ops) otherwise reach the wire ambiguous. Unqualified keywords/symbols
   are left untouched (bare name, unchanged wire format). Map KEYS are left as-is."
  [x]
  (cond
    (map? x)    (reduce-kv (fn [m k v] (assoc m k (faithful-json-value v))) {} x)
    (vector? x) (mapv faithful-json-value x)
    (set? x)    (mapv faithful-json-value x)
    (seq? x)    (mapv faithful-json-value x)
    (and (keyword? x) (namespace x)) (subs (str x) 1)
    (and (symbol? x)  (namespace x)) (str x)
    :else x))

(defn- notice-first
  "`m` with its :notice entry moved to the front of the encoded JSON, so a
   reader meets it before any other key. Other maps are returned unchanged."
  [m]
  (if (and (map? m) (contains? m :notice))
    (apply array-map :notice (:notice m) (mapcat identity (dissoc m :notice)))
    m))

(defn- to-json
  "Serialize data to JSON string. Namespaced keyword/symbol VALUES are first
   projected to their \"ns/name\" form so their identity survives the JSON wire
   (data.json otherwise strips the namespace). A top-level :notice is encoded
   first. Falls back to pr-str."
  [data]
  (if-let [write-str (try-resolve 'clojure.data.json/write-str)]
    (write-str (notice-first (faithful-json-value data)))
    (pr-str data)))

(def nothing-written
  "The lead of every editing answer that changed nothing on disk."
  "NOTHING WRITTEN: this is a preview. Pass apply? true (or apply true, or preview? false) to write.")

(defn preview-notice
  "`m` marked as a preview that wrote nothing: :notice carries `nothing-written`."
  [m]
  (assoc m :notice nothing-written))

(defn text-result
  "Wrap data as MCP text content. Stored graph answers share a freshness
   line here, including a successful answer with no edge rows."
  [data]
  (let [graph-scopes (case (:command data)
                       ("carto_callers" "carto_callees" "impact") [(:scope data)]
                       "carto_refs" (when (contains? #{:kg :both} (:source data)) (:scopes data))
                       nil)
        freshness (when (seq graph-scopes) (rescue nil (graph/notice graph-scopes)))
        data (cond-> data freshness (assoc :graph-freshness freshness))]
    {:type "text" :text (if (string? data) data (to-json (annotate/decorate data)))}))

(defn error-result
  "Wrap error message as MCP text content item.

   The 2-arity merges a DETAIL map alongside `:error`. A bare error keyword
   tells the caller that something was refused but not what to do about it —
   `{\"error\":\"missing-cluster-deps\"}` names no missing dep — so a handler
   whose recipe already built the detail should forward it rather than
   project it away. `:error` always wins over a detail key of the same name."
  ([msg] {:type "text" :text (to-json {:error msg})})
  ([msg detail]
   {:type "text"
    :text (to-json (if (map? detail)
                     (assoc detail :error msg)
                     {:error msg}))}))

(defn result-payload
  "The decoded JSON payload of a text-result, or nil.

   Degrades rather than throws: a plain-string result, a body that is not
   decodable JSON, or a reader that is not on the classpath all answer nil."
  [resp]
  (when (string? (:text resp))
    (when-let [read-str (try-resolve 'clojure.data.json/read-str)]
      (let [decoded (try (read-str (:text resp) :key-fn keyword)
                         (catch Exception _ nil))]
        (when (map? decoded) decoded)))))

(defn merge-payload
  "Merge `extra` into an existing text-result's JSON payload.

   A handler that composes two legs cannot build one envelope directly: the
   inner handler already serialized its own. This decodes that payload, merges
   `extra` over it, and re-serializes through the same `to-json`, so namespaced
   keyword values keep surviving the wire.

   Degrades rather than throws. If the payload is not decodable JSON (a plain
   string result, or a reader that is not on the classpath) the ORIGINAL
   :text is returned untouched — a composed leg is worth reporting, but never
   at the cost of corrupting the leg that already succeeded."
  [resp extra]
  (if (empty? extra)
    resp
    (if-let [decoded (result-payload resp)]
      (assoc resp :text (to-json (merge decoded extra)))
      resp)))

;; =============================================================================
;; Param Coercion
;; =============================================================================

(def ^:private qn-html-entity-re
  "HTML entities accepted on qn-bearing MCP fields. One regex replacement pass
   is deliberate: `&amp;gt;` becomes `&gt;`, never `>`, so already encoded
   source names are not decoded twice."
  #"&(?:gt|lt|amp|#[0-9]+|#[xX][0-9A-Fa-f]+);")

(defn- invalid-qn
  [input reason message]
  (r/err {:type :carto/invalid-qn
          :reason reason
          :input input
          :message message}))

(defn- numeric-entity->string
  [entity]
  (let [hex?  (or (str/starts-with? entity "&#x")
                  (str/starts-with? entity "&#X"))
        start (if hex? 3 2)
        digits (subs entity start (dec (count entity)))]
    (try
      (let [code-point (Long/parseLong digits (if hex? 16 10))]
        (if (and (<= 0 code-point Character/MAX_CODE_POINT)
                 (not (<= (long Character/MIN_SURROGATE)
                          code-point
                          (long Character/MAX_SURROGATE))))
          (r/ok (String. (Character/toChars (int code-point))))
          (invalid-qn entity :invalid-numeric-entity
                      (str "Invalid qn: numeric HTML entity " entity
                           " is not a Unicode scalar value"))))
      (catch NumberFormatException _
        (invalid-qn entity :invalid-numeric-entity
                    (str "Invalid qn: numeric HTML entity " entity
                         " is outside the supported Unicode range"))))))

(defn- decode-qn-html-once
  [input]
  (let [failure (volatile! nil)
        decoded (str/replace
                 input
                 qn-html-entity-re
                 (fn [entity]
                   (case entity
                     "&gt;"  ">"
                     "&lt;"  "<"
                     "&amp;" "&"
                     (let [result (numeric-entity->string entity)]
                       (if (r/ok? result)
                         (:ok result)
                         (do (vreset! failure (:error result))
                             entity))))))]
    (if-let [error @failure]
      (r/err error)
      (r/ok decoded))))

(defn coerce-qn
  "Decode and validate one MCP qualified-name value.

   Decodes `&gt;`, `&lt;`, `&amp;`, decimal `&#NN;`, and hexadecimal
   `&#xNN;` entities exactly once, then trims surrounding whitespace. The
   `[ns/]name[::dispatch]` grammar itself is parsed by
   `hive-shape.parse.anchor`; this function adds only carto's own gates. The
   base anchor must be `ns/name` with exactly one slash. An optional
   `::dispatch` suffix is preserved verbatim and may itself contain a slash
   (for namespaced-keyword defmethod dispatch).

   The grammar check is delegated to the pure parser `form-qn/parse`, which
   also requires a non-blank `::dispatch` suffix to be exactly one balanced
   value. Double-encoded entities remain encoded after the single decode.

   Returns `Result<string, {:type :carto/invalid-qn ...}>`; never throws.
   The two-arity compatibility mode `{:allow-short? true}` also accepts a
   slash-free anchor, for write-form and insert-form's established short-name
   addressing."
  ([input] (coerce-qn input {}))
  ([input opts]
   (if-not (string? input)
     (form-qn/parse input opts)
     (let [decoded (decode-qn-html-once input)]
       (if (r/err? decoded)
         decoded
         (form-qn/parse (:ok decoded) opts))))))

(defn normalize-params
  "Coerce string keys to keywords, then fold JSON-safe key aliases onto the
   canonical Clojure names every handler destructures.

   MCP sends JSON, where `?` and `-` are awkward in a property name, so the
   tool schema advertises both spellings: `preview_` beside `:preview?`,
   `required_tier` beside `:required-tier`. Two foldings, applied in this
   order, and NEITHER overwrites a canonical key the caller already set:

     trailing `_` or `_?` -> trailing `?`   (preview_, preview_? -> :preview?)
     inner `_`            -> `-`            (required_tier -> :required-tier)

   Folding here rather than per-handler is what makes an alias safe: a
   handler that destructures only `:preview?` used to IGNORE `preview_`
   entirely, so `preview_ true` on write-form WROTE THE FILE. An alias the
   schema advertises and the handler drops is worse than no alias."
  [m]
  (let [kw-keys (into {} (map (fn [[k v]] [(if (string? k) (keyword k) k) v])) m)
        fold    (fn [acc rename]
                  (reduce-kv (fn [acc k v]
                               (let [target (rename k)]
                                 (if (and target (not (contains? acc target)))
                                   (assoc acc target v)
                                   acc)))
                             acc
                             acc))]
    (-> kw-keys
        (fold (fn [k]
                (when-let [stem (param-alias/qmark-alias-stem (name k))]
                  (keyword (namespace k) (str stem "?")))))
        (fold (fn [k]
                ;; A trailing `_`/`_?` is the `?` alias, already folded above —
                ;; strip it before asking whether any INNER underscore remains,
                ;; so `preview_` does not also mint a junk `:preview-`.
                (let [n (or (param-alias/qmark-alias-stem (name k)) (name k))]
                  (when (str/includes? n "_")
                    (keyword (namespace k) (str/replace n "_" "-")))))))))

(def transport-param-keys
  "Keys the MCP tool boundary injects into EVERY carto request — caller identity,
   caller cwd, the resolved command token — in every spelling `normalize-params`
   can mint from them. No carto handler reads one.

   Dropped once, for every command, in `tools/handle-codebase-map`: a handler
   whose parameter set is CLOSED must never see a key the caller did not send,
   and the alternative — each closed command declaring the injected set — is the
   same list written N times."
  #{:command
    :agent-id :agent_id
    :-caller-id :_caller_id
    :-caller-cwd :_caller_cwd})

(def derived-param-keys
  "Keys the carto boundary DERIVES from the caller's own request and hands on to
   the handler — `tools/enrich-params-scope` stamps :scope-source.

   Unlike `transport-param-keys` these ARE handler input, so they survive the
   strip; a command with a closed parameter set must ALLOW them."
  #{:scope-source})

(def budget-param-keys
  "Keys the carto DISPATCHER reads for the call's own time budget
   (`tools/resolve-timeout-ms`); `multi` sets :timeout-ms on every op it
   dispatches. Not handler input, but a command with a closed parameter set
   must ALLOW them, or no batched call of it can run."
  #{:timeout :timeout-ms})

(defn strip-transport-params
  "`params` without any `transport-param-keys` entry."
  [params]
  (apply dissoc params transport-param-keys))

(defn caller-actor-id
  "The calling agent's id, read from the identity keys the MCP boundary injects
   into `params` (normalized or raw spelling); nil when none is present.

   A non-blank :agent-id wins. Otherwise :-caller-id, shaped
   \"<agent-id>:<session-id>\", yields its agent part per
   `hive-dsl.context.identity/caller-id-lookup-keys` (\"coordinator\" when the
   host names no agent). Non-string values are ignored."
  [params]
  (let [present (fn [& ks]
                  (some (fn [k]
                          (let [v (get params k)]
                            (when (and (string? v) (not (str/blank? v)))
                              (str/trim v))))
                        ks))]
    (or (present :agent-id :agent_id)
        (some-> (present :-caller-id :_caller_id)
                caller-identity/caller-id-lookup-keys
                peek))))

(defn coerce-int
  "Parse string to int, passthrough numbers, nil otherwise."
  [v]
  (cond
    (integer? v) v
    (string? v)  (rescue nil (Integer/parseInt v))
    :else        nil))

(defn coerce-string-vec
  "Coerce a sequential coll of strings (or single string) to a vector of
   non-blank strings. Strips whitespace; drops blanks. Returns [] for nil
   or non-sequential / non-string input."
  [v]
  (cond
    (nil? v)         []
    (string? v)      (if (str/blank? v) [] [(str/trim v)])
    (sequential? v)  (into []
                           (comp (filter string?)
                                 (map str/trim)
                                 (remove str/blank?))
                           v)
    :else            []))

(defn coerce-bool
  "Coerce :preview? / :remove-source-if-unused? to bool. Accepts bool,
   string (\"true\"/\"false\"), or nil."
  [v]
  (cond
    (boolean? v) v
    (nil? v)     nil
    (string? v)  (case (str/lower-case v)
                   "true"  true
                   "false" false
                   nil)
    :else        nil))

(defn preview-flag
  "Read a :preview? value as a boolean. nil, false and the text \"false\"
   (any case) are false; every other value, unreadable text included, is
   true, so a garbled flag previews instead of writing."
  [v]
  (and (some? v) (not (false? (coerce-bool v)))))

(def dry-run-keys
  "Param spellings a caller uses to ask a mutation for a preview instead of a
   write."
  [:dry-run :dry-run? :dry_run :dryRun :preview])

(defn dry-run-as-preview
  "`params` with `:preview? true` when any `dry-run-keys` spelling is truthy
   (bool or \"true\"); otherwise a present `:preview?` is read by
   `preview-flag`, so the text \"false\" writes. A mutation handler that does
   not know a spelling would otherwise ignore it and WRITE."
  [params]
  (if (some #(true? (coerce-bool (get params %))) dry-run-keys)
    (assoc params :preview? true)
    (cond-> params
      (contains? params :preview?) (update :preview? preview-flag))))

(defn preview-requested?
  "True when `params` ask for a preview in ANY spelling `dry-run-as-preview`
   reads (`:preview?`, `:preview`, `:dry-run`, ...). A write handler that
   destructures only `:preview?` reads `:preview true` as absent and WRITES;
   measured 2026-10-08 on rename-symbol and refactor-tx."
  [params]
  (true? (:preview? (dry-run-as-preview params))))

(def McpTextContent
  "MCP text content item: {:type \"text\" :text <json-or-plain-string>}."
  [:map {:closed true}
   [:type [:= "text"]]
   [:text :string]])

(m/=> try-resolve [:=> [:cat :qualified-symbol] [:maybe [:fn #(instance? clojure.lang.Var %)]]])

(def JsonData
  "A value the MCP wire carries: what `to-json` serializes (namespaced keyword
   and symbol values included). A Character or an arbitrary object is not one."
  [:schema {:registry {::json [:or :nil :string :int :boolean :keyword :qualified-keyword
                               :qualified-symbol
                               [:vector {:max 4} [:ref ::json]]
                               [:map-of {:max 4} :keyword [:ref ::json]]]}}
   ::json])

(m/=> text-result [:=> [:cat JsonData] McpTextContent])

(m/=> error-result [:function
                    [:=> [:cat JsonData] McpTextContent]
                    [:=> [:cat JsonData JsonData] McpTextContent]])

(def ParamMap
  "Raw MCP params as they reach a handler: string or keyword keys."
  [:map-of [:or :keyword :string] :any])

(def QnResult
  "Result of `coerce-qn`: the decoded qn, or a typed :carto/invalid-qn refusal."
  [:or
   [:map {:closed true} [:ok :string]]
   [:map {:closed true} [:error [:map [:type [:= :carto/invalid-qn]] [:reason :keyword]]]]])

(def EdnParam
  "An EDN-shaped MCP param: EDN text, or the value already parsed."
  [:or :nil
   [:string {:gen/elements ["[1 2]" "{:from \"a/b\" :to \"c/d\"}" "[]" "nil" "7" "[{:qn \"x/y\"}]"]}]
   [:vector :any]
   [:map-of :keyword :any]])

(def IsoGateOpts
  "Iso-gate controls `iso-gate-opts` forwards: only supplied keys appear."
  [:map {:closed true}
   [:allowed-new-edges {:optional true} [:vector {:min 1} :any]]
   [:allowed-missing-requires {:optional true} [:vector {:min 1} :any]]
   [:allowed-orphaned-reexports {:optional true} [:vector {:min 1} :any]]
   [:skip-verify? {:optional true} [:= true]]
   [:verify? {:optional true} [:= false]]])

(def FlagValue
  "A boolean flag as MCP ships it: a boolean, its text, or absent."
  [:or :nil :boolean [:enum "true" "false" "TRUE" "False" "yes"] :string :int])

(m/=> result-payload [:=> [:cat [:map [:text {:optional true} :any]]] [:maybe :map]])
(m/=> merge-payload [:=> [:cat McpTextContent [:maybe [:map-of :keyword :any]]] McpTextContent])
(m/=> coerce-qn [:function
                 [:=> [:cat :any] QnResult]
                 [:=> [:cat :any [:map [:allow-short? {:optional true} :boolean]]] QnResult]])
(m/=> normalize-params [:=> [:cat ParamMap] [:map-of :keyword :any]])
(m/=> strip-transport-params [:=> [:cat :map] :map])
(m/=> caller-actor-id [:=> [:cat ParamMap] [:maybe :string]])
(m/=> coerce-int [:=> [:cat [:or :nil :int :string :boolean :double]] [:maybe :int]])
(m/=> coerce-string-vec [:=> [:cat [:or :nil :string [:sequential [:or :string :int :nil]] :int :map]]
                         [:vector [:string {:min 1}]]])
(m/=> coerce-bool [:=> [:cat FlagValue] [:maybe :boolean]])
(m/=> preview-flag [:=> [:cat FlagValue] :boolean])
(m/=> dry-run-as-preview [:=> [:cat [:map-of :keyword FlagValue]] [:map-of :keyword :any]])
(m/=> preview-requested? [:=> [:cat [:map-of :keyword FlagValue]] :boolean])
(m/=> parse-seq-param [:=> [:cat EdnParam] [:maybe [:vector {:min 1} :any]]])
(m/=> truthy-param? [:=> [:cat [:* FlagValue]] :boolean])
(m/=> falsey-param? [:=> [:cat [:* FlagValue]] :boolean])
(m/=> iso-gate-opts [:=> [:cat [:map
                               [:allowed-new-edges {:optional true} EdnParam]
                               [:allowed_missing_requires {:optional true} EdnParam]
                               [:allowed-orphaned-reexports {:optional true} EdnParam]
                               [:skip-verify? {:optional true} FlagValue]
                               [:verify_ {:optional true} FlagValue]]]
                     IsoGateOpts])

;; =============================================================================
;; Iso-gate passthrough
;;
;; Every handler that ends in `apply-patch!` forwards the SAME gate controls.
;; They are defined here once: a handler that grows its own copy is how
;; extract-namespace came to silently drop :allowed-new-edges while
;; rewrite honoured it.
;; =============================================================================

(defn parse-edn
  "Read an EDN-shaped param. Already-parsed Clojure values pass through;
   strings get `edn/read-string`'d. Throws on malformed input."
  [v]
  (cond
    (string? v) (edn/read-string v)
    :else       v))

(defn parse-seq-param
  "Coerce a sequence-shaped param to a non-empty vec, or nil. Accepts an EDN
   string, an already-parsed sequential, or a lone map."
  [v]
  (let [parsed (if (string? v) (parse-edn v) v)]
    (cond
      (sequential? parsed) (when (seq parsed) (vec parsed))
      (map? parsed)        [parsed]
      :else                nil)))

(defn truthy-param?
  "True when any alias of a boolean flag reads as set. MCP ships booleans
   either as booleans or as the strings \"true\" / \"false\"."
  [& vs]
  (boolean (some #(or (true? %) (= "true" %)) vs)))

(defn falsey-param?
  "True when any alias of a boolean flag is EXPLICITLY false — distinct from
   absent, which leaves the default in force."
  [& vs]
  (boolean (some #(or (false? %) (= "false" %)) vs)))

(defn iso-gate-opts
  "Isomorphism-gate controls forwarded to the edit-script engine: declared
   call-graph changes, declared re-export points, and the explicit gate
   opt-out. Only supplied keys appear, so `apply-patch!` keeps verifying by
   default.

   Accepts both the kebab and the snake spelling of every key, because the MCP
   layer ships either."
  [{:keys [allowed-new-edges allowed_new_edges
           allowed-missing-requires allowed_missing_requires
           allowed-orphaned-reexports allowed_orphaned_reexports
           skip-verify? skip_verify skip_verify?
           verify? verify_]}]
  (let [edges       (parse-seq-param (or allowed-new-edges allowed_new_edges))
        missing     (parse-seq-param (or allowed-missing-requires
                                         allowed_missing_requires))
        orphans     (parse-seq-param (or allowed-orphaned-reexports
                                         allowed_orphaned_reexports))
        skip?       (truthy-param? skip-verify? skip_verify skip_verify?)
        verify-off? (falsey-param? verify? verify_)]
    (cond-> {}
      edges       (assoc :allowed-new-edges edges)
      missing     (assoc :allowed-missing-requires missing)
      orphans     (assoc :allowed-orphaned-reexports orphans)
      skip?       (assoc :skip-verify? true)
      verify-off? (assoc :verify? false))))
