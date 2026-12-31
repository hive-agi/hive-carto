;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.retrieval.planner
  "Pure Promote + Pipeline layers of the carto retrieval bounded context.

   A QueryRequest is turned into a QueryPlan (pure data) BEFORE anything touches
   an embedder or a vector store. Every decision the plan encodes is a pure
   function of the request + an EmbedderProfile:

     classify-kind   — QueryKind, via an ordered OCP rule chain
     shape-text      — provider-aware query rewriting (strip instruct prefix,
                       de-kebab a bare symbol)
     resolve-threshold / fetch-k — profile-driven relevance floor + over-fetch

   IQueryPlanner is the LSP seam: ProfilePlanner reads a profile, but any other
   planner (e.g. a learned one) is substitutable wherever a planner is expected.
   The empirical basis for the shaping/threshold choices is an earlier design decision."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-carto.cartography.retrieval.schema :as schema]
            [hive-carto.cartography.retrieval.profile :as profile]))

;; ============================================================================
;; classify-kind — QueryKind via an ordered rule chain (OCP)
;; ============================================================================

(defprotocol IQueryKindRule
  (-kind [_ text tokens]
    "Return a QueryKind keyword for (text, tokens), or nil to defer to the next
     rule in the chain."))

(defn- tokenize [text]
  (->> (str/split (str/trim (str text)) #"\s+")
       (remove str/blank?)))

(def ^:private nl-markers
  #{"how" "what" "why" "where" "when" "which" "who" "does" "do" "is" "are"
    "can" "should" "would" "the" "a" "an" "of" "to" "in" "for"})

(defn- code-ish?
  "A token carries code shape: a namespace/kebab/dotted separator or camelCase."
  [tok]
  (boolean (or (re-find #"[/._-]" tok)
               (re-find #"[a-z][A-Z]" tok))))

(defrecord BareSymbolRule []
  IQueryKindRule
  (-kind [_ _ tokens] (when (= 1 (count tokens)) :bare-symbol)))

(defrecord NaturalLanguageRule []
  IQueryKindRule
  (-kind [_ text tokens]
    (when (or (str/includes? (str text) "?")
              (some #(nl-markers (str/lower-case %)) tokens))
      :natural-language)))

(defrecord CodeTokensRule []
  IQueryKindRule
  (-kind [_ _ tokens] (when (some code-ish? tokens) :code-tokens)))

(defrecord PhraseRule []
  IQueryKindRule
  (-kind [_ _ _] :phrase))

(def default-rules
  "Order IS the contract: a single token is a bare symbol before anything else;
   NL markers win over code shape; phrase is the terminal fallback."
  [(->BareSymbolRule) (->NaturalLanguageRule) (->CodeTokensRule) (->PhraseRule)])

(defn classify-kind
  "Classify a query string into a QueryKind by folding an ordered rule chain."
  ([text] (classify-kind text default-rules))
  ([text rules]
   (let [toks (tokenize text)]
     (or (some #(-kind % text toks) rules) :phrase))))

;; ============================================================================
;; shape-text — provider-aware query rewriting (pure)
;; ============================================================================

(defn strip-instruct-prefix
  "Drop a leading `Instruct: … \\n Query: <q>` wrapper, returning <q>. Only fires
   when BOTH markers are present (an intact wrapper); otherwise returns text
   unchanged."
  [text]
  (let [t (str text)]
    (if (and (re-find #"(?i)instruct:" t)
             (re-find #"(?is)\bquery:\s*(.+)\z" t))
      (str/trim (second (re-find #"(?is)\bquery:\s*(.+)\z" t)))
      t)))

(defn- de-kebab-tokens [s]
  (->> (str/split s #"[-/._]+")
       (remove str/blank?)
       (filter #(> (count %) 1))))

(defn- expand-bare
  "Append the de-kebab'd word tokens of a single symbol so it also matches
   embedded natural-language content. No-op unless the text is a single
   multi-part token."
  [text]
  (let [t     (str/trim (str text))
        parts (de-kebab-tokens t)]
    (if (and (not (re-find #"\s" t)) (> (count parts) 1))
      (str/join " " (distinct (cons t parts)))
      t)))

(defn shape-text
  "Rewrite the query text for `kind` under `profile`. Strips an instruct prefix
   when the profile does not want one; expands a bare symbol. Always returns a
   non-blank string (falls back to the trimmed original)."
  [profile kind text]
  (let [t0     (str text)
        t1     (if (:wants-instruct-prefix? profile) t0 (strip-instruct-prefix t0))
        shaped (case kind
                 :bare-symbol (expand-bare t1)
                 t1)
        out    (str/trim shaped)]
    ;; QueryPlan requires a non-blank shaped-text; if rewriting trimmed to blank
    ;; (e.g. whitespace-only input), fall back to the raw original (length >= 1).
    (if (str/blank? out)
      (let [raw (str/trim t0)] (if (str/blank? raw) t0 raw))
      out)))

;; ============================================================================
;; threshold / fetch sizing (pure)
;; ============================================================================

(defn resolve-threshold
  "Relevance floor for `kind` — the per-kind override, else the profile default."
  [profile kind]
  (get-in profile [:thresholds kind] (:default-threshold profile)))

(defn- coerce-limit [limit default]
  (cond
    (nil? limit)     default
    (integer? limit) (if (pos? limit) limit default)
    (string? limit)  (try (let [n (Integer/parseInt (str/trim limit))]
                            (if (pos? n) n default))
                          (catch Exception _ default))
    :else            default))

(defn fetch-k
  "Over-fetch width: top-k widened by the profile's over-fetch-factor, so the
   threshold filter + secondary filters have headroom. Total over every
   non-negative top-k — the widened width saturates at Long/MAX_VALUE."
  [profile top-k]
  (min Long/MAX_VALUE (*' top-k (:over-fetch-factor profile))))

;; ============================================================================
;; plan — Pipeline: QueryRequest -> QueryPlan (pure)
;; ============================================================================

(defn plan-with-profile
  "Compose the promoters into a QueryPlan for `request` under `profile`."
  [profile request]
  (let [text  (str (:text request))
        kind  (classify-kind text)
        top-k (coerce-limit (:limit request) (:default-top-k profile))]
    {:kind          kind
     :original-text text
     :shaped-text   (shape-text profile kind text)
     :threshold     (resolve-threshold profile kind)
     :top-k         top-k
     :fetch-k       (fetch-k profile top-k)
     :profile-id    (:id profile)}))

;; ============================================================================
;; IQueryPlanner — LSP seam
;; ============================================================================

(defprotocol IQueryPlanner
  (plan [this request] "QueryRequest -> QueryPlan (pure)."))

(defrecord ProfilePlanner [profile]
  IQueryPlanner
  (plan [_ request] (plan-with-profile profile request)))

(defn ->planner
  "A ProfilePlanner over `profile` (default: the registry default profile)."
  ([] (->ProfilePlanner (profile/default-profile)))
  ([profile] (->ProfilePlanner profile)))

(defn plan-request
  "Plan a request with the registry default profile — the common 1-arg entry."
  [request]
  (plan-with-profile (profile/default-profile) request))

;; ============================================================================
;; m/=> contract spine — single-sourced from schema/*
;; ============================================================================

(m/=> classify-kind
      [:function
       [:=> [:cat :string] schema/QueryKind]
       [:=> [:cat :string :any] schema/QueryKind]])
(m/=> shape-text
      [:=> [:cat schema/EmbedderProfile schema/QueryKind :string] [:string {:min 1}]])
(m/=> resolve-threshold
      [:=> [:cat schema/EmbedderProfile schema/QueryKind] [:double {:min 0.0 :max 1.0}]])
(m/=> plan-with-profile
      [:=> [:cat schema/EmbedderProfile schema/QueryRequest] schema/QueryPlan])
