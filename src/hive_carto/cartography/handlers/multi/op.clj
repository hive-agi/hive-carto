;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.multi.op
  "The op grammar: how a caller may SPELL one command, and what that spelling
   normalizes to. Pure.

   Spellings are an OPEN set, so they dispatch twice over a registry rather
   than through a `cond` any new spelling would have to be threaded into:
   `register-spelling!` adds the classifier, `defmethod normalize` adds the
   reader. Three are seeded here - :map, :vector, :token.

     {:command \"read-form\" :qn \"a/b\"}      -> :map
     [\"read-form\" {:qn \"a/b\"}]             -> :vector
     \"patterns-list\"                        -> :token

   Every spelling normalizes to a NormalizedOp `{:command :params :id}` or a
   GrammarError `{:error prose}`."
  (:require [clojure.string :as str]
            [hive-spi.wire.edn :as wire]
            [hive-carto.cartography.handlers.common :as common]))

;; =============================================================================
;; Bounds
;; =============================================================================

(def max-ops
  "Upper bound on ops in one batch."
  50)

(def control-keys
  "Top-level keys the batch layer consumes itself. Every OTHER top-level param
   is a shared default."
  #{:command :ops :parallel? :stop-on-error? :strategy :id
    :concurrency :op-timeout-ms
    :agent-id :agent_id :-caller-id :_caller_id :-caller-cwd :_caller_cwd
    :scope-source})

;; =============================================================================
;; Spelling registry (open set)
;; =============================================================================

(defonce ^:private spellings
  (atom []))

(defn register-spelling!
  "Register a spelling classifier. `pred` is tried in registration order and
   the first match names the spelling; `defmethod normalize kind` must exist
   for it. Re-registering a kind replaces it in place, keeping its position.
   Returns the kind."
  [kind pred]
  (swap! spellings
         (fn [v]
           (if-let [i (first (keep-indexed (fn [i e] (when (= kind (:kind e)) i)) v))]
             (assoc v i {:kind kind :pred pred})
             (conj v {:kind kind :pred pred}))))
  kind)

(defn register-spelling-first!
  "Register a spelling classifier at the FRONT, ahead of every shipped one.

   `register-spelling!` appends, so a new pred is only ever consulted after
   :map, :vector and :token have all declined. A spelling that REFINES one of
   those — a single-entry map read as {command params}, say — can therefore
   never win, because :map matches it first. Registering at the front is what
   makes the spelling set genuinely open.

   Re-registering a kind MOVES it to the front. Returns the kind."
  [kind pred]
  (swap! spellings
         (fn [v] (into [{:kind kind :pred pred}] (remove #(= kind (:kind %))) v)))
  kind)

(defn spelling
  "The registered kind of `op`, or :unknown."
  [op]
  (or (some (fn [{:keys [kind pred]}] (when (pred op) kind)) @spellings)
      :unknown))

(defn registered-spellings
  "Registered kinds, in classification order."
  []
  (mapv :kind @spellings))

;; =============================================================================
;; Normalization (one method per spelling)
;; =============================================================================

(defn command-name
  "String command token from a string / keyword / symbol, else nil."
  [x]
  (cond
    (string? x)  (let [s (str/trim x)] (when-not (str/blank? s) s))
    (keyword? x) (name x)
    (symbol? x)  (name x)
    :else        nil))

(defmulti normalize
  "OpSpec -> NormalizedOp | GrammarError. Dispatches on `spelling`."
  {:arglists '([op])}
  spelling)

(defmethod normalize :token
  [op]
  (if-let [c (command-name op)]
    {:command c :params {}}
    {:error "op is a blank command"}))

(defmethod normalize :map
  [op]
  (let [m (common/normalize-params op)
        c (command-name (:command m))]
    (if-not c
      {:error "op map is missing :command"}
      {:command c :id (:id m) :params (dissoc m :command :id)})))

(defmethod normalize :vector
  [op]
  (let [[head tail] op
        c (command-name head)]
    (cond
      (not c)     {:error "op vector's first element is not a command"}
      (nil? tail) {:command c :params {}}
      (map? tail) (let [m (common/normalize-params tail)]
                    {:command c :id (:id m) :params (dissoc m :id)})
      :else       {:error "op vector's second element must be a param map"})))

(defmethod normalize :default
  [op]
  {:error (str "op must be a map, a vector or a command string, got "
               (if (nil? op) "nil" (.getName (class op)))
               ". Registered spellings: " (pr-str (registered-spellings)))})

(register-spelling! :map    map?)
(register-spelling! :vector sequential?)
(register-spelling! :token  (some-fn string? keyword? symbol?))

;; =============================================================================
;; Batch-level grammar
;; =============================================================================

(defn shared-defaults
  "Top-level params every op inherits unless it sets the key itself."
  [params]
  (apply dissoc params control-keys))

(defprotocol IOpsDecoder
  "One wire format the :ops param may arrive in.

   LSP contract: `decode` returns {:ok value} when this decoder read the text,
   and nil when it did not. It is TOTAL - any string at all may be offered -
   and never throws."
  (decoder-id [this] "Keyword identifying the format, e.g. :edn.")
  (decode [this text] "-> {:ok value} | nil"))

(defrecord EdnOpsDecoder []
  IOpsDecoder
  (decoder-id [_] :edn)
  (decode [_ text]
    (let [r (wire/read-edn-param text)]
      (when-not (contains? r :error) {:ok (:ok r)}))))

(defrecord JsonOpsDecoder []
  IOpsDecoder
  (decoder-id [_] :json)
  (decode [_ text]
    (when-let [read-str (common/try-resolve 'clojure.data.json/read-str)]
      (try
        (let [v (read-str text :key-fn keyword)]
          (when (coll? v) {:ok v}))
        (catch Exception _ nil)))))

(defonce ^:private decoders
  ;; [{:id kw :decoder IOpsDecoder}] - id stored alongside, never read back off
  ;; the instance, so a stale entry can be dropped without calling into it.
  (atom []))

(defn- upsert-decoder
  "Replace the entry with `id` in place, or append it."
  [v id decoder]
  (if-let [i (first (keep-indexed (fn [i e] (when (= id (:id e)) i)) v))]
    (assoc v i {:id id :decoder decoder})
    (conj v {:id id :decoder decoder})))

(defn register-decoder!
  "Append `decoder` to the chain, or replace the decoder with the same
   `decoder-id` in place. Returns the decoder-id."
  [decoder]
  (let [id (decoder-id decoder)]
    (swap! decoders upsert-decoder id decoder)
    id))

(defn registered-decoders
  "Decoder ids, in chain order."
  []
  (mapv :id @decoders))

(defn install-default-decoders!
  "Seed, or re-seed, the shipped decoders. Called unconditionally on namespace
   LOAD, for the same reason `multi.ref/install-default-rules!` is: a record
   instance does not survive a reload that re-mints its protocol."
  []
  (swap! decoders (fn [v] (vec (filter #(satisfies? IOpsDecoder (:decoder %)) v))))
  (run! register-decoder! [(->EdnOpsDecoder) (->JsonOpsDecoder)])
  (registered-decoders))

(install-default-decoders!)

(defn decode-text
  "Read source text through the decoder chain, first hit wins.

   -> {:ok value} when some decoder read it, nil when none did. Generic: the
   result names no param, so any wire-level caller can share this chain
   instead of minting a second one."
  [text]
  (some (fn [{:keys [decoder]}] (decode decoder text)) @decoders))

(defn decode-ops-text
  "Read op-spec source text through the decoder chain, first hit wins.

   -> {:ok value} or {:error prose} naming every format that was tried. A
   caller that can only send strings reaches the batch whether its client
   stringifies EDN or JSON."
  [text]
  (or (decode-text text)
      {:error (str "ops is not readable as "
                   (str/join " or " (map name (registered-decoders)))
                   ". Send a vector of op-specs.")}))

(defn parse-ops
  "Decode the :ops param to `{:ops [OpSpec ...]}` or a GrammarError.

   Source TEXT is read through the decoder chain (EDN, then JSON), so a caller
   whose transport stringifies the param still reaches the batch.

   A LONE op-spec is lifted to a one-op batch, and what counts as one is asked
   of the spelling registry rather than listed here. `\"patterns-list\"` decodes
   to a SYMBOL through the EDN reader, not a string, so a hardcoded `string?`
   test refused the very spelling the token grammar accepts; registering a new
   lone spelling now makes it liftable with no edit here."
  [ops]
  (let [decoded (if (string? ops) (decode-ops-text ops) {:ok ops})]
    (if (contains? decoded :error)
      decoded
      (let [v (:ok decoded)]
        (cond
          (or (nil? v) (and (coll? v) (empty? v)))
          {:error "ops is empty"}

          (sequential? v)
          {:ops (vec v)}

          (not= :unknown (spelling v))
          {:ops [v]}

          :else
          {:error (str "ops must be a vector of op-specs, got "
                       (.getName (class v)))})))))
