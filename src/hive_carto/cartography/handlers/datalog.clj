;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.datalog
  "Read-only Datalog MCP endpoint over the KG store.

   M1.2 of the carto graph-native power-up — EPIC an earlier design decision. Mounted by hive-knowledge.graph.digest-tools
   as the `datalog` subcommand of the kg supertool (last-write-wins
   override of hive-mcp's core kg tool).

   Read-only by construction: any clause containing :db/add, :db/retract,
   :db.fn/* or other mutating syntax is rejected before dispatch. Mutations
   go through dedicated handlers honoring an earlier design decision.

   U1.2 — Multi-Query: `handle-multi-datalog` runs a named bag of queries
   in one call (map {name -> spec} or vector of {:name :datalog ...}).
   Per-query failures are isolated; one bad query never aborts the bag."
  (:require [hive-carto.resolve :as lazy]
            [clojure.edn :as edn]
            [clojure.walk :as walk]
            [hive-spi.log.ports :as log]
            [hive-dsl.result :refer [rescue]]
            [hive-carto.cartography.query.datalog :as cq]
            [datalog.parser :as dparser]
            [clojure.string]
            [hive-carto.cartography.slots :as slots]))

(def ^:private mutating-keywords
  #{:db/add :db/retract :db/retractEntity
    :db.fn/cas :db.fn/retractEntity :db.fn/retractAttribute})

(defn- mutating-form?
  [q]
  (let [hit? (atom false)]
    (walk/postwalk
     (fn [x]
       (when (and (keyword? x)
                  (or (contains? mutating-keywords x)
                      (= "db.fn" (namespace x))))
         (reset! hit? true))
       x)
     q)
    @hit?))

(def safe-call-syms
  "Allowlist of symbols permitted in call position (`:find` aggregates and
   `:where` predicate/function clauses). A read-only Datalog endpoint must
   not let callers invoke arbitrary Clojure — datalog `:where` runs any
   resolvable fn, e.g. [(clojure.java.shell/sh \"rm\") ?x]. We parse the
   query (datalog.parser) for structure, then reject any called symbol not
   in this set. Java interop heads (System/exit, Runtime/getRuntime, .method,
   Ctor.) and unlisted fns (slurp, eval, load-string, requiring-resolve, …)
   are rejected by construction. Extend deliberately."
  (into #{}
        (map symbol)
        (concat
         ;; aggregates (:find)
         '[count count-distinct sum avg median variance stddev
           distinct min max sample rand pull pull-many]
         ;; comparison / equality
         '[= == not= < > <= >=]
         ;; arithmetic
         '[+ - * / quot rem mod inc dec min max abs]
         ;; numeric / nil / boolean predicates
         '[nil? some? true? false? pos? neg? zero? even? odd?
           pos-int? neg-int? nat-int? not boolean identity]
         ;; type predicates
         '[string? number? integer? int? double? float? boolean?
           keyword? symbol? map? vector? coll? seq? set? list? char?]
         ;; string / regex (bare + clojure.string)
         '[str subs re-find re-matches re-pattern re-seq
           clojure.string/upper-case clojure.string/lower-case
           clojure.string/includes? clojure.string/starts-with?
           clojure.string/ends-with? clojure.string/blank?
           clojure.string/trim clojure.string/triml clojure.string/trimr
           clojure.string/replace clojure.string/split clojure.string/join
           clojure.string/capitalize clojure.string/reverse
           clojure.string/index-of clojure.string/last-index-of]
         ;; collection access (read-only)
         '[get get-in contains? keys vals set vec seq empty? not-empty
           first second last nth count]
         ;; datalog/datascript builtins
         '[missing? ground tuple untuple differ get-else get-some fulltext])))

(defn- called-symbols
  "Every symbol in call position (head of a `(...)` list) anywhere in the
   query EDN. In datalog syntax such a list appears ONLY as a `:find`
   aggregate or a `:where` predicate/function call, so this enumerates
   exactly the symbols the query would invoke. Walks raw EDN (not the typed
   AST) to avoid record-reconstruction hazards."
  [edn]
  (let [acc (volatile! #{})]
    (walk/postwalk
     (fn [x]
       (when (and (seq? x) (symbol? (first x)))
         (vswap! acc conj (first x)))
       x)
     edn)
    @acc))

(defn- validate-query
  "Structural + safety validation of a Datalog query EDN form. Parses with
   datalog.parser (rejects malformed queries up front), then enforces the
   `safe-call-syms` allowlist over every called symbol. Returns {:ok edn}
   or {:err msg}; the original EDN is what runs (the AST is the gate)."
  [edn]
  (let [parse-err (try (dparser/parse edn) nil
                       (catch Exception e (ex-message e)))]
    (if parse-err
      {:err (str "invalid datalog query: " parse-err)}
      (let [bad (remove safe-call-syms (called-symbols edn))]
        (if (seq bad)
          {:err (str "read-only endpoint: query calls non-allowlisted "
                     "function(s) " (pr-str (vec bad)) " in :find/:where. "
                     "Allowed: comparison/arithmetic/aggregate/string/"
                     "collection predicates (see "
                     "hive-carto.cartography.handlers.datalog/safe-call-syms).")}
          {:ok edn})))))

(defn- parse-query
  "Coerce `q` to a Datalog EDN form, then structurally validate it
   (datalog.parser) and enforce the read-only safe-call-syms allowlist.
   Returns {:ok edn} or {:err msg}."
  [q]
  (let [edn (cond
              (nil? q)    {:err "datalog query is required (EDN string, vector, or map)"}
              (vector? q) {:ok q}
              (map? q)    {:ok q}
              (string? q) (try
                            {:ok (edn/read-string q)}
                            (catch Exception e
                              {:err (str "EDN parse error: " (ex-message e))}))
              :else
              {:err (str "datalog must be EDN string, vector, or map; got " (type q))})]
    (if (:err edn)
      edn
      (validate-query (:ok edn)))))

(defn- parse-inputs
  [inputs]
  (cond
    (nil? inputs) []
    (vector? inputs) inputs
    (sequential? inputs) (vec inputs)
    (string? inputs)
    (rescue [inputs]
      (let [parsed (edn/read-string inputs)]
              (if (sequential? parsed) (vec parsed) [parsed])))
    :else [inputs]))

(defn- parse-as-of
  [as-of]
  (cond
    (nil? as-of) nil
    (integer? as-of) (long as-of)
    (instance? java.util.Date as-of) as-of
    (string? as-of)
    (try
      (.parse (java.text.SimpleDateFormat. "yyyy-MM-dd'T'HH:mm:ssX") as-of)
      (catch Exception _
        (rescue nil
          (Long/parseLong as-of))))
    :else nil))

(def ^:private try-resolve #'lazy/try-resolve)

(defn- text-result
  [data]
  (if-let [write-str (try-resolve 'clojure.data.json/write-str)]
    {:type "text" :text (write-str data)}
    {:type "text" :text (pr-str data)}))

(defn- error-result
  [msg]
  (if-let [write-str (try-resolve 'clojure.data.json/write-str)]
    {:type "text" :text (write-str {:error msg}) :isError true}
    {:type "text" :text (pr-str {:error msg}) :isError true}))

(def ^:private default-result-cap 1000)

(defn- referenced-attrs
  "Namespaced keywords in attribute position (the 2nd element of a
   datom-shaped `[?e :attr ...]` where-clause) anywhere in the query EDN.
   Datalog silently yields [] for an attribute absent from the DB, which
   reads as 'no matches' rather than 'wrong attribute'; this powers a loud
   warning on that footgun. Walks raw EDN (mirrors `called-symbols`)."
  [edn]
  (let [acc (volatile! #{})]
    (walk/postwalk
     (fn [x]
       (when (and (vector? x) (>= (count x) 2) (keyword? (second x)))
         (vswap! acc conj (second x)))
       x)
     edn)
    @acc))

(defn- absent-attr-warning
  "Return a human warning when the (zero-result) query names attribute(s)
   absent from the queried slot, else nil. `kg-q` is the bound slot query fn,
   `slot` the target slot keyword. Turns the silent-empty-result footgun into
   a loud signal, with a carto-specific hint on the :carto slot (which holds
   only edge/disc entities — no form/snippet entities)."
  [q kg-q slot]
  (let [refd (referenced-attrs q)]
    (when (seq refd)
      (let [present (rescue #{}
                      (into #{} (map first) (kg-q '[:find ?a :where [_ ?a _]])))
            missing (seq (sort (remove present refd)))]
        (when (and (seq present) missing)
          (let [families (->> present (keep namespace) distinct sort
                              (clojure.string/join ", "))]
            (str "0 results: query references attribute(s) "
                 (clojure.string/join ", " (map str missing))
                 " absent from the " slot " slot (present attribute namespaces: "
                 families ")."
                 (when (= slot :carto)
                   (str " The :carto slot has NO form/snippet entities and its"
                        " edges are keyed by entry-id UUIDs, not qns — for"
                        " form-level questions (qn/form-type/file/line/namespace)"
                        " use carto search/definition/callers, not datalog.")))))))))

;; =============================================================================
;; Core query runner (shared by single + multi handlers)
;; =============================================================================

(defn- run-one
  "Execute one parsed Datalog query with optional inputs/as-of/cap.
   Returns a plain map (not MCP wrapped) describing success or error.

   :slot selects the KG slot (default :default — Datahike, bitemporal).
   Pass :carto to query the codebase-map graph (Datalevin, non-temporal:
   as-of is rejected). The read-only mutating-form? gate and result cap
   apply to every slot.

   Map keys on success: :success true, :query, :slot, :as-of,
   :result-count, :truncated, :results. On a zero-result query that names
   an attribute absent from the slot, also :warnings [msg] (loud signal for
   the silent-empty-result footgun)."
  [{:keys [datalog inputs as-of limit slot] :or {slot :default}}]
  (let [parsed (parse-query datalog)]
    (cond
      (:err parsed)
      {:success false :error (:err parsed)}

      (mutating-form? (:ok parsed))
      {:success false
       :error (str "Read-only endpoint: query contains mutating syntax "
                   "(:db/add, :db/retract, :db.fn/*). Use dedicated "
                   "mutation handlers.")}

      :else
      (let [q       (:ok parsed)
            ins     (parse-inputs inputs)
            as-of** (parse-as-of as-of)
            cap     (or (when (integer? limit) limit) default-result-cap)
            ;; Slot-parameterized: kg/datalog targets :default (Datahike,
            ;; bitemporal); carto/datalog targets :carto (Datalevin,
            ;; non-temporal). One runner, one read-only gate, one cap for
            ;; every slot. Callers omitting :slot stay on :default — zero
            ;; behavior change for the kg supertool. Historic footgun:
            ;; pointing kg/datalog at an empty/uninit :carto store crashed
            ;; with a nil-query error, so the default never changes.
            slots-q   (slots/slot-fn :query)
            kg-q      (when slots-q
                        (fn [q & ins]
                          (if (seq ins)
                            (slots-q slot q (vec ins))
                            (slots-q slot q))))
            kg-q-as   (try-resolve 'hive-mcp.knowledge-graph.connection/query-as-of)]
        (cond
          ;; as-of (bitemporal) is Datahike-only. Non-:default slots have
          ;; no time-travel — fail loud rather than silently dropping it.
          (and as-of** (not= slot :default))
          {:success false
           :error (str "as-of is unsupported on the " slot " slot "
                       "(non-temporal backend); only :default supports "
                       "bitemporal queries.")}

          (and as-of** (nil? kg-q-as))
          {:success false :error "query-as-of unavailable; bitemporal backend missing"}

          (nil? kg-q)
          {:success false :error "kg slots unavailable; main KG not initialised"}

          :else
          (try
            (let [raw     (if as-of**
                            (apply kg-q-as as-of** q ins)
                            (apply kg-q q ins))
                  results (if (and raw (coll? raw))
                            (vec (take cap raw))
                            raw)
                  total   (cond
                            (coll? raw) (count raw)
                            raw         1
                            :else       0)]
              (cond-> {:success      true
                       :query        (pr-str q)
                       :slot         slot
                       :as-of        (when as-of** (str as-of**))
                       :result-count total
                       :truncated    (> total cap)
                       :results      results}
                (zero? total)
                (as-> m (if-let [w (absent-attr-warning q kg-q slot)]
                          (assoc m :warnings [w])
                          m))))
            (catch Exception e
              {:success false
               :error (str "Datalog query failed: " (ex-message e))})))))))

;; =============================================================================
;; Single-query handler (M1.2)
;; =============================================================================

(defn run
  "Public, MCP-free seam over the read-only Datalog runner.

   Takes a spec map {:datalog :inputs :as-of :limit :slot} and returns the
   plain result map (see run-one) — never an MCP envelope. This is the one
   shared engine behind BOTH the kg supertool (slot :default, Datahike) and
   the carto datalog surface (slot :carto, Datalevin). Callers wrap the
   result in whatever envelope they need; the read-only mutating-form? gate
   and result cap live in run-one and apply to every slot."
  [spec]
  (run-one spec))

(defn handle-datalog
  "Read-only Datalog MCP endpoint.

   Params (kebab or snake):
     :datalog (or :datalog_query) EDN string, vector, or map (required)
     :inputs                       optional sequence of additional Datalog inputs
     :as-of                        optional tx-id (long) or ISO timestamp
     :limit                        optional cap on result count (default 1000)

   Rejects any query containing mutating syntax."
  [{:keys [datalog datalog_query inputs as-of as_of limit] :as _params}]
  (let [q-input (or datalog datalog_query)
        as-of*  (or as-of as_of)]
    (log/info "kg/datalog" {:has-query? (some? q-input)
                            :has-inputs? (some? inputs)
                            :as-of as-of*})
    (try
      (let [r (run-one {:datalog q-input
                        :inputs  inputs
                        :as-of   as-of*
                        :limit   limit})]
        (if (:success r)
          ;; Faithful keyword rendering before JSON — see json-faithful-results
          ;; (data.json drops keyword namespaces via `name`). Emit boundary only.
          (text-result (update r :results cq/json-faithful-results))
          (error-result (:error r))))
      (catch Exception e
        (log/error e "kg/datalog failed")
        (error-result (str "Datalog query failed: " (ex-message e)))))))

;; =============================================================================
;; Multi-query handler (U1.2 — named bag)
;; =============================================================================

(defn- normalize-queries
  "Coerce :queries input into a vector of [name spec] pairs.

   Accepted forms:
     - map  {name -> spec-or-edn-string}
     - vec  [spec-with-:name ...]
   spec is either an EDN string (treated as :datalog) or a map containing
   :datalog plus optional :inputs / :as-of / :limit overrides.

   Returns {:ok [[name spec-map] ...]} or {:err msg}."
  [queries]
  (cond
    (nil? queries)
    {:err "queries is required (map of name->spec or vector of specs with :name)"}

    (map? queries)
    (let [coerced
          (mapv (fn [[k v]]
                  (let [n (cond
                            (keyword? k) (name k)
                            (string? k)  k
                            :else        (str k))
                        spec (cond
                               (string? v) {:datalog v}
                               (vector? v) {:datalog v}
                               (map? v)    v
                               :else       {:datalog v})]
                    [n spec]))
                queries)]
      (if (empty? coerced)
        {:err "queries map is empty"}
        {:ok coerced}))

    (sequential? queries)
    (let [vs (vec queries)]
      (if (empty? vs)
        {:err "queries vector is empty"}
        (let [pairs
              (map-indexed
               (fn [i q]
                 (cond
                   (map? q)
                   (let [n (or (:name q) (some-> q :name str)
                               (str "q" i))
                         n* (cond (keyword? n) (name n)
                                  (string? n)  n
                                  :else        (str n))]
                     [n* (dissoc q :name)])
                   (string? q)
                   [(str "q" i) {:datalog q}]
                   :else
                   [(str "q" i) {:datalog q}]))
               vs)
              names (map first pairs)]
          (if (= (count names) (count (set names)))
            {:ok (vec pairs)}
            {:err (str "duplicate query names in vector form: "
                       (->> names frequencies (filter #(> (val %) 1)) (map key) vec))}))))

    :else
    {:err (str "queries must be map or vector; got " (type queries))}))

(defn handle-multi-datalog
  "Run a named bag of read-only Datalog queries in one call.

   Params (kebab or snake):
     :queries  required — map {name -> spec} OR vector of specs (each with :name).
               spec is an EDN string (becomes :datalog) or a map with keys
               :datalog (required), :inputs, :as-of, :limit (per-query overrides).
     :inputs   optional default :inputs for queries lacking it
     :as-of    optional default :as-of for queries lacking it
     :limit    optional default per-query cap (default 1000)

   Returns:
     {:success true
      :total-queries N
      :success-count S
      :failed-count F
      :results {name -> {:success bool ...query result map.../:error msg}}}

   Per-query failures are isolated — one bad query never aborts the bag.
   Each query is independently parsed, safety-checked, and capped."
  [{:keys [queries inputs as-of as_of limit] :as _params}]
  (let [as-of* (or as-of as_of)]
    (log/info "kg/multi-datalog" {:n (cond (map? queries) (count queries)
                                           (sequential? queries) (count queries)
                                           :else 0)
                                  :as-of as-of*})
    (try
      (let [norm (normalize-queries queries)]
        (if (:err norm)
          (error-result (:err norm))
          (let [pairs   (:ok norm)
                results (reduce
                         (fn [acc [n spec]]
                           (let [merged {:datalog (or (:datalog spec)
                                                      (:datalog_query spec))
                                         :inputs  (or (:inputs spec) inputs)
                                         :as-of   (or (:as-of spec) (:as_of spec) as-of*)
                                         :limit   (or (:limit spec) limit)}
                                 r      (try
                                          (run-one merged)
                                          (catch Exception e
                                            {:success false
                                             :error (str "uncaught: " (ex-message e))}))]
                             ;; Faithful per-query :results (the inner result
                             ;; map) before JSON; the outer name->result index
                             ;; keeps its keyword keys untouched.
                             (assoc acc n (cond-> r
                                            (contains? r :results)
                                            (update :results cq/json-faithful-results)))))
                         {}
                         pairs)
                total      (count pairs)
                successes  (count (filter (comp :success val) results))
                failures   (- total successes)]
            (text-result {:success       true
                          :total-queries total
                          :success-count successes
                          :failed-count  failures
                          :results       results}))))
      (catch Exception e
        (log/error e "kg/multi-datalog failed")
        (error-result (str "multi-datalog failed: " (ex-message e)))))))