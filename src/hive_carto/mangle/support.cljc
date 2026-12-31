(ns hive-carto.mangle.support
  "Pure server-side support record for a ready keyed-permutation plan.

   A mangle plan rewrites a closed kernel's private vars into customer-keyed
   names (`k_<customer-tag>_<n>`, see hive-carto.mangle.kernel). The customer
   then ships those names in its own stack traces and nobody outside the minting
   side can read them. This namespace builds the de-mangling table a support
   engineer holds, from the plan's OWN inverse map, and answers exact symbol
   lookups against it.

   The server key is never an input here: `support-record` takes a ready plan
   and a support key (customer, coordinate, version, artifact digest) and
   nothing else, so a record cannot disclose a key it is never given. The
   record schema is CLOSED, so an extra field — a key included — is a
   validation failure rather than a silently carried secret.

   Lookups are exact and never guess:
     * :resolved — the supplied qualified symbol is in the record;
     * :unknown  — not in the record; the supplied symbol is returned verbatim,
                   so unknown symbols are preserved, never dropped or rewritten;
     * :foreign  — the symbol carries ANOTHER customer's tag; refused, so one
                   customer's record never de-mangles another customer's layout;
     * :stale    — the query is bound to a different artifact digest than the
                   record was built for;
     * :refused  — a malformed query, or a record that is not :ready.

   Frames are SUPPLIED symbols. This namespace performs an exact lookup on the
   qualified symbol it is handed and does not parse JVM stack-frame encodings;
   a frame that is not a qualified symbol is reported unknown/unqualified
   rather than guessed at.

   Refusals are values, not throws: every public function returns a result that
   says what it refused and why."
  (:require [clojure.string :as str]
            [hive-carto.mangle.kernel :as kernel]
            [malli.core :as m]))

(def NonBlank kernel/NonBlank)

(def QualifiedName kernel/QualifiedName)

(def Digest
  "Lowercase sha256 hex, with an optional `sha256:` prefix."
  [:re #"^(?:sha256:)?[0-9a-f]{64}$"])

(def Key
  "What a support record is keyed by: the mint identity plus the artifact it
   describes. A query bound to another digest is stale, not a hit."
  [:map {:closed true}
   [:support/customer-id NonBlank]
   [:support/coordinate NonBlank]
   [:support/version NonBlank]
   [:support/artifact-digest Digest]])

(def Issue
  [:map {:closed true}
   [:issue/type :keyword]
   [:issue/detail {:optional true} :string]
   [:issue/symbols {:optional true} [:vector :string]]])

(def Record
  "The de-mangling table. `:support/inverse-map` maps the mangled qualified
   symbol the customer sees back to the canonical qualified symbol."
  [:map {:closed true}
   [:support/status [:= :ready]]
   [:support/key Key]
   [:support/customer-tag NonBlank]
   [:support/source-verification [:= :carto/refactor-tx-isomorphism]]
   [:support/inverse-map [:map-of QualifiedName QualifiedName]]
   [:support/entry-count [:int {:min 1}]]])

(def Refused
  [:map {:closed true}
   [:support/status [:= :refused]]
   [:support/issues [:vector Issue]]])

(def SupportRecord [:or Record Refused])

(def Resolution
  [:map {:closed true}
   [:support/status [:enum :resolved :unknown :foreign :stale :refused]]
   [:symbol :string]
   [:entry/canonical {:optional true} QualifiedName]
   [:support/issues {:optional true} [:vector Issue]]])

;; ---------------------------------------------------------------------------
;; qualified-name helpers (the kernel preserves namespaces; only the short name
;; is permuted, so a mangled name and its canonical share a namespace).

(defn- namespace-of [qn]
  (subs qn 0 (.lastIndexOf qn "/")))

(defn- short-name-of [qn]
  (subs qn (inc (.lastIndexOf qn "/"))))

(defn- qualified?
  "A supplied symbol we will look up exactly: a non-blank `ns/name`. Anything
   else is reported unknown rather than parsed."
  [s]
  (and (string? s)
       (not (str/blank? s))
       (pos? (.indexOf s "/"))))

(defn- customer-tag-of
  "The customer tag embedded in a mangled short name (`k_<tag>_<n>`), or nil
   when the symbol is not a mangled name at all."
  [mangled]
  (when (qualified? mangled)
    (second (re-find #"^k_([0-9a-f]+)_" (short-name-of mangled)))))

(defn- duplicate-values [m]
  (->> (vals m)
       frequencies
       (keep (fn [[v n]] (when (> n 1) v)))
       sort
       vec))

;; ---------------------------------------------------------------------------
;; validation

(defn- plan-issues
  "A support record may only be built from a ready, iso-verified plan."
  [plan]
  (cond
    (not= :ready (:mangle/status plan))
    [{:issue/type :support/not-ready-plan
      :issue/detail "a support record is built from a :ready, iso-verified plan"}]

    (not (true? (:mangle/isomorphic? plan)))
    [{:issue/type :support/unverified-plan
      :issue/detail "plan is not isomorphic"}]

    (not= :carto/refactor-tx-isomorphism (:mangle/verification plan))
    [{:issue/type :support/unverified-plan
      :issue/detail "plan does not carry the carto iso gate"}]

    (not (m/validate kernel/ReadyPlan plan))
    [{:issue/type :support/not-ready-plan
      :issue/detail "plan does not validate against the ready-plan schema"}]

    :else nil))

(defn- key-issues [k]
  (if (m/validate Key k)
    []
    [{:issue/type :support/malformed-key
      :issue/detail "customer, coordinate, version and artifact digest are required"}]))

(defn- inverse-issues
  "Malformed or ambiguous inverse maps are refused. Ambiguity is either a
   canonical symbol reachable from two mangled names, or two canonical symbols
   sharing one mangled name — in both cases a pasted symbol names no single
   symbol. A mangled name whose namespace drifted from its canonical is
   malformed: the kernel only permutes short names."
  [customer-tag rename-map inverse]
  (let [foreign (->> (keys inverse)
                     (remove #(= customer-tag (customer-tag-of %)))
                     sort
                     vec)
        ambiguous (->> (into (duplicate-values rename-map)
                             (duplicate-values inverse))
                       distinct
                       sort
                       vec)
        drifted (->> inverse
                     (keep (fn [[mangled canonical]]
                             (when-not (= (namespace-of mangled)
                                          (namespace-of canonical))
                               mangled)))
                     sort
                     vec)]
    (cond-> []
      (empty? inverse)
      (conj {:issue/type :support/empty-map})

      (seq foreign)
      (conj {:issue/type :support/foreign-tag :issue/symbols foreign})

      (seq ambiguous)
      (conj {:issue/type :support/ambiguous-map :issue/symbols ambiguous})

      (seq drifted)
      (conj {:issue/type :support/malformed-map :issue/symbols drifted}))))

(defn- inconsistent-entries
  "Entries that do not agree with the plan's own rename map."
  [rename-map inverse]
  (let [expected (into {}
                       (map (fn [[qn new-name]]
                              [(str (namespace-of qn) "/" new-name) qn]))
                       rename-map)]
    (->> inverse
         (keep (fn [[mangled canonical]]
                 (when-not (= canonical (get expected mangled)) mangled)))
         sort
         vec)))

(defn- refuse [issues]
  {:support/status :refused :support/issues (vec issues)})

;; ---------------------------------------------------------------------------
;; public surface

(defn support-record
  "Build the de-mangling support record for a ready plan and an artifact digest.

   Two arities: `(support-record plan key)` with a `Key` map, or
   `(support-record plan customer-id coordinate version artifact-digest)`.

   Takes NO server key, so the record cannot carry one; refuses a plan that is
   not ready/iso-verified, a malformed key and a malformed or ambiguous inverse
   map, returning `{:support/status :refused :support/issues [...]}`."
  ([plan k]
   (support-record plan
                   (:support/customer-id k)
                   (:support/coordinate k)
                   (:support/version k)
                   (:support/artifact-digest k)))
  ([plan customer-id coordinate version artifact-digest]
   (let [k {:support/customer-id customer-id
            :support/coordinate coordinate
            :support/version version
            :support/artifact-digest artifact-digest}
         issues (into (vec (plan-issues plan)) (key-issues k))]
     (if (seq issues)
       (refuse issues)
       (let [customer-tag (:mangle/customer-tag plan)
             inverse (:mangle/support-map plan)
             rename-map (:mangle/rename-map plan)
             structural (inverse-issues customer-tag rename-map inverse)
             inconsistent (inconsistent-entries rename-map inverse)
             ;; a structural fault is already the diagnosis; report it alone so
             ;; one malformed map does not read as two independent problems.
             problems (if (seq structural)
                        structural
                        (cond-> []
                          (or (seq inconsistent)
                              (not= (count rename-map) (count inverse)))
                          (conj {:issue/type :support/inconsistent-plan
                                 :issue/detail "support map is not the inverse of the rename map"
                                 :issue/symbols (vec inconsistent)})))]
         (if (seq problems)
           (refuse problems)
           {:support/status :ready
            :support/key k
            :support/customer-tag customer-tag
            :support/source-verification (:mangle/verification plan)
            :support/inverse-map inverse
            :support/entry-count (count inverse)}))))))

(defn index-records
  "Group ready records by their exact support key.

   Only records that validate are indexed; two records claiming the same key are
   reported under `:index/conflicts` and NEITHER is indexed, so an ambiguous
   index can never answer a lookup."
  [records]
  (let [records (if (sequential? records) records [records])
        ready (filter #(m/validate Record %) records)
        grouped (group-by :support/key ready)
        conflicts (->> grouped
                       (keep (fn [[k rs]] (when (> (count rs) 1) k)))
                       vec)
        by-key (into {}
                     (for [[k rs] grouped
                           :when (= 1 (count rs))]
                       [k (first rs)]))]
    {:index/by-key by-key
     :index/conflicts conflicts
     :index/rejected (count (remove #(m/validate Record %) records))}))

(defn lookup-record
  "Exact support-key lookup: customer, coordinate, version AND artifact digest
   must all match, or the answer is nil."
  [index k]
  (when (m/validate Key k)
    (get (:index/by-key index) k)))

(defn demangle
  "Exact de-mangling of ONE supplied qualified symbol.

   `opts`: `:symbol` (required, the qualified symbol as supplied) and
   `:artifact-digest` (optional; when given and different from the record's,
   the answer is :stale).

   Returns a `Resolution`: :resolved with `:entry/canonical`, or :unknown /
   :foreign / :stale / :refused with `:symbol` returned verbatim."
  [record {:keys [symbol artifact-digest]}]
  (let [s (if (string? symbol) symbol (str symbol))
        tag (customer-tag-of s)]
    (cond
      (not (= :ready (:support/status record)))
      {:support/status :refused
       :symbol s
       :support/issues (if (seq (:support/issues record))
                         (:support/issues record)
                         [{:issue/type :support/malformed-record}])}

      (not (qualified? s))
      {:support/status :unknown
       :symbol s
       :support/issues [{:issue/type :support/unqualified-frame
                         :issue/detail "exact-qualified-symbol lookup: supply ns/name"}]}

      (and (some? artifact-digest)
           (not= artifact-digest (get-in record [:support/key :support/artifact-digest])))
      {:support/status :stale
       :symbol s
       :support/issues [{:issue/type :support/stale-artifact
                         :issue/detail "query digest differs from the record's"}]}

      (and tag (not= tag (:support/customer-tag record)))
      {:support/status :foreign
       :symbol s
       :support/issues [{:issue/type :support/foreign-customer-tag
                         :issue/detail "symbol belongs to another customer's layout"}]}

      :else
      (if-let [canonical (get (:support/inverse-map record) s)]
        {:support/status :resolved :symbol s :entry/canonical canonical}
        {:support/status :unknown :symbol s}))))

(defn demangle-frames
  "Exact de-mangling of SUPPLIED frame symbols, in order.

   Each frame is a qualified symbol string, or a map with `:frame/symbol` (other
   keys are ignored). Nothing here parses a JVM stack-frame encoding: a frame
   that is not a qualified symbol comes back :unknown with an
   :support/unqualified-frame issue, never a guess.

   `opts`: `:frames` and an optional `:artifact-digest` applied to every frame.
   Unknown symbols are preserved verbatim under `:symbols/unresolved`."
  [record {:keys [frames artifact-digest]}]
  (let [frames (vec frames)]
    (if-not (= :ready (:support/status record))
      {:support/status :refused
       :support/issues (if (seq (:support/issues record))
                         (:support/issues record)
                         [{:issue/type :support/malformed-record}])
       :frame-count (count frames)
       :frames []}
      (let [supplied (mapv (fn [f] (if (map? f) (:frame/symbol f) f)) frames)
            resolutions (mapv #(demangle record {:symbol %
                                                 :artifact-digest artifact-digest})
                              supplied)
            by-status (frequencies (map :support/status resolutions))]
        {:support/status :ok
         :frame-count (count supplied)
         :frames resolutions
         :frames/summary (merge {:resolved 0 :unknown 0 :foreign 0 :stale 0 :refused 0}
                                by-status)
         :symbols/unresolved (->> resolutions
                                  (filter #(= :unknown (:support/status %)))
                                  (mapv :symbol))}))))

(defn attribute
  "Which record — i.e. which customer — owns a supplied symbol.

   Exact match over an index. A symbol no record resolves is :unattributed; one
   that several records resolve is :ambiguous, never a guess."
  [index {:keys [symbol artifact-digest]}]
  (let [s (if (string? symbol) symbol (str symbol))
        matches (->> (:index/by-key index)
                     (filter (fn [[_ record]]
                               (= :resolved (:support/status
                                             (demangle record {:symbol s
                                                               :artifact-digest artifact-digest})))))
                     (mapv key))]
    (case (count matches)
      0 {:support/status :unattributed :symbol s}
      1 (let [k (first matches)]
          {:support/status :attributed
           :symbol s
           :support/customer-id (:support/customer-id k)
           :support/coordinate (:support/coordinate k)
           :support/version (:support/version k)
           :support/artifact-digest (:support/artifact-digest k)})
      {:support/status :ambiguous :symbol s :support/matches matches})))

(m/=> support-record [:function
                      [:=> [:cat :any :any] SupportRecord]
                      [:=> [:cat :any :any :any :any :any] SupportRecord]])
(m/=> index-records [:=> [:cat :any] :map])
(m/=> lookup-record [:=> [:cat :any :any] [:maybe Record]])
(m/=> demangle [:=> [:cat :any :any] Resolution])
(m/=> demangle-frames [:=> [:cat :any :any] :map])
(m/=> attribute [:=> [:cat :any :any] :map])
