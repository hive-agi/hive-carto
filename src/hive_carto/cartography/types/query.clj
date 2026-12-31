(ns hive-carto.cartography.types.query
  "Pure projection: candidates -> facts -> the `types` answer.

   No store, no files, no registry of its own. Everything variable is passed
   in — the ladder ORDER included — so the whole projection is exercisable
   without a scanned scope."
  (:require [clojure.string :as str]
            [hive-carto.cartography.types.candidate :as cand]
            [hive-carto.cartography.types.registry :as registry]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn classify
  "Candidates -> {:facts [...] :rejected [...]}.

   Each fact is stamped with `source` (:index or :source) — the dialects are
   kept ignorant of provenance so that no dialect can report a fact as better
   evidenced than it is.

   :rejected collects the dialects that THREW or answered a malformed fact.
   Aggregated rather than dropped: a dialect that is broken for every candidate
   would otherwise look exactly like one that abstained for every candidate."
  [candidates source]
  (reduce (fn [acc c]
            (let [{:keys [fact rejected]} (registry/classify* c)]
              (cond-> acc
                fact          (update :facts conj (assoc fact :source source))
                (seq rejected) (update :rejected into rejected))))
          {:facts [] :rejected []}
          candidates))

(defn fact-key
  "Identity of a fact for de-duplication. Pure.

   The two legs see the same construct through different windows and SPELL IT
   DIFFERENTLY. One `(m/=> read-forms ...)` is `ns/read-forms` to the source
   leg, which reads the contract's own second element, and `ns/=>:read-forms`
   to the index, which files it under a minted qn. Keying on the qn counts
   that contract twice.

   So a CONTRACT is identified by what it constrains — its subject — and only
   a fact with no subject falls back to its qn. The file is part of the key;
   the LINE is not, because the legs can disagree on it through a
   reader-conditional branch while naming the same construct."
  [f]
  [(:dialect f) (:type-kind f) (or (:subject f) (:qn f)) (:file f)])

(defn dedupe-facts
  "Facts -> facts, first occurrence of each `fact-key` kept, order preserved.
   Pure. Callers put the RICHER leg first: source-read facts carry references
   and a namespace an index row cannot supply."
  [facts]
  (second
   (reduce (fn [[seen out] f]
             (let [k (fact-key f)]
               (if (contains? seen k)
                 [seen out]
                 [(conj seen k) (conj out f)])))
           [#{} []]
           facts)))

(defn ->kw
  "A filter value written as a string, keyword or symbol -> keyword, or nil
   for blank/absent. Accepts a leading colon so `:malli` and `malli` are the
   same filter. Pure."
  [x]
  (cond
    (keyword? x) x
    (symbol? x)  (keyword (str x))
    (string? x)  (let [s (str/trim x)]
                   (when-not (str/blank? s)
                     (keyword (cond-> s (str/starts-with? s ":") (subs 1)))))
    :else nil))

(defn matches?
  "True when `fact` satisfies the caller's filters. Pure.

   :qn is EXACT and is tried against the fact's own qn AND its :subject. A
   contract is filed under the schema that states it but is ABOUT the fn it
   constrains, and a caller asking `qn = that fn` means the latter.

   :ns-pattern is a namespace PREFIX, matching every other carto read, and is
   likewise tried against the subject's namespace."
  [fact {:keys [qn ns-pattern dialect kind tier]}]
  (and (or (str/blank? qn)
           (= qn (:qn fact))
           (= qn (:subject fact)))
       (or (str/blank? ns-pattern)
           (boolean (some-> (:ns fact) (str/starts-with? ns-pattern)))
           (boolean (some-> (:subject fact) cand/qn-ns (str/starts-with? ns-pattern))))
       (or (nil? dialect) (= dialect (:dialect fact)))
       (or (nil? kind)    (= kind (:type-kind fact)))
       (or (nil? tier)    (= tier (:tier fact)))))

(defn ladder-profile
  "Facts + the ladder order -> the LadderProfile. Pure.

   :evidence is TOTAL over `order`; a rung with nothing reads 0 rather than
   going absent, so \"measured, found none\" stays distinguishable from \"never
   looked\". :highest is the strongest rung carrying any evidence.

   The claim is :static-index and nothing stronger. Evidence that a contract
   is WRITTEN is not evidence that it HOLDS; a discharged certificate comes
   from running the ladder, never from reading the index."
  [facts order]
  (let [counts (frequencies (keep :tier facts))
        ev     (into {} (map (fn [t] [t (get counts t 0)])) order)]
    {:order         (vec order)
     :evidence      ev
     :highest       (last (filter #(pos? (long (get ev % 0))) order))
     :evidence/rung :static-index}))

(defn project
  "Facts + filters + ladder order -> the command's answer. Pure.

   :count is the number of facts that MATCHED, before :limit truncates the
   listing — a truncated list beside a full count is how a caller knows to
   narrow.

   :provable tallies the facts a foreign tier's judgement was ASKED about:
   `:asked` how many carried an answer, `:provable` how many the kernel could
   carry. A scope of Clojure reads 0/0, which is `never asked`, not `none`."
  [facts filters order]
  (let [f'     {:qn         (:qn filters)
                :ns-pattern (:ns-pattern filters)
                :dialect    (->kw (:dialect filters))
                :kind       (->kw (:kind filters))
                :tier       (->kw (:tier filters))}
        hits   (filterv #(matches? % f') facts)
        lim    (or (:limit filters) 100)
        listed (vec (take lim hits))
        asked  (filter #(contains? % :provable?) hits)]
    (cond-> {:count      (count hits)
             :by-dialect (frequencies (map :dialect hits))
             :by-kind    (frequencies (map :type-kind hits))
             :by-tier    (frequencies (map :tier hits))
             :provable   {:asked    (count asked)
                          :provable (count (filter :provable? asked))}
             :ladder     (ladder-profile hits order)
             :types      listed}
      (< (count listed) (count hits))
      (assoc :truncated? true
             :hint (str "listing capped at " lim " of " (count hits)
                        " matches; :count is the full total. Narrow with "
                        ":ns-pattern / :dialect / :kind / :tier, or raise "
                        ":limit.")))))
