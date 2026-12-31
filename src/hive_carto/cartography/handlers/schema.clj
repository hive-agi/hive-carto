;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.schema
  "The `schema` command: what is contracted here, and by what.

   Boundary over `cartography.schema-query`. The pure half builds the query
   and shapes the rows; this one runs it and wraps the envelope, so the whole
   projection is testable without a store.

   A READ over the index as it stands — no re-index, and no write. It answers
   from the `:has-schema` edges the scanner already emits."
  (:require [clojure.string :as str]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.query.datalog :as cq]
            [hive-carto.cartography.schema-query :as sq]
            [hive-dsl.result :as r]
            [hive-carto.cartography.staleness :as staleness]))

(defn zero-answer
  "The extra keys an EMPTY answer carries, qualified by what the index can
   support.

   `scope-empty?` is whether the scope holds any `:has-schema` edge AT ALL;
   `health` is the index-health map, or nil when no scan has finalized.

   Returns `{:zero/reason kw :hint str}`. The reason is the machine-readable
   half: a caller must be able to branch on it without parsing prose."
  [qn scope-empty? health]
  (let [subject (if (str/blank? qn) "" (str " for " qn))]
    (cond
      (and scope-empty? (nil? health))
      {:zero/reason :never-scanned
       :hint (str "no contract found" subject
                  ", and this scope has no finalized scan — so the zero is "
                  "about the INDEX, not about the code. Run "
                  "`carto scan :force true :scope <scope>`, then ask again.")}

      scope-empty?
      {:zero/reason :satellite-edges-absent
       :hint (str "no contract found" subject
                  ", and the scope carries NO `:has-schema` edge at all. Those "
                  "edges are minted by a full scan; a delta sync does not "
                  "produce them, and the delta gate does not repair a scope "
                  "that is merely missing an edge class. Run "
                  "`carto scan :force true :scope <scope>` before reading this "
                  "as an absence of contracts.")}

      :else
      {:zero/reason :uncontracted
       :hint (str "no contract found" subject
                  ". The scope's contract edges ARE present, so this fn is "
                  "uncontracted rather than missing — `carto contract-density` "
                  "ranks the uncontracted queue, and `carto mallify` installs "
                  "one.")})))

(defn handle-schema*
  "See `handle-schema`. `run` is injected: (fn [spec] -> datalog result map).
   `health` is injected: (fn [scope] -> index-health map | nil), used only to
   tell a never-scanned scope from an indexed one when the answer is empty."
  ([run params] (handle-schema* run (fn [_] nil) params))
  ([run health params]
   (let [{:keys [scope qn ns-pattern head limit]} (common/normalize-params params)
         result (run {:datalog sq/contracts-query :scope scope :limit 10000})]
     (if-not (:success result)
       (common/error-result
        (str "schema: " (or (:error result) "carto datalog query failed")))
       (let [rows   (:results result)
             answer (sq/project rows {:qn qn :ns-pattern ns-pattern
                                      :head head :limit limit})]
         (common/text-result
          (cond-> (assoc answer :command "schema")
            (not (str/blank? scope))      (assoc :scope scope)
            (not (str/blank? qn))         (assoc :qn qn)
            (not (str/blank? ns-pattern)) (assoc :ns-pattern ns-pattern)
            (zero? (:count answer))
            (merge (zero-answer qn (empty? rows)
                                (r/rescue nil (health scope)))))))))))

(defn handle-schema
  "What is contracted in this scope, and by what.

   Answers the two questions the `:has-schema` payload could only be asked by
   hand-written datalog before: the contract OF a fn, and the contract
   inventory of a namespace or scope.

   Params:
     scope       project-id or absolute path (defaults to the cwd-derived scope)
     qn          EXACT subject — the contract constraining this fn
     ns-pattern  namespace PREFIX over the subject
     head        \"=>\" (malli) or \"fdef\" (clojure.spec)
     limit       cap on the LISTING; :count stays the full match count

   Returns {:command :scope :count :by-head :contracts [{:head :subject :text}]},
   plus :truncated?/:hint when the listing was capped.

   An EMPTY answer also carries `:zero/reason` — :never-scanned,
   :satellite-edges-absent or :uncontracted. Only the last of the three is a
   statement about the CODE; the other two are statements about the index.

   Related: `carto contract-density` measures the share of fns carrying one and
   ranks what is missing; `carto callers` on a schema VAR answers the converse
   question — which contracts embed it."
  [params]
  (handle-schema* cq/query-carto-datalog staleness/index-health params))
