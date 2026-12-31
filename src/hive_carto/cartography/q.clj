;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.q
  "Terse REPL surface over the carto code-graph — PLAIN Clojure data, no MCP
   envelope, one line per question.

       (require '[hive-carto.cartography.q :as q])
       (q/callers \"hive-carto.cartography.config/resolve-scope-or-pwd\")
       (q/impls-of \"hive-spi.memory.ports/IMemoryStoreLiveness\")
       (q/defs \"hive-carto.cartography.handlers\")
       (q/shape '(swap! ?a ?f))

   Why this exists
   ---------------
   The same questions the MCP verbs answer are worth asking from a REPL, and
   `clojure_eval` is where an agent already is when it is reading code. Going
   out through the tool boundary to ask them means a JSON envelope to unwrap
   and a `:scope` to spell out — enough friction that the questions get asked
   as ripgrep instead.

   Every fn here resolves `:scope` the same way the MCP verbs do
   (`config/resolve-scope-or-pwd`), so the common case takes no scope
   argument at all; pass one explicitly when you mean another project.

   These wrap `carto-editing.queries`, `cartography.structural-grep` and
   `cartography.query.datalog` — they add ergonomics, never a second
   implementation of a query."
  (:require [clojure.string :as str]
            [hive-carto.artisan.carto.read.search :as search]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.query.datalog :as dq]
            [hive-carto.cartography.structural-grep :as sgrep]
            [hive-carto.cartography.structural-search :as ssearch]
            [hive-carto.cartography.search-paths :as sp]
            [hive-carto.artisan.carto.read.neighbors :as neighbors]
            [hive-carto.cartography.patterns.core :as pcore]
            [hive-carto.cartography.patterns.kinds :as pkinds]
            [hive-carto.cartography.patterns.builtin]
            [hive-carto.cartography.ask :as ask-core]))

(defn scope
  "The scope these fns will use when you pass none: an explicit argument,
   else the project inferred from the working directory."
  ([] (scope nil))
  ([s] (config/resolve-scope-or-pwd s)))

;; =============================================================================
;; Definition / neighbourhood
;; =============================================================================

(defn def-of
  "The definition entry for `qn` — {:file :line :col :content :docstring ...},
   or nil when the index has no such form."
  ([qn] (def-of qn nil))
  ([qn s] (first (cq/carto-definition {:qn qn :scope (scope s)}))))

(defn callers
  "Incoming :depends-on edges for `qn` as a vector of {:qn :file :line ...}."
  ([qn] (callers qn nil))
  ([qn s] (vec (cq/carto-callers {:qn qn :scope (scope s)}))))

(defn callees
  "Outgoing :depends-on edges for `qn`."
  ([qn] (callees qn nil))
  ([qn s] (vec (cq/carto-callees {:qn qn :scope (scope s)}))))

(defn implements
  "Protocols `qn` implements — the OUTGOING :implements edges."
  ([qn] (implements qn nil))
  ([qn s] (vec (cq/carto-implements {:qn qn :scope (scope s)}))))

;; =============================================================================
;; Search
;; =============================================================================

(defn defs
  "Public defs whose namespace matches `ns-pattern`.

   `ns-pattern` is a PREFIX unless it carries a `*` (then a glob) — the same
   reading `carto_search` uses. Extra `opts` pass straight through
   (:form-type, :visibility, :limit, :lang)."
  ([ns-pattern] (defs ns-pattern nil))
  ([ns-pattern opts]
   (vec (cq/carto-search (merge {:ns-pattern ns-pattern
                                 :visibility "public"
                                 :limit      500
                                 :locations? true
                                 :scope      (scope (:scope opts))}
                                (dissoc opts :scope))))))

(defn find-name
  "Forms named `name-pattern`, in any namespace.

   EXACT whole-name equality unless you wrap it in slashes for a regex
   (`\"/rerank/\"`) or use `*` for a glob — see `search/name-pattern-mode`.
   The mode actually used is on the metadata as :name-mode, so a zero is
   never mysterious."
  ([name-pattern] (find-name name-pattern nil))
  ([name-pattern opts]
   (let [rows (vec (cq/carto-search (merge {:name-pattern name-pattern
                                            :limit        500
                                            :locations?   true
                                            :scope        (scope (:scope opts))}
                                           (dissoc opts :scope))))]
     (with-meta rows {:name-mode (search/name-pattern-mode name-pattern)}))))

(defn shape
  "Structural (AST) search: forms matching `pattern`.

   `pattern` is either an s-expression template or a KEYWORD naming a saved
   pattern from the library (`(patterns)` lists them; `(pattern k)` returns the
   whole run map instead of just the hits).

   In a template `?sym` captures one form, `_` matches one form, and `?&sym` /
   `_&` match a SEGMENT — zero or more consecutive forms, anywhere in the
   template, lazily. So '(try ?&body (catch Exception ?e nil)) finds a
   swallowed exception whatever the body length.

   Searches the scope's source roots unless you pass :paths or :file in `opts`."
  ([pattern] (shape pattern nil))
  ([pattern opts]
   (let [opts' (assoc opts :scope (scope (:scope opts)))]
     (if (keyword? pattern)
       (vec (:hits (pcore/run-pattern pattern opts')))
       ;; one definition of "structural search over a scope", shared with the
       ;; pattern library — an ad-hoc query and a saved rule must not resolve
       ;; source roots differently
       (vec (pkinds/search-scope pattern opts'))))))

(defn patterns
  "The saved pattern library: [{:key :name :description :kind :tags} ...].

   A named house rule the codebase can answer about itself — `:silent-catch`,
   `:closed-dispatch`, `:timbre-direct-require`. Run one with `pattern` or
   `shape`."
  []
  (pcore/list-patterns))

(defn pattern
  "Run the saved pattern `k` and return the whole run map — :count, :hits, and
   for a structural rule how many hits were :excluded as pattern DEFINITIONS
   rather than violations (a library matches its own literals).

   `shape` returns just the hits; this returns the accounting too."
  ([k] (pattern k nil))
  ([k opts]
   (pcore/run-pattern k (assoc opts :scope (scope (:scope opts))))))

(defn ask
  "Ask the codebase one question and let carto pick the modality — a saved
   pattern (keyword), an AST template (s-expression or its string), a
   \"ns/name\" definition, a map of multi-search params, or plain prose.

   The chosen :modality comes back with the answer, so a mis-route is visible
   rather than looking like an empty result."
  ([question] (ask question nil))
  ([question opts] (ask-core/ask question opts)))

(defn understand
  "Everything carto knows about `qn` in one map: definition, callers, callees,
   protocols implemented and implementors, blast radius, and the runtime half.

   The runtime half invokes NOTHING unless you pass `:sample` — a vector of
   argument vectors — or a `:recorder` holding an earlier recording. Without
   either it reports :observed? false and says why."
  ([qn] (understand qn nil))
  ([qn opts] (ask-core/understand qn opts)))

;; =============================================================================
;; Datalog
;; =============================================================================

(defn q
  "Read-only Datalog over the :carto slot. Returns the RESULTS, not the
   envelope — the envelope's diagnostics are on the metadata (:truncated,
   :warnings, :result-count), so a truncated or attribute-typo'd query is
   still discoverable without getting in the way of the common case."
  ([datalog] (q datalog nil))
  ([datalog opts]
   (let [r (dq/query-carto-datalog (merge {:datalog datalog
                                           :scope   (scope (:scope opts))}
                                          (dissoc opts :scope)))]
     (if (:success r)
       (with-meta (vec (:results r))
         (select-keys r [:result-count :truncated :warnings :scope]))
       (throw (ex-info (str "q/q: " (:error r)) r))))))

(defn impls-of
  "The qns that IMPLEMENT `protocol-qn` — the reverse of `implements`.

   The stored graph keys its edges by entry-id UUID, not by qn, so this is not
   a datalog one-liner: the protocol has to be resolved to its entry-id, the
   incoming :implements edges read, and each :from mapped back to a qn.
   `neighbor-rows` already does that round-trip for callers/callees, so this
   asks it for :implements rather than repeating the resolution
   (kanban [CARTO-IMPL-BY] 20260615175311-4fa63f80).

   The answer is trustworthy again as of the CARTO-IMPLEMENTS-CARTESIAN fix
   (an earlier bug report, closed 2026-08-01). This docstring used to
   say the opposite: the scan wrote a near-complete cross join, 99.1% of every
   possible (record, protocol) pair, so both directions returned roughly the
   whole scope. Re-measured 2026-08-19 on hive-carto — 618 :implements edges
   over 516 distinct :from and 89 distinct :to, 1.3% of the 45924 possible
   pairs — the relation is sparse and specific."
  ([protocol-qn] (impls-of protocol-qn nil))
  ([protocol-qn opts]
   (->> (neighbors/neighbor-rows :in {:qn       protocol-qn
                                      :scope    (scope (:scope opts))
                                      :relation :implements})
        (map :qn)
        (remove str/blank?)
        distinct
        vec)))
