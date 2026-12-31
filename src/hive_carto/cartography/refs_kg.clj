;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.refs-kg
  "Stored-edge ReferenceSource adapter — the KG counterpart of `KondoSource`.

   `KondoSource` (in `refs`) runs clj-kondo LIVE over source; `KGSource` reads
   the carto KG's stored :depends-on edges (`carto callers` / `carto definition`
   / `carto search`). Both satisfy `ReferenceSource`, so the domain core
   `reference-report` assembles references / definitions / ambiguity identically
   over either — the port's second adapter, converging `carto refs` (live) with
   `carto callers` (stored) on one core.

   The clj-kondo path is exact (every reference resolved to a canonical target,
   with a call-site column). Newer stored edges preserve that location too;
   legacy definition-level edges may lack `:col`, which the handler reports as
   incomplete occurrence parity rather than treating as an exact match."
  (:require [hive-carto.cartography.refs :as refs]
            [hive-carto.carto-editing.queries :as q]))

;; ============================================================================
;; KG row -> occurrence value object (through the shared `refs` factories)
;; ============================================================================

(defn caller-row->hit
  "Project a `carto-callers` row (an incoming :depends-on edge) into a
   :reference occurrence resolving to `target` ({:ns :name}). The row's :qn is
   the enclosing caller def; :name/:ref-to come from the resolved target.
   Occurrence-bearing stored edges provide :col; legacy rows omit it."
  [target row]
  (refs/->reference {:qn         (:qn row)
                     :file       (:file row)
                     :line       (:line row)
                     :col        (:col row)
                     :name       (:name target)
                     :ref-to     (:ns target)
                     :confidence (:confidence row)}))

(defn def-row->hit
  "Project a `carto-definition` row into a :definition occurrence."
  [row]
  (refs/->definition {:qn   (:qn row)
                      :file (:file row)
                      :line (:line row)
                      :col  (:col row)}))

;; ============================================================================
;; Live carto-facade query fns (injectable — DIP; tests pass pure stubs)
;; ============================================================================

(defn default-resolve-qns
  "Resolve a parsed target to the concrete qn(s) to query. A qualified target is
   exactly one qn; a bare target fans out to every def whose name matches, across
   namespaces (mirrors live bare-name ambiguity)."
  [scope target]
  (if (refs/qualified? target)
    [(str (:ns target) "/" (:name target))]
    (into [] (comp (map :qn) (distinct))
          (q/carto-search {:name-pattern (:name target) :scope scope}))))

(defn default-callers
  "carto-callers rows for `qn` under `scope`."
  [scope qn]
  (q/carto-callers {:qn qn :scope scope}))

(defn literal-call-row?
  "True when a stored :depends-on row can represent a literal source reference.

   `:macroexpanded`, runtime, and other derived edge families retain their
   graph meaning for impact analysis, but are not source tokens and therefore
   must not participate in `carto refs` parity against clj-kondo. A missing
   provenance value is retained for backwards compatibility: it is a legacy
   automated row whose incomplete coordinate must remain visible rather than
   being silently discarded."
  [{:keys [source-type]}]
  (or (nil? source-type)
      (= :automated source-type)
      (= "automated" source-type)))

(defn default-defs
  "carto-definition rows for `qn` under `scope`."
  [scope qn]
  (q/carto-definition {:qn qn :scope scope}))

;; ============================================================================
;; KGSource — the adapter
;; ============================================================================

(defrecord KGSource [resolve-qns callers defs]
  refs/ReferenceSource
  (references [_ target]
    (into []
          (mapcat (fn [qn]
                    (let [t (refs/parse-target qn)]
                      (->> (callers qn)
                           (filter literal-call-row?)
                           (map #(caller-row->hit t %))))))
          (resolve-qns target)))
  (definitions [_ target]
    (into []
          (mapcat (fn [qn] (map def-row->hit (defs qn))))
          (resolve-qns target))))

(defn kg-source
  "Adapter: a ReferenceSource over the carto KG's stored :depends-on edges for
   `scope` (a project-id, or nil = cross-project). Query fns are injectable —
   defaults hit the live carto facade; tests pass pure stubs closed over fixture
   data. Compose several with `refs/composite-source` for a multi-scope search."
  ([scope] (kg-source scope nil))
  ([scope {:keys [resolve-qns callers defs]
           :or   {resolve-qns (partial default-resolve-qns scope)
                  callers      (partial default-callers scope)
                  defs         (partial default-defs scope)}}]
   (->KGSource resolve-qns callers defs)))
