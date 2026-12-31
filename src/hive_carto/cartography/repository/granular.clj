;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.repository.granular
  "Granular-retrieval concretion for the carto Repository: a single record
   satisfying ISnippetRead + ISemanticRead by composing the EXISTING snippet
   resolver + carto vector facade.

   This is the `granular` injection seam for SlotRepository (its `granular`
   field). The protocols stay backend-agnostic; THIS record is the concretion
   that names the concrete store path (vectordb-facade :carto + the qn
   resolver). All backend calls go through lazy requiring-resolve so test envs
   without the live qdrant/:carto store degrade to a typed Result instead of
   throwing — LSP: same Result shape whether the backend is live or absent."
  (:require [hive-dsl.result :as r]
            [hive-carto.cartography.repository :as repo]
            [hive-carto.cartography.scope :as scope]))

;; =============================================================================
;; Lazy backend resolution (no compile-time coupling to the live store)
;; =============================================================================

(defn- resolver-fn []
  (r/rescue nil (requiring-resolve 'hive-carto.artisan.carto.read.resolve/resolve-qn-raw)))

(defn- query-entries-fn []
  (r/rescue nil (requiring-resolve 'hive-carto.cartography.vectordb-facade/query-entries)))

(defn- get-entry-fn []
  (r/rescue nil (requiring-resolve 'hive-carto.cartography.vectordb-facade/get-entry-by-id)))

(defn- search-similar-fn []
  (r/rescue nil (requiring-resolve 'hive-carto.cartography.vectordb-facade/search-similar)))

(defn- unavailable [cap]
  (r/err :carto/granular-unavailable
         {:cap cap :reason "carto snippet/vector backend not on classpath"}))

;; =============================================================================
;; Pure shaping helpers
;; =============================================================================

(defn locate-row
  "Pure: project a `resolve-qn-raw` result into the canonical locate row.
   `nil` resolution -> nil (caller turns into :carto/qn-unresolved)."
  [{:keys [qn entry-id entry-ids location snippet] :as res}]
  (when res
    {:qn        qn
     :entry-id  entry-id
     :entry-ids (or entry-ids (when entry-id [entry-id]))
     :file      (:file location)
     :line      (:line location)
     :col       (:col location)
     :form-text (:form-text location)
     :project-id (:project-id snippet)}))

(defn snippet-row
  "Pure: project a carto snippet entry (vectordb row) into a content row.
   Tags carry qn:/ns:/form:/vis:/line: prefixes."
  [{:keys [id content tags project-id] :as entry}]
  (when entry
    (let [tag-val (fn [pre] (some (fn [t] (when (and (string? t) (.startsWith ^String t pre))
                                            (subs t (count pre))))
                                  tags))]
      {:entry-id   id
       :qn         (tag-val "qn:")
       :ns         (tag-val "ns:")
       :form-type  (tag-val "form:")
       :visibility (tag-val "vis:")
       :file       (tag-val "file:")
       :line       (some-> (tag-val "line:") parse-long)
       :content    content
       :project-id project-id})))

(defn normalize-semantic
  "Pure: coerce whatever the carto vector facade returns into a vec of clean
   similarity rows. The facade may return either a bare seq of entry maps OR a
   {:success? :count :results [...]} envelope whose results are opaque backend
   scored points; we extract id/score/qn/content/tags defensively and DROP
   fields we cannot read (graceful degrade — never throw on an opaque shape).

   :qn is read from a carto `qn:` tag when present (the carto snippet row shape),
   else from :_qname (other backends). :tags is carried through ONLY when present
   so a structural consumer (semantic-grep) can project ns/form-type/visibility."
  [raw]
  (let [rows (cond
               (sequential? raw)      raw
               (and (map? raw)
                    (contains? raw :results)) (:results raw)
               :else                  [])
        qn-from-tags (fn [tags]
                       (some (fn [t] (when (and (string? t) (.startsWith ^String t "qn:"))
                                       (subs t (count "qn:"))))
                             tags))]
    (->> rows
         (keep (fn [row]
                 (cond
                   (map? row)
                   (let [tags (:tags row)]
                     (cond-> {:entry-id (or (:id row) (:entry-id row))
                              :score    (let [d (:distance row)]
                                          (or (:score row) (when (number? d) (max 0.0 (- 1.0 (double d))))))
                              :qn       (or (qn-from-tags tags) (:_qname row))
                              :content  (:content row)}
                       tags (assoc :tags tags)))
                   ;; opaque backend scored-point: best-effort id/score via reflection,
                   ;; degrade the rest. Never throw.
                   :else
                   (r/rescue {:entry-id nil :score nil :opaque true}
                     {:entry-id (str (some-> (.getId ^Object row)))
                      :score    (try (.getScore ^Object row) (catch Throwable _ nil))
                      :opaque   true}))))
         vec)))

;; =============================================================================
;; KgSnippetSemanticAdapter — the granular concretion
;; =============================================================================

(defrecord KgSnippetSemanticAdapter []
  repo/ISnippetRead
  (locate [_ qn sc]
    (r/let-ok [csc (scope/canonical sc)]
      (if-let [f (resolver-fn)]
        (if-let [row (locate-row (r/rescue nil (f qn csc)))]
          (r/ok row)
          (r/err :carto/qn-unresolved {:qn qn :scope csc}))
        (unavailable :locate))))
  (namespace-snippets [_ ns-name sc]
    (r/let-ok [csc (scope/canonical sc)]
      (if-let [f (query-entries-fn)]
        (r/try-effect* :carto/granular-failed
          (let [scopes (scope/alias-set csc)
                rows   (f :tags ["carto" (str "ns:" ns-name)]
                          :project-ids (vec scopes)
                          :include-content? true
                          :limit 500)]
            (->> (or rows []) (keep snippet-row) vec)))
        (unavailable :namespace-snippets))))
  (form-content [_ entry-id]
    (if-let [f (get-entry-fn)]
      (r/try-effect* :carto/granular-failed
        (if-let [entry (f entry-id)]
          (snippet-row entry)
          {:entry-id entry-id :content nil :missing? true}))
      (unavailable :form-content)))

  repo/ISemanticRead
  (search-similar [_ concept-text k opts]
    (if-let [f (search-similar-fn)]
      (r/try-effect* :carto/granular-failed
        (let [scopes (some-> (:scope opts) scope/canonical scope/alias-set vec)
              raw    (apply f concept-text
                            (cond-> [:limit (or k 10)]
                              (seq scopes) (conj :project-ids scopes)))]
          ;; A store envelope that reports failure (e.g. :qdrant/no-embedder)
          ;; has no :results — normalize-semantic would flatten it to [] and
          ;; the caller would read a backend outage as 'no similar forms'.
          (if (and (map? raw) (false? (:success? raw)))
            (throw (ex-info "carto vector backend failed"
                            {:error (:error raw) :message (:message raw)}))
            (normalize-semantic raw))))
      (unavailable :search-similar)))
  (similar-to-form [this entry-id k]
    (r/let-ok [content (repo/form-content this entry-id)]
      (let [txt (:content content)]
        (if (and (string? txt) (seq txt))
          (repo/search-similar this txt k {})
          (r/err :carto/granular-failed
                 {:cap :similar-to-form :reason "no form content to embed"
                  :entry-id entry-id}))))))

(defn ->granular
  "Construct the granular snippet/semantic adapter (the SlotRepository
   `granular` injection). Backend-agnostic: resolves the live carto snippet
   resolver + vector facade lazily, degrading to :carto/granular-unavailable
   when they are absent."
  []
  (->KgSnippetSemanticAdapter))
