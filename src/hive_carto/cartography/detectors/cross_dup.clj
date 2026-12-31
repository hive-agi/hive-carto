;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.cross-dup
  "Cross-scope structural-duplicate detector: defns whose struct-dup shape
   hash occurs in two or more scopes (repositories).

   Collect  - per scope, struct-dup's clustering entries (`scope-entries`),
              each scope isolated: a scope that throws or defines nothing is
              recorded as a failure and the others still run.
   Promote  - `scope-rows` tags each entry with its scope, shape hash and the
              node count of its shape.
   Pipeline - `join-by-shape` groups the rows by hash and keeps groups that
              span `:min-repos` scopes with a mean body of `:min-lines`
              lines and a shape of `:min-nodes` nodes, test sources excluded
              unless `:include-tests`; ranked by score = repositories x
              copies x mean lines.
   Boundary - `clusters->results` answers one detector row per cluster,
              anchored on its member whose file lies under the root of
              `:scope`; when no cluster survives and a scope failed it answers
              one row that carries the failures.

   Params: :scopes (vector of scopes, required), :min-repos (default 2),
   :min-lines (default 3), :min-nodes (default 15, 0 keeps every shape),
   :include-tests (default false), :scope (the scope rows are anchored in;
   `carto_detect` keeps only rows whose file lies under its root, so a
   directory holding every scope answers every cluster).

   Row: {:qn :file :line :reason :confidence :score :repos :copies :lines
         :nodes :shape-hash :members [{:scope :qn :file :line :lines}]
         :scope-failures [{:scope :reason ...}]}"
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.patch-scope :as patch-scope]
            [hive-carto.cartography.detectors.core :as core]
            [hive-carto.cartography.detectors.struct-dup :as sd]
            [hive-dsl.result :as r]))

;; =============================================================================
;; Promote and pipeline - pure
;; =============================================================================

(defn scope-rows
  "Rows `{:scope :qn :file :line :lines :nodes :hash}` for `entries`
   (struct-dup `source->entry` maps) of `scope`; `:nodes` is the node count of
   the entry's shape. Entries without a form are dropped."
  [scope entries]
  (into []
        (keep (fn [{:keys [form] :as e}]
                (when (and form (:qn e))
                  (let [shape (sd/shape-of form)]
                    (-> (select-keys e [:qn :file :line :lines])
                        (assoc :scope scope
                               :hash  (hash shape)
                               :nodes (count (tree-seq coll? seq shape))))))))
        entries))

(defn- test-row?
  "True when the row's file is test source."
  [{:keys [file]}]
  (or (core/test-source? file)
      (and (string? file) (str/starts-with? file "test/"))))

(defn- mean-lines
  "Mean of the rows' `:lines`, rounded to a long. 0 when none is known."
  [rows]
  (let [ls (keep :lines rows)]
    (if (seq ls)
      (Math/round (double (/ (reduce + ls) (count ls))))
      0)))

(defn- group->cluster
  "Cluster map for the rows of one shape hash `h`."
  [h rows]
  (let [repos  (count (into #{} (map :scope) rows))
        copies (count rows)
        lines  (mean-lines rows)]
    {:hash    h
     :repos   repos
     :copies  copies
     :lines   lines
     :nodes   (or (some :nodes rows) 0)
     :score   (* repos copies lines)
     :members (mapv #(select-keys % [:scope :qn :file :line :lines]) rows)}))

(defn join-by-shape
  "Clusters of `rows` (from `scope-rows`) sharing a shape hash across scopes,
   highest score first (ties by hash). Options: :min-repos (default 2),
   :min-lines (default 3, compared with the mean body lines), :min-nodes
   (default 15, compared with the node count of the shape; 0 keeps every
   shape), :include-tests (default false)."
  [rows {:keys [min-repos min-lines min-nodes include-tests]
         :or   {min-repos 2 min-lines 3 min-nodes 15 include-tests false}}]
  (->> rows
       (remove #(and (not include-tests) (test-row? %)))
       (group-by :hash)
       (map (fn [[h rs]] (group->cluster h rs)))
       (filter #(and (>= (:repos %) min-repos)
                     (>= (:lines %) min-lines)
                     (>= (:nodes %) min-nodes)))
       (sort-by (juxt (comp - :score) :hash))
       vec))

;; =============================================================================
;; Collect - per-scope isolation around an injected collector
;; =============================================================================

(defn- collect-scope
  "`[rows failure]` for one scope: `collect` (scope -> entries) is called once;
   a throw or an empty answer becomes a failure map instead of rows."
  [collect scope]
  (try
    (let [entries (collect scope)]
      (if (seq entries)
        [(scope-rows scope entries) nil]
        [[] {:scope scope :reason :no-defns}]))
    (catch Exception e
      [[] {:scope scope :reason :collect-failed :error (ex-message e)}])))

(defn- normalize-scopes
  "Distinct non-blank scope strings from a vector, or a comma-separated string."
  [scopes]
  (let [xs (if (string? scopes) (str/split scopes #",") scopes)]
    (into [] (comp (filter string?) (map str/trim) (remove str/blank?) (distinct)) xs)))

(defn cross-dup
  "`{:clusters [...] :failures [...] :files [...]}` for `opts` (see ns
   docstring), entries of each scope read through `collect` (scope -> struct-dup
   entries). A failing scope is reported under :failures, in :scopes order;
   never throws. `:files` lists the file of every collected row."
  [{:keys [scopes] :as opts} collect]
  (let [per-scope (mapv #(collect-scope collect %) (normalize-scopes scopes))
        rows      (into [] (mapcat first) per-scope)]
    {:clusters (join-by-shape rows opts)
     :failures (into [] (keep second) per-scope)
     :files    (into [] (keep :file) rows)}))

;; =============================================================================
;; Boundary - detector rows
;; =============================================================================

(defn- confidence
  "Confidence for a cluster spanning `repos` scopes."
  [repos]
  (cond (>= repos 4) 0.85
        (= repos 3)  0.7
        :else        0.55))

(defn- reason
  "Human-readable :reason for a cluster."
  [{:keys [repos copies lines members]}]
  (let [qns   (distinct (map :qn members))
        shown (take 5 qns)
        more  (- (count qns) (count shown))]
    (str "Same shape in " repos " repositories (" copies " copies, "
         lines " lines): " (str/join ", " shown)
         (when (pos? more) (str ", +" more " more")))))

(defn- trim-root
  "`root` without trailing slashes, nil unless it is an absolute path."
  [root]
  (when (and (string? root) (str/starts-with? root "/"))
    (let [t (str/replace root #"/+$" "")]
      (if (str/blank? t) "/" t))))

(defn- under-root?
  "True when `file` lies beneath directory `root`."
  [root file]
  (and (string? file)
       (str/starts-with? file (if (= "/" root) "/" (str root "/")))))

(defn- anchor-member
  "The member a row is anchored on: the first whose file lies under `root`,
   else the first whose :scope equals `scope`, else the first member."
  [root scope members]
  (or (when root (some #(when (under-root? root (:file %)) %) members))
      (some #(when (= scope (:scope %)) %) members)
      (first members)))

(defn- failure-row
  "The row that carries `failures` when no cluster survived, anchored on the
   first collected file under `root` (any collected file when `root` is nil)."
  [failures root files]
  {:qn             "cross-dup/scope-failures"
   :file           (if root
                     (first (filter #(under-root? root %) files))
                     (first files))
   :line           1
   :reason         (str "No cross-scope duplicate; scopes not collected: "
                        (str/join ", " (map #(str (:scope %) " (" (name (:reason %)) ")") failures)))
   :confidence     0.0
   :score          0
   :repos          0
   :copies         0
   :lines          0
   :nodes          0
   :members        []
   :scope-failures failures})

(defn clusters->results
  "Detector rows for `clusters`, each anchored on its first member whose file
   lies under the root of `:scope` (`:scope-root`, else `:scope` itself when it
   is an absolute path), else on its first member whose :scope equals `:scope`,
   else on its first member. With no cluster and some `failures`, one row
   carries the failures, anchored in `:files`."
  ([clusters opts] (clusters->results clusters opts []))
  ([clusters {:keys [scope scope-root files]} failures]
   (let [root (trim-root (or scope-root scope))
         rows (mapv (fn [{:keys [members] :as c}]
                      (let [anchor (anchor-member root scope members)]
                        (cond-> {:qn         (:qn anchor)
                                 :file       (:file anchor)
                                 :line       (:line anchor)
                                 :reason     (reason c)
                                 :confidence (confidence (:repos c))
                                 :score      (:score c)
                                 :repos      (:repos c)
                                 :copies     (:copies c)
                                 :lines      (:lines c)
                                 :nodes      (:nodes c)
                                 :shape-hash (:hash c)
                                 :members    members}
                          (seq failures) (assoc :scope-failures failures))))
                    clusters)]
     (if (and (empty? rows) (seq failures))
       [(failure-row failures root files)]
       rows))))

;; =============================================================================
;; run-fn
;; =============================================================================

(defn- coerce-long
  "`x` (a long or a numeric string) when it is at least `lo`, else `default`."
  [x lo default]
  (let [n (cond (integer? x) x
                (string? x)  (parse-long (str/trim x)))]
    (if (and n (>= n lo)) n default)))

(defn params->opts
  "Join options for detector `params`: :scopes as given, :min-repos (default 2,
   at least 1), :min-lines (default 3, at least 1), :min-nodes (default 15, at
   least 0) and :include-tests (default false). Pure."
  [{:keys [scopes min-repos min-lines min-nodes include-tests]}]
  {:scopes        scopes
   :min-repos     (coerce-long min-repos 1 2)
   :min-lines     (coerce-long min-lines 1 3)
   :min-nodes     (coerce-long min-nodes 0 15)
   :include-tests (contains? #{true "true"} include-tests)})

(defn- scope-root
  "Directory `scope` names on this host: the scope itself when it is an
   absolute path, else the project root it resolves to; nil when unresolved."
  [scope]
  (or (trim-root scope)
      (when (string? scope)
        (let [root (patch-scope/scope->canonical-root scope)]
          (when (r/ok? root)
            (.getPath ^java.io.File (:ok root)))))))

(defn run-fn
  "Detector entry-point: reads each of :scopes through the carto index and
   answers ranked cross-scope clusters as detector rows. [] without :scopes."
  [{:keys [scope scopes min-repos min-lines min-nodes include-tests]}]
  (if (empty? (normalize-scopes scopes))
    []
    (let [opts (params->opts {:scopes scopes :min-repos min-repos :min-lines min-lines
                              :min-nodes min-nodes :include-tests include-tests})
          {:keys [clusters failures files]} (cross-dup opts sd/scope-entries)]
      (clusters->results clusters
                         {:scope scope :scope-root (r/rescue nil (scope-root scope)) :files files}
                         failures))))

;; =============================================================================
;; Registration
;; =============================================================================

(core/register!
 :cross-dup
 {:name        "cross-dup"
  :description (str "Defns whose struct-dup shape hash occurs in two or more "
                    "of :scopes (repositories). One row per shape, ranked by "
                    "score = repositories x copies x mean lines; members carry "
                    "scope, qn, file, line and lines. Params :scopes, "
                    ":min-repos (2), :min-lines (3), :min-nodes (15), "
                    ":include-tests (false). "
                    "A scope that fails is reported under :scope-failures.")
  :run-fn      #'run-fn
  :rank-by     :score
  :footprint   {:ns-pattern-honored? false
                :form-types          #{"defn" "defn-"}
                :relations           #{}
                :params-keys         #{:scope :scopes :min-repos :min-lines
                                       :min-nodes :include-tests}}})
