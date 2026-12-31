;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.multi.project
  "Project an op's decoded payload down to the paths the caller asked for. Pure.

   `:select` takes the SAME dot-path grammar `multi.ref` uses, so one notation
   addresses a payload whether you are feeding it to a later op or reporting it.

   Projection happens at REPORT time, never before dispatch: a `$ref` in a later
   op resolves against the FULL payload, so narrowing what is reported can never
   narrow what the batch can compute."
  (:require [clojure.string :as str]
            [hive-carto.cartography.handlers.multi.ref :as ref]
            [hive-carto.cartography.handlers.multi.op :as op]))

(defn- path-list
  "Normalize a :select value to a vector of path strings.

   A string is read through the same decoder chain `:ops` uses before being
   treated as a lone path: a transport that stringifies the param delivers the
   JSON text of the vector, and reading that as ONE path would silently select
   nothing while reporting the whole text as the missed path. A string that is
   not a collection literal stays exactly one path."
  [select]
  (letfn [(clean [xs] (vec (keep (fn [p] (cond (and (string? p) (seq p)) p
                                               (keyword? p) (name p)))
                                 xs)))]
    (cond
      (sequential? select) (clean select)
      (keyword? select)    [(name select)]
      (string? select)     (if (seq select)
                             (let [v (:ok (op/decode-ops-text select))]
                               (if (sequential? v) (clean v) [select]))
                             [])
      :else                [])))

(defn- split-star
  "Split `path` at its FIRST `*` segment -> [prefix rest], each a dot-path
   string (\"\" when empty), or nil when the path has no `*` segment."
  [path]
  (let [segs (str/split path #"\.")
        i    (.indexOf ^java.util.List segs "*")]
    (when-not (neg? i)
      [(str/join "." (subvec segs 0 i))
       (str/join "." (subvec segs (inc i)))])))

(defn expand-wildcard
  "Resolve `path` against `data`, where a `*` segment fans out over a
   sequential and collects the remainder of each element into a vector.
   An element the remainder misses is omitted; the whole path misses only when
   the prefix before a `*` misses or is not sequential. A path without `*` is
   exactly `ref/path-get`, which stays single-valued so `$ref` never fans out.
   -> value | `ref/miss`."
  [data path]
  (if-let [[prefix more] (split-star path)]
    (let [coll (ref/path-get data prefix)]
      (if (sequential? coll)
        (into [] (comp (map #(expand-wildcard % more))
                       (remove #(= ref/miss %)))
              coll)
        ref/miss))
    (ref/path-get data path)))

(defn select-paths
  "Project `payload` down to `paths`.

   -> {:result {path value}} keyed by the path STRING the caller wrote, plus
   `:missed [path ...]` naming every path that did not resolve. A path that
   misses is omitted rather than reported as nil, so an absent key and a
   present nil stay distinguishable. A `*` segment fans out over a sequential
   (`results.*.qn` -> every result's qn); see `expand-wildcard`."
  [payload paths]
  (reduce (fn [acc path]
            (let [v (expand-wildcard payload path)]
              (if (= ref/miss v)
                (update acc :missed (fnil conj []) path)
                (assoc-in acc [:result path] v))))
          {:result {}}
          paths))

(defn apply-select
  "Project one OpRow's `:result` when the row carries a `:select`.

   A row with no `:select`, or whose op failed, passes through untouched: a
   failure's payload is the diagnostic, and projecting it away would hide the
   reason. `:select` itself is always dropped from the row - it is an
   instruction, not a finding."
  [row]
  (let [paths (path-list (:select row))
        row   (dissoc row :select)]
    (if (or (empty? paths) (not (:ok? row)) (not (contains? row :result)))
      row
      (let [{:keys [result missed]} (select-paths (:result row) paths)]
        (cond-> (assoc row :result result :selected paths)
          (seq missed) (assoc :select-missed missed))))))
