;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.answer-compact
  "Pure shaping of search and read-form answers down to what an agent acts on.
   Fields derivable from other fields, ranking internals and unnamed edge ids
   are dropped; `:verbose` (search) and `:mode :full` (read-form) bypass it."
  (:require [clojure.string :as str]))

(def ^:private search-row-internal-keys
  "Row keys an agent never reads: ranking internals."
  [:sources :embedding-score])

(def ^:private search-envelope-internal-keys
  "Envelope keys that echo params or tally modes."
  [:limit :per-mode :modes-run])

(defn- round3
  [x]
  (if (number? x) (/ (Math/round (* 1000.0 (double x))) 1000.0) x))

(defn compact-search-row
  "`row` without :ns/:name when :qn carries them, :sources/:embedding-score,
   :visibility when public, and :scope when `single-scope?`. :score rounded
   to 3 places. Pure."
  [single-scope? row]
  (cond-> (apply dissoc row search-row-internal-keys)
    (:qn row)                                     (dissoc :ns :name)
    (= "public" (some-> (:visibility row) name))  (dissoc :visibility)
    single-scope?                                 (dissoc :scope)
    (number? (:score row))                        (update :score round3)))

(defn compact-search-rows
  "Every row through `compact-search-row`; single-scope when all rows share
   one `:scope`. Pure."
  [rows]
  (let [single? (<= (count (into #{} (map :scope) rows)) 1)]
    (mapv #(compact-search-row single? %) rows)))

(defn select-row-keys
  "Rows narrowed to the `select` keys (strings or keywords). A nil or empty
   `select` returns `rows` unchanged. Pure."
  [select rows]
  (if-let [ks (seq (keep #(when (or (string? %) (keyword? %)) (keyword (name %)))
                         (if (string? select) (str/split select #"[,\s]+") select)))]
    (mapv #(select-keys % ks) rows)
    rows))

(defn compact-search-envelope
  "Search answer without :limit, :per-mode and :modes-run; an empty :errors
   dropped; :scopes dropped when :roots names exactly those scopes; nil
   values dropped. Pure."
  [resp]
  (let [roots (:roots resp)]
    (into {}
          (remove (comp nil? val))
          (cond-> (apply dissoc resp search-envelope-internal-keys)
            (empty? (:errors resp)) (dissoc :errors)
            (and (map? roots) (seq (:scopes resp))
                 (= (set (:scopes resp)) (set (keys roots))))
            (dissoc :scopes)))))

(defn compact-read-form
  "Indexed read-form answer without :entry-id, the uninformed staleness
   prior (0.5), :docstring when :content holds the form text, and each
   non-empty :callers/:callees/:implements vector whose rows carry no :name
   (bare entry ids), replaced by its size under `:edge-counts`. Pure."
  [ans]
  (let [unnamed (filterv (fn [k]
                           (let [rows (get ans k)]
                             (and (sequential? rows) (seq rows) (not-any? :name rows))))
                         [:callers :callees :implements])
        counts  (into {} (map (fn [k] [k (count (get ans k))])) unnamed)]
    (cond-> (apply dissoc ans :entry-id unnamed)
      (seq counts)                          (assoc :edge-counts counts)
      (and (string? (:content ans))
           (not (str/blank? (:content ans)))) (dissoc :docstring)
      (= 0.5 (:staleness ans))              (dissoc :staleness))))
