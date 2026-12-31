(ns hive-carto.cartography.formulas.emit.template
  (:require [clojure.string :as str]
            [hive-carto.cartography.formulas.schema :as fsch]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(declare var-token-re subst-vars)

(def var-token-re
  #"\?[a-zA-Z][a-zA-Z0-9_-]*")

(defn subst-vars
  "Substitute ?var tokens in `template` from `names` (longest-match-first via
   maximal-munch regex). A token containing '_' resolves its kebab twin and
   re-underscores the value. r/ok string | r/err :formula/unbound-var."
  [template names]
  (let [lookup (fn [token]
                 (let [raw (subs token 1)
                       underscore? (str/includes? raw "_")
                       k (keyword (if underscore? (str/replace raw "_" "-") raw))]
                   (when (contains? names k)
                     (let [v (str (get names k))]
                       (if underscore? (str/replace v "-" "_") v)))))
        tokens (distinct (re-seq var-token-re template))
        missing (first (remove lookup tokens))]
    (if missing
      (r/err :formula/unbound-var {:var missing :template template})
      (r/ok (str/replace template var-token-re lookup)))))

(m/=> subst-vars [:=> [:cat :string :map] fsch/result-of])
