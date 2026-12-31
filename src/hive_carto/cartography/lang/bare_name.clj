;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.lang.bare-name
  "Pure: resolve a bare declaration name (`name`, `Container::name` or
   `Container.name`) against the declarations a tier parsed from one file.

   A tier may carry a declaration's position and container as plain keys or as
   metadata on the declaration's form-data; both are read. A hit without a
   positive integer line is refused, never handed on as a positional target."
  (:require [clojure.string :as str]
            [malli.core :as m]))

(defn decl-line
  "The 1-based start line of declaration `d`, or nil when the tier gave none."
  [d]
  (let [l (or (:line d) (:line (meta d)))]
    (when (and (integer? l) (pos? l)) l)))

(m/=> decl-line [:=> [:cat :any] [:maybe pos-int?]])

(defn decl-container
  "The container (type, impl, receiver) of declaration `d`, or nil."
  [d]
  (or (:container d) (:container (meta d))))

(m/=> decl-container [:=> [:cat :any] :any])

(defn split-member
  "`[container name]` for `Container::name` or `Container.name`, else nil."
  [qn]
  (some (fn [sep]
          (when-let [i (str/last-index-of qn sep)]
            (let [c (subs qn 0 i)
                  n (subs qn (+ i (count sep)))]
              (when (and (seq c) (seq n)
                         (not (str/includes? n ":"))
                         (not (str/includes? n ".")))
                [c n]))))
        ["::" "."]))

(m/=> split-member [:=> [:cat :string] [:maybe [:tuple :string :string]]])

(defn- label [d]
  (str (when (seq (decl-container d)) (str (decl-container d) "::"))
       (:name d) " (line " (or (decl-line d) "?") ")"))

(def Resolution
  "One positioned hit, or a refusal naming why."
  [:or
   [:map [:line pos-int?]]
   [:map [:error :string]
    [:reason [:enum :no-such-declaration :ambiguous-name :unpositioned-declaration]]]])

(defn resolve-bare-name
  "Pure: the start line of the one declaration in `decls` that bare `qn`
   names, or a refusal. `path` only labels the messages."
  [decls qn path]
  (let [[c n] (split-member qn)
        hits  (or (seq (filter #(= qn (:name %)) decls))
                  (when n (filter #(and (= n (:name %)) (= c (decl-container %))) decls)))]
    (case (count hits)
      0 {:error  (str "no declaration named `" qn "` in " path)
         :reason :no-such-declaration}
      1 (if-let [line (decl-line (first hits))]
          {:line line}
          {:error  (str "`" qn "` names a declaration in " path " but its tier"
                        " reported no position for it. Pass :target-line")
           :reason :unpositioned-declaration})
      {:error  (str "`" qn "` names " (count hits) " declarations in " path ": "
                    (str/join ", " (map label hits))
                    ". Qualify it as Container::name, or pass :target-line")
       :reason :ambiguous-name})))

(m/=> resolve-bare-name [:=> [:cat [:sequential :any] :string :string] Resolution])
