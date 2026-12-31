;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.param-alias
  "Per-command param aliases: a spelling a caller reasonably sends, folded
   onto the canonical key the command's handler reads.

   Pure. An alias is folded only when the canonical key is absent; when both
   are present the params are returned unchanged, so the handler's own
   validation sees (and can refuse) the contradiction instead of this layer
   picking a winner silently."
  (:require [clojure.string :as str]))

(defn qmark-alias-stem
  "Pure: the stem of a key name spelled as a JSON-safe `?` alias, else nil.
   `preview_` and `preview_?` both name `preview`; a bare `_` or `_?` names
   nothing."
  [n]
  (some (fn [suffix]
          (when (and (str/ends-with? n suffix) (> (count n) (count suffix)))
            (subs n 0 (- (count n) (count suffix)))))
        ["_?" "_"]))

(def command-aliases
  "Canonical command -> {alias-key canonical-key}. Keys are in the spelling
   `handlers.common/normalize-params` produces (`file_path` -> `:file-path`).

   ensure-require reads only `:as`; an `:alias` it received was dropped
   silently, so the require was written with no `:as` while the call reported
   success."
  {"raw-splice"     {:file-path :file
                     :text      :new-text
                     ;; raw-splice reads :apply? / :preview?; the bare
                     ;; spellings arrived as unread keys and an intended
                     ;; write came back as a silent preview.
                     :apply     :apply?
                     :preview   :preview?}
   ;; find-replace hands only :apply? / :preview? on to raw-splice, so the
   ;; bare spellings were dropped before raw-splice's own fold could see
   ;; them. Measured 2026-11-11: a kimi ling sent "apply": true on every
   ;; find-replace call (brief said `apply? true`), got a preview each time,
   ;; and lost 6 turns.
   "find-replace"   {:apply   :apply?
                     :preview :preview?}
   ;; carto_definition reads :qn; :symbol / :query / :name carried the
   ;; qualified name in most of its failed first calls (corpus-20261119b).
   "carto_definition" {:symbol :qn
                       :query  :qn
                       :name   :qn}
   "ns-edit"        {:alias :as}
   "ensure-require" {:alias :as}})

(defn fold-command-aliases
  "params with each of `command`'s aliases renamed onto its canonical key.
   Total: an unknown command, a non-map, or an alias whose canonical key is
   already set leaves the params untouched."
  [command params]
  (if-not (map? params)
    params
    (reduce-kv
     (fn [acc alias-key canonical-key]
       (if (and (contains? acc alias-key) (not (contains? acc canonical-key)))
         (-> acc
             (assoc canonical-key (get acc alias-key))
             (dissoc alias-key))
         acc))
     params
     (get command-aliases command {}))))

(def name-keys
  "Canonical command -> the keys that each name its one target form. Two of
   them holding different non-blank values ask for two forms at once."
  {"carto_definition" [:qn :function :symbol :query :name]})

(defn name-conflict
  "Error text when two of `command`'s `name-keys` in `params` hold different
   non-blank values, else nil. Pure."
  [command params]
  (when-let [ks (get name-keys command)]
    (let [given (into []
                      (keep (fn [k]
                              (let [v (get params k)]
                                (when (and (string? v) (not (str/blank? v)))
                                  [k (str/trim v)]))))
                      ks)]
      (when (< 1 (count (distinct (map second given))))
        (str command " was given different names: "
             (str/join ", " (map (fn [[k v]] (str (name k) "=" (pr-str v))) given))
             ". Pass ONE `qn`. Nothing was resolved.")))))
