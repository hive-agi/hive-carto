;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.write-form-params
  "write-form's required params, checked once at the boundary.

   The handler used to discover them one at a time: `name` was refused
   asking for `qn`, then `content` was refused asking for `new-body`, three
   calls to replace one form (tool an earlier bug report). Now
   `content` (the param create-file reads) is an alias of `new-body`, and a
   call missing several required params is refused once, naming all of them.

   Pure."
  (:require [clojure.string :as str]))

(defn- blank? [v] (or (nil? v) (and (string? v) (str/blank? v))))

(defn normalize
  "`params` with `:content` folded onto `:new-body` when no new-body was
   given. An explicit new-body wins; the alias key is dropped either way."
  [params]
  (let [content (:content params)]
    (cond-> (dissoc params :content)
      (and (blank? (:new-body params)) (not (blank? content)))
      (assoc :new-body content))))

(defn- target-given?
  "True when `params` address a form: a qn (or its :function alias), a
   structural :address, or a file + target-line for a nameless top-level
   form."
  [params]
  (or (not (blank? (:qn params)))
      (not (blank? (:function params)))
      (not (blank? (:address params)))
      (and (not (blank? (:file params))) (some? (:target-line params)))))

(def ^:private hints
  "Params callers pass meaning one write-form reads."
  {:name   :qn
   :symbol :qn
   :body   :new-body
   :form   :new-body
   :source :new-body})

(defn refusal
  "nil when `params` (already `normalize`d) carry every param write-form
   requires; otherwise one message naming EVERY missing param, with a
   `did you mean` for each misspelled key it recognises."
  [params]
  (let [missing (cond-> []
                  (not (target-given? params))
                  (conj (str "'qn' (a qualified name like ns/fn-name; or :file +"
                             " :target-line for a nameless top-level form)"))

                  (blank? (:new-body params))
                  (conj "'new-body' (the replacement form source; alias 'content')"))
        hinted  (keep (fn [[k v]]
                        (when (and (contains? params k) (not (blank? (get params k))))
                          (str "'" (name k) "' is not a write-form param (did you mean '"
                               (name v) "'?)")))
                      hints)]
    (when (seq missing)
      (str "write-form is missing " (str/join " and " missing) "."
           (when (seq hinted) (str " " (str/join " " hinted) "."))
           " Nothing was written; pass the missing param and call again."))))
