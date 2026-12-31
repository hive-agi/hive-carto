;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.ns-edit-guard
  "ns-edit boundary checks and its locked write: params the command does not
   read are refused, a require of the edited file's own namespace is
   refused, and the read-modify-write runs holding the file's carto lock.

   Strata: `unknown-params`, `unknown-params-diagnostic` and
   `self-require-refusal` are pure; `locked-ns-edit!` is the boundary, with
   the edit itself injected."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.ns-form :as ns-form]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-dsl.result :refer [rescue]]
            [rewrite-clj.zip :as z]))

(def meta-params
  "Params every ns-edit op reads or the dispatcher stamps, beside the
   op-specific ones."
  #{:file :op :preview? :scope :scopes :scope-source :directory
    :timeout :timeout-ms :select})

(def suggestions
  "Unknown param -> the ns-edit param it most likely means."
  {:alias     :as
   :dry-run   :preview?
   :dry-run?  :preview?
   :namespace :ns
   :require   :ns
   :import    :class
   :sym       :symbol
   :new-alias :new-as})

(defn unknown-params
  "Keys of `params` in neither `op-params` nor `meta-params`, sorted. Pure."
  [op-params params]
  (let [known (into meta-params op-params)]
    (->> (keys params)
         (remove known)
         (sort-by str)
         vec)))
(defn unknown-params-diagnostic
  "Typed refusal naming `unknown` param keys for `op-kw`, each with its likely
   replacement; nil when `unknown` is empty. Pure. `accepted` is the selected
   operation's parameter set, including shared dispatcher parameters."
  ([op-kw unknown]
   (unknown-params-diagnostic op-kw unknown meta-params))
  ([op-kw unknown accepted]
   (when (seq unknown)
     {:error      (str "ns-edit " (name op-kw) " does not read "
                       (str/join ", "
                                 (map (fn [k]
                                        (if-let [s (get suggestions k)]
                                          (str (name k) " (did you mean `" (name s) "`)")
                                          (name k)))
                                      unknown))
                       ". Accepted parameters: "
                       (str/join ", " (map name (sort-by str accepted)))
                       ". Call: ns-edit :op " (name op-kw)
                       " :file <path>"
                       (when (contains? (set accepted) :ns) " :ns <namespace>")
                       ". Nothing was written.")
      :error-type :carto/ns-edit-unknown-params
      :op         op-kw
      :unknown    (mapv name unknown)})))

(defn self-require-refusal
  "{:error msg} when `request` would make the file require `file-ns`, its own
   namespace: the :ns of add-require / add-refer, or the :new-ns of
   rename-require. nil otherwise, and when `file-ns` is unknown. Pure."
  [{:keys [op ns new-ns]} file-ns]
  (let [target (case op
                 (:add-require :add-refer) ns
                 :rename-require           new-ns
                 nil)]
    (when (and file-ns target (= file-ns (str target)))
      {:error (str "ns-edit " (name op) " refused: " file-ns
                   " is the namespace of the file being edited, and a"
                   " namespace cannot require itself. Nothing was written.")})))

(defn- file-ns
  "Namespace `file` declares, or nil when it cannot be read (the edit then
   reports the read failure itself) or declares none."
  [file]
  (rescue nil
    (some-> (slurp file) ns-form/locate-ns-form z/down z/right z/sexpr str)))

(defn locked-ns-edit!
  "Apply `edit!` (request -> result map) to `request` while holding the carto
   lock of its :file, with writes routed through the guarded filesystem.
   The self-require check reads the file under the same lock. A lock timeout
   answers {:error msg}, the shape `edit!` returns for a failure."
  [edit! {:keys [file] :as request}]
  (try
    (fg/with-file-locks [file]
      (or (self-require-refusal request (file-ns file))
          (fg/with-guarded-writes (fg/new-journal)
            (edit! request))))
    (catch clojure.lang.ExceptionInfo e
      (if (fg/locked-error? e) {:error (ex-message e)} (throw e)))))
