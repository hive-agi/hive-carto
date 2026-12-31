;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.speculate
  "MCP handler for U2.1 Speculative Branch Execution.

   Surfaces `hive-carto.carto-editing.speculate/speculate!` under the
   codebase-map command `speculate-branches`. Translates wire-shaped
   branch specs (vec of op-spec maps, identical to refactor-tx) into
   CartoPatch ADT values, runs the engine, renders a JSON-friendly
   evaluation report.

   Wire shape:
     {:branches [{:id   str
                  :label str?              ;; optional, human-readable
                  :ops  [op-spec ...]}     ;; same vocabulary as refactor-tx
                 ...]
      :probes        [kw ...]              ;; optional probe ids
      :weights       {kw num ...}          ;; optional weights
      :allow-failures? bool?
      :scope         str?
      :apply?        bool?                 ;; if true + winner exists, commit
      :preview?      bool?                 ;; alias for :apply? false}

   Response shape:
     {:command         \"speculate-branches\"
      :branches-evaluated N
      :probes          [kw ...]
      :evaluations     [{:branch-id :label :total-score :ok? :disqualified?
                         :ops-applied :ops-total :apply-ok?
                         :probes {pid {:score :ok? :detail}}
                         :files-affected [path ...]
                         :rollback-ok? bool}]
      :winner-id       str-or-nil
      :winner-label    str-or-nil
      :applied?        bool
      :apply-result    {...}                 ;; only when :applied? true
      :preview?        bool}"
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.common
             :refer [text-result error-result]]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.speculate :as spec]))

;; =============================================================================
;; Op-spec coercion — copy of the small subset we need from refactor-tx,
;; pulled in directly to avoid coupling handler-to-handler. Keep in sync
;; with `handlers.refactor-tx/spec->patch` if new patch variants land.
;; =============================================================================

(defn- coerce-op-kw [v]
  (cond
    (keyword? v) v
    (string? v)  (keyword (str/replace v #"^:" ""))
    :else        nil))

(defn- spec->patch
  "Convert one normalized op-spec map into a CartoPatch ADT value, or
   {:err msg} on validation failure. Mirrors handlers.refactor-tx but
   embeds branch-id in error messages instead of op-index alone."
  [{:keys [op] :as s} branch-id idx]
  (let [op* (coerce-op-kw op)
        anchor (str "branch '" branch-id "', op #" idx)]
    (case op*
      (:write-form :replace-form)
      (cond
        (str/blank? (:qn s))
        {:err (str anchor ": :qn required for :replace-form/:write-form")}

        (str/blank? (:new-body s))
        {:err (str anchor ": :new-body required for :replace-form/:write-form")}

        :else
        (patch/carto-patch :patch/replace-form
                           (cond-> {:qn (:qn s) :new-body (:new-body s)}
                             (:file s) (assoc :file (:file s)))))

      :insert-form
      (let [body (or (:body s) (:new-body s))]
        (cond
          (str/blank? (:file s))
          {:err (str anchor ": :file required for :insert-form")}

          (str/blank? body)
          {:err (str anchor ": :body/:new-body required for :insert-form")}

          :else
          (patch/carto-patch :patch/insert-form
                             {:file (:file s) :body body :after (:after s)})))

      :delete-form
      (cond
        (str/blank? (:qn s))
        {:err (str anchor ": :qn required for :delete-form")}

        :else
        (patch/carto-patch :patch/delete-form
                           (cond-> {:qn (:qn s)}
                             (:file s) (assoc :file (:file s)))))

      :create-file
      (let [content (or (:ns-form s) (:content s))]
        (cond
          (str/blank? (:file s))
          {:err (str anchor ": :file required for :create-file")}

          (str/blank? content)
          {:err (str anchor ": :ns-form/:content required for :create-file")}

          :else
          (patch/carto-patch :patch/create-file
                             {:file (:file s) :ns-form content})))

      :add-require
      (cond
        (str/blank? (:file s))
        {:err (str anchor ": :file required for :add-require")}

        (str/blank? (:ns s))
        {:err (str anchor ": :ns required for :add-require")}

        :else
        (patch/carto-patch :patch/add-require
                           (cond-> {:file (:file s) :ns (:ns s)}
                             (:as s) (assoc :as (:as s)))))

      :remove-require
      (cond
        (str/blank? (:file s))
        {:err (str anchor ": :file required for :remove-require")}

        (str/blank? (:ns s))
        {:err (str anchor ": :ns required for :remove-require")}

        :else
        (patch/carto-patch :patch/remove-require
                           {:file (:file s) :ns (:ns s)}))

      :alias-def
      (cond
        (str/blank? (:file s))     {:err (str anchor ": :file required for :alias-def")}
        (str/blank? (:name s))     {:err (str anchor ": :name required for :alias-def")}
        (str/blank? (:target-qn s)) {:err (str anchor ": :target-qn required for :alias-def")}
        :else
        (patch/carto-patch :patch/alias-def
                           {:file          (:file s)
                            :name          (:name s)
                            :target-qn     (:target-qn s)
                            :visibility    (or (:visibility s) :private)
                            :anchor-before (:anchor-before s)}))

      :insert-declare
      (let [names (:names s)]
        (cond
          (str/blank? (:file s))
          {:err (str anchor ": :file required for :insert-declare")}

          (or (nil? names) (not (sequential? names)) (empty? names))
          {:err (str anchor ": :names required for :insert-declare "
                     "(non-empty seq of strings)")}

          :else
          (patch/carto-patch :patch/insert-declare
                             {:file      (:file s)
                              :names     (vec names)
                              :after-ns? (if (contains? s :after-ns?)
                                           (boolean (:after-ns? s))
                                           true)})))

      {:err (str anchor ": unknown :op '" (pr-str (:op s))
                 "' — valid: :write-form, :insert-form, :delete-form, "
                 ":create-file, :add-require, :remove-require, "
                 ":alias-def, :insert-declare")})))

(defn- ops->patch
  "Build a CartoPatch from a vec of op-spec maps. Returns
   {:ok composite-patch} or {:err msg}."
  [ops branch-id]
  (cond
    (or (nil? ops) (not (sequential? ops)))
    {:err (str "branch '" branch-id "': :ops must be a non-empty vec of op-spec maps")}

    (empty? ops)
    {:err (str "branch '" branch-id "': :ops is empty")}

    (not-every? map? ops)
    {:err (str "branch '" branch-id "': every entry in :ops must be a map")}

    :else
    (loop [remaining ops idx 0 acc []]
      (if (empty? remaining)
        {:ok (apply patch/concat-patch acc)}
        (let [res (spec->patch (first remaining) branch-id idx)]
          (if (:err res)
            res
            (recur (rest remaining) (inc idx) (conj acc res))))))))

(defn- coerce-branches
  "Translate wire branches into engine-shaped {:id :patch :label} maps.
   Returns {:ok [...]} or {:err msg}."
  [branches]
  (cond
    (nil? branches)
    {:err "branches required (non-empty vec of {:id :ops [:label]} maps); pass :branches, one map per alternative, each :ops a refactor-tx op vector"}

    (not (sequential? branches))
    {:err (str "branches must be sequential; got " (type branches))}

    (empty? branches)
    {:err "branches is empty"}

    :else
    (loop [remaining branches acc []]
      (if (empty? remaining)
        {:ok acc}
        (let [b (first remaining)]
          (cond
            (not (map? b))
            {:err (str "branch entry must be a map; got " (type b))}

            (or (not (string? (:id b))) (str/blank? (:id b)))
            {:err "branch :id required (non-blank string)"}

            :else
            (let [r (ops->patch (:ops b) (:id b))]
              (if (:err r)
                r
                (recur (rest remaining)
                       (conj acc (cond-> {:id (:id b) :patch (:ok r)}
                                   (:label b) (assoc :label (:label b))))))))) ))))

(defn- coerce-probe-list [v]
  (cond
    (nil? v)         nil
    (sequential? v)  (mapv #(if (keyword? %) %
                                (keyword (str/replace (str %) #"^:" "")))
                           v)
    :else            nil))

(defn- coerce-weights
  "Accept {kw num} or {string num} from JSON. Returns kw-keyed map."
  [w]
  (cond
    (nil? w) nil
    (map? w) (into {}
                   (map (fn [[k v]]
                          [(if (keyword? k) k
                               (keyword (str/replace (str k) #"^:" "")))
                           (cond
                             (number? v) (double v)
                             (string? v) (Double/parseDouble v)
                             :else        1.0)]))
                   w)
    :else nil))

;; =============================================================================
;; Output rendering
;; =============================================================================

(defn- render-probe-result
  "Make a probe result JSON-friendly: stringify ex-data / ADT structures
   under :detail so the wire payload survives clojure.data.json."
  [{:keys [score ok? detail]}]
  (cond-> {:score (double (or score 0.0))
           :ok?   (boolean ok?)}
    (some? detail)
    (assoc :detail (cond
                     (string? detail) detail
                     (keyword? detail) (str detail)
                     (number? detail) detail
                     (boolean? detail) detail
                     (map? detail) (pr-str detail)
                     (coll? detail) (pr-str detail)
                     :else (pr-str detail)))))

(defn- render-evaluation
  [e]
  {:branch-id      (:branch-id e)
   :label          (:label e)
   :total-score    (:total-score e)
   :ok?            (:ok? e)
   :disqualified?  (:disqualified? e)
   :apply-ok?      (:apply-ok? e)
   :ops-applied    (:ops-applied e)
   :ops-total      (:ops-total e)
   :files-affected (:files-affected e)
   :rollback-ok?   (:rollback-ok? e)
   :probes         (into {}
                         (map (fn [[k v]] [k (render-probe-result v)]))
                         (:probes e))})

(defn- render-result
  [{:keys [evaluations winner-id winner applied? apply-result probes]} preview?]
  (cond-> {:command            "speculate-branches"
           :branches-evaluated (count evaluations)
           :probes             (vec probes)
           :evaluations        (mapv render-evaluation evaluations)
           :winner-id          winner-id
           :winner-label       (:label winner)
           :applied?           (boolean applied?)
           :preview?           (boolean preview?)}
    apply-result
    (assoc :apply-result
           (if (r/ok? apply-result)
             {:ok?  true
              :data (let [d (:ok apply-result)]
                      (cond-> {}
                        (:ops-executed d)  (assoc :ops-executed (:ops-executed d))
                        (:files-changed d) (assoc :files-changed (:files-changed d))
                        (:verified? d)     (assoc :verified? (:verified? d))))}
             {:ok?    false
              :error  (:error apply-result)
              :detail (pr-str (dissoc apply-result :error))}))))

;; =============================================================================
;; Public handler
;; =============================================================================

(defn handle-speculate-branches
  "Run speculative evaluation across N candidate branches."
  [{:keys [branches probes weights allow-failures? allow_failures
           scope apply? apply_ preview? preview_
           samples-by-qn samples_by_qn epsilon skip-qns skip_qns
           return-shape return_shape
           return-shape-before return_shape_before
           return-shape-after return_shape_after]}]
  (let [apply?-eff   (or apply? apply_)
        preview?-eff (or preview? preview_)
        commit?      (and apply?-eff (not preview?-eff))
        pid          (config/resolve-scope-or-pwd scope)
        coerced      (coerce-branches branches)]
    (cond
      (:err coerced)
      (error-result (:err coerced))

      :else
      (let [bs       (:ok coerced)
            opts     {:scope          pid
                      :probes         (coerce-probe-list probes)
                      :weights        (coerce-weights weights)
                      :allow-failures? (boolean (or allow-failures?
                                                    allow_failures))
                      :select          :all
                      :apply?          commit?
                      :samples-by-qn   (or samples-by-qn samples_by_qn)
                      :epsilon         epsilon
                      :skip-qns        (or skip-qns skip_qns)
                      :return-shape    (or return-shape return_shape)
                      :return-shape-before (or return-shape-before
                                               return_shape_before)
                      :return-shape-after  (or return-shape-after
                                               return_shape_after)}
            _        (log/info "speculate-branches:" (count bs)
                               "branch(es), commit?=" commit?)
            run-r    (r/try-effect* :speculate-failed
                       (spec/speculate! bs opts))]
        (cond
          (r/err? run-r)
          (error-result (str "speculate-branches threw: "
                             (pr-str (dissoc run-r :error))))

          (and (r/ok? run-r) (r/err? (:ok run-r)))
          (error-result (str "speculate-branches: "
                             (pr-str (:ok run-r))))

          :else
          (let [data (:ok (:ok run-r))]
            (text-result (render-result data (not commit?)))))))))
