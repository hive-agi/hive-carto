;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.kernel.target
  "First-class edit targets for Carto operations.

   Target values keep user intent as data until the final interpreter seam.
   Legacy qn/file fields still work, but new edit paths can carry richer
   identity: file position, entry id, dispatch value, or ns form."
  (:require [clojure.string :as str]
            [hive-dsl.adt :refer [defadt adt-case]]
            [hive-shape.parse.anchor :as anchor]
            [malli.core :as m]))

(defadt CodeTarget
  "Closed target variants for structural Carto edits."
  [:target/qn            {:qn string?}]
  [:target/file-position {:file string? :line int? :col int? :qn any?}]
  [:target/form-id       {:entry-id string? :qn any? :file any? :line any? :col any?}]
  [:target/dispatch      {:qn string? :dispatch any?}]
  [:target/ns-form       {:file string? :ns any?}])

(declare code-target)

(def target-variants
  #{:target/qn :target/file-position :target/form-id :target/dispatch :target/ns-form})

(defn code-target?
  [x]
  (and (map? x) (contains? target-variants (:adt/variant x))))

(defn qn->name
  "Local form name of a qn: the namespace dropped, the `::dispatch` KEPT.

   `ns/fn` -> `fn`, `ns/fn::dispatch` -> `fn::dispatch` — the spelling carto
   tags a defmethod's name with. Projected through the hive-shape anchor
   grammar, which owns the `::` suffix and so survives a dispatch value that
   itself contains a slash (`ns/fn::cmd/create` -> `fn::cmd/create`, where a
   last-slash split would return the dispatch fragment `create`)."
  [qn]
  (when (string? qn)
    (or (some-> (anchor/parse-anchor qn)
                anchor/unqualified-anchor
                anchor/anchor->string)
        qn)))

(defn dispatch-qn
  [qn dispatch]
  (cond
    (str/blank? qn) nil
    (nil? dispatch) qn
    (str/includes? qn "::") qn
    :else (str qn "::" dispatch)))

(defprotocol ITargetProjection
  (target-qn [this])
  (target-full-qn [this])
  (target-form-name [this])
  (target-file [this])
  (target-line [this])
  (target-col [this])
  (target-entry-id [this])
  (target-dispatch [this])
  (target->legacy-map [this]))

(defn- embedded-target
  [m]
  (when (map? m)
    (:target m)))

(extend-protocol ITargetProjection
  nil
  (target-qn [_] nil)
  (target-full-qn [_] nil)
  (target-form-name [_] nil)
  (target-file [_] nil)
  (target-line [_] nil)
  (target-col [_] nil)
  (target-entry-id [_] nil)
  (target-dispatch [_] nil)
  (target->legacy-map [_] {})

  clojure.lang.IPersistentMap
  (target-qn [m]
    (if-let [t (embedded-target m)]
      (target-qn t)
      (if (code-target? m)
        (adt-case CodeTarget m
          :target/qn            (:qn m)
          :target/file-position (:qn m)
          :target/form-id       (:qn m)
          :target/dispatch      (:qn m)
          :target/ns-form       nil)
        (:qn m))))
  (target-full-qn [m]
    (if-let [t (embedded-target m)]
      (target-full-qn t)
      (if (code-target? m)
        (adt-case CodeTarget m
          :target/qn            (:qn m)
          :target/file-position (:qn m)
          :target/form-id       (:qn m)
          :target/dispatch      (dispatch-qn (:qn m) (:dispatch m))
          :target/ns-form       nil)
        (or (:full-qn m)
            (dispatch-qn (:qn m) (:dispatch m))
            (:qn m)))))
  (target-form-name [m]
    (some-> (target-full-qn m) qn->name))
  (target-file [m]
    (if-let [t (embedded-target m)]
      (or (target-file t) (:file m))
      (if (code-target? m)
        (adt-case CodeTarget m
          :target/qn            nil
          :target/file-position (:file m)
          :target/form-id       (:file m)
          :target/dispatch      nil
          :target/ns-form       (:file m))
        (:file m))))
  (target-line [m]
    (if-let [t (embedded-target m)]
      (or (target-line t) (:target-line m) (:line m))
      (if (code-target? m)
        (adt-case CodeTarget m
          :target/qn            nil
          :target/file-position (:line m)
          :target/form-id       (:line m)
          :target/dispatch      nil
          :target/ns-form       nil)
        (or (:target-line m) (:line m)))))
  (target-col [m]
    (if-let [t (embedded-target m)]
      (or (target-col t) (:target-col m) (:col m))
      (if (code-target? m)
        (adt-case CodeTarget m
          :target/qn            nil
          :target/file-position (:col m)
          :target/form-id       (:col m)
          :target/dispatch      nil
          :target/ns-form       nil)
        (or (:target-col m) (:col m)))))
  (target-entry-id [m]
    (if-let [t (embedded-target m)]
      (target-entry-id t)
      (if (code-target? m)
        (adt-case CodeTarget m
          :target/qn            nil
          :target/file-position nil
          :target/form-id       (:entry-id m)
          :target/dispatch      nil
          :target/ns-form       nil)
        (:entry-id m))))
  (target-dispatch [m]
    (if-let [t (embedded-target m)]
      (target-dispatch t)
      (if (code-target? m)
        (adt-case CodeTarget m
          :target/qn            nil
          :target/file-position nil
          :target/form-id       nil
          :target/dispatch      (:dispatch m)
          :target/ns-form       nil)
        (:dispatch m))))
  (target->legacy-map [m]
    (cond-> {}
      (target-qn m)       (assoc :qn (target-qn m))
      (target-full-qn m)  (assoc :full-qn (target-full-qn m))
      (target-file m)     (assoc :file (target-file m))
      (target-line m)     (assoc :target-line (target-line m))
      (target-col m)      (assoc :target-col (target-col m))
      (target-entry-id m) (assoc :entry-id (target-entry-id m))
      (target-dispatch m) (assoc :dispatch (target-dispatch m)))))

(defn qn-target
  [qn]
  (code-target :target/qn {:qn qn}))

(defn file-position-target
  [{:keys [file line col qn]}]
  (code-target :target/file-position
               (cond-> {:file file :line line :col col}
                 qn (assoc :qn qn))))

(defn form-id-target
  [{:keys [entry-id qn file line col]}]
  (code-target :target/form-id
               (cond-> {:entry-id entry-id}
                 qn  (assoc :qn qn)
                 file (assoc :file file)
                 line (assoc :line line)
                 col  (assoc :col col))))

(defn dispatch-target
  [{:keys [qn dispatch]}]
  (code-target :target/dispatch {:qn qn :dispatch dispatch}))

(defn ns-form-target
  [{:keys [file ns]}]
  (code-target :target/ns-form
               (cond-> {:file file}
                 ns (assoc :ns ns))))

(defn coerce-target
  "Return a CodeTarget when enough target data is available.
   Accepts an existing CodeTarget, string qn, or legacy op/spec map."
  [x]
  (cond
    (code-target? x) x
    (string? x) (qn-target x)
    (not (map? x)) nil
    (:target x) (coerce-target (:target x))
    (:entry-id x) (form-id-target {:entry-id (:entry-id x)
                                   :qn       (:qn x)
                                   :file     (:file x)
                                   :line     (or (:line x) (:target-line x))
                                   :col      (or (:col x) (:target-col x))})
    (and (:file x) (or (:target-line x) (:target-col x) (:line x) (:col x)))
    (file-position-target {:file (:file x)
                           :line (or (:line x) (:target-line x))
                           :col  (or (:col x) (:target-col x))
                           :qn   (:qn x)})
    (:dispatch x) (dispatch-target {:qn (:qn x) :dispatch (:dispatch x)})
    (:qn x) (qn-target (:qn x))
    (and (:file x) (:ns-form? x)) (ns-form-target {:file (:file x) :ns (:ns x)})
    :else nil))

(defn attach-target
  "Attach a coerced target to an op/spec map while preserving legacy fields."
  [m]
  (if-let [t (coerce-target m)]
    (assoc m :target t)
    m))

(def CodeTargetVariant
  "Closed set of CodeTarget variant tags."
  (into [:enum] (sort target-variants)))

(def CodeTargetSchema
  "A CodeTarget ADT value. Open: per-variant fields vary, and the
   constructors pass nil fields through unchecked."
  [:map [:adt/variant CodeTargetVariant] [:adt/type [:= :CodeTarget]]])

(def TargetSpec
  "A legacy op/spec map a target is coerced from: every key optional, and
   values are whatever the caller carried (coerce-target never checks them)."
  [:map
   [:qn {:optional true} [:maybe :string]]
   [:file {:optional true} [:maybe :string]]
   [:line {:optional true} [:maybe :int]]
   [:col {:optional true} [:maybe :int]]
   [:target-line {:optional true} [:maybe :int]]
   [:target-col {:optional true} [:maybe :int]]
   [:entry-id {:optional true} [:maybe :string]]
   [:dispatch {:optional true} :any]
   [:ns-form? {:optional true} :boolean]
   [:ns {:optional true} [:maybe :string]]])

(m/=> code-target? [:=> [:cat :any] :boolean])

(m/=> qn->name [:=> [:cat :any] [:maybe :string]])

(m/=> dispatch-qn [:=> [:cat [:maybe :string] :any] [:maybe :string]])

(m/=> qn-target [:=> [:cat [:maybe :string]] CodeTargetSchema])

(m/=> file-position-target [:=> [:cat TargetSpec] CodeTargetSchema])

(m/=> form-id-target [:=> [:cat TargetSpec] CodeTargetSchema])

(m/=> dispatch-target [:=> [:cat TargetSpec] CodeTargetSchema])

(m/=> ns-form-target [:=> [:cat TargetSpec] CodeTargetSchema])

(m/=> coerce-target [:=> [:cat :any] [:maybe CodeTargetSchema]])

(m/=> attach-target [:=> [:cat [:maybe TargetSpec]] [:maybe [:map [:target {:optional true} CodeTargetSchema]]]])