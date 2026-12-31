;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.locate-leaf
  "Dialect-polymorphic qn -> narrowest-editable-location.

   `locate-leaf` dispatches on the entry's indexed `form:` tag: :default =
   named-top-level-form semantics (clj/cljs/cljel — extract by anchor
   short-name, else by the `line:` tag); the :edn-* methods navigate the
   '>'-separated key path to the LEAF VALUE node and mark the loc :leaf?, so
   the write path splices only that subtree (never the enclosing file map).
   A new dialect = a new defmethod — no pipeline edits (OCP). Rationale:
   hive memory (carto-lang-addons, locate-leaf decision)."
  (:require [hive-dsl.result :refer [rescue]]
            [hive-carto.carto-editing.bridges :as bridges]
            [hive-carto.carto-editing.locate-leaf.schema]
            [hive-shape.parse.anchor :as anchor]
            [hive-shape.parse.edn :as pedn]
            [hive-carto.structural :as structural]
            [clojure.string :as str]
            [hive-carto.carto-editing.named-form :as named-form]
            [hive-shape.nav.dialect :as dialect]))

(defn qn->key-path
  "The name part of a carto qn — for edn qns, the encoded '>'-joined key path.
   Total: a '/'-free string returns unchanged."
  [qn]
  (let [i (.lastIndexOf ^String qn "/")]
    (if (neg? i) qn (subs qn (inc i)))))

(defn- entry-line
  [entry]
  (rescue nil (some-> (bridges/extract-tag "line:" (:tags entry)) Long/parseLong)))

(defn- extract-form*
  [file form-name]
  (let [r (structural/extract-form {:file file :name form-name})]
    (when-not (:error r) r)))

(defn- extract-form-at-line*
  [file line]
  (let [r (structural/extract-form {:file file :line line})]
    (when-not (:error r) r)))

(defmulti locate-leaf
  "Resolve (entry, qn, file-on-disk) to the narrowest editable location
   {:file :line :col :form-text [:leaf? :target-line :target-col]} or nil.
   Dispatch: the entry's indexed `form:` tag as a keyword."
  (fn [entry _qn _file]
    (some-> (bridges/extract-tag "form:" (:tags entry)) keyword)))

(defn declares-name?
  "True when `form-data` (an extract-form result) DEFINES `nm`, a short name
   with an optional `::dispatch` (`named-form/declares?`). A parameter, a call
   or a docstring word that happens to be `nm` does not count, nor does a
   defmethod for the bare name of its multimethod. Pure."
  [form-data nm]
  (boolean
   (and (string? nm) (not (str/blank? nm))
        (named-form/declares? (str (:form-str form-data)) nm))))

(defn- named-form-data
  "The form of `file` the name of `qn` finds, or nil. A defmethod is never the
   answer for its multimethod's bare name."
  [qn file]
  (let [local (qn->key-path qn)
        found (extract-form* file local)]
    (when-not (and (= :defmethod (:type found))
                   (= local (anchor/->short-name qn)))
      found)))

(defn- judged
  "What `file` says about the form an index row places: a `named-form/locate`
   verdict of the text its reader sees, forms quoted as the file writes them."
  [entry qn file]
  (when-let [raw (rescue nil (slurp file))]
    (let [source (dialect/normalize file raw)]
      (update (named-form/locate source qn (entry-line entry)) :forms
              dialect/denormalise-spans raw source :text :line))))

(defn- defining-form
  "The form of `file` that defines `qn` though no lookup by its name finds it
   (a constructor's record, a definition inside a `let`), or the one on the
   row's line that may define it, while the row describes this very file."
  [entry qn file]
  (let [{:keys [status forms]} (judged entry qn file)]
    (when (or (= :defined status)
              (and (= :unknown status) (named-form/row-describes-file? entry file)))
      (let [{:keys [line end-line text]} (first forms)]
        {:start-line line :end-line end-line :form-str text}))))

(defn stale-line-form
  "The form an index row's `line:` tag lands on in `file` when nothing in
   `file` stands for the row's name, else nil. Such a row does not describe
   this file (it was indexed from another checkout of the project, or before
   the file changed), and its line must never address a write.
   -> {:line int :form-text str :verdict map :row kw} or nil; `:verdict` and
   `:row` are what `named-form/stale-hint` explains the miss with."
  [entry qn file]
  (when-let [line (entry-line entry)]
    (when-let [at (extract-form-at-line* file line)]
      (when-not (or (pedn/edn-path? file)
                    (named-form-data qn file)
                    (defining-form entry qn file))
        {:line      line
         :form-text (:form-str at)
         :verdict   (judged entry qn file)
         :row       (named-form/row-state entry file)}))))

(defmethod locate-leaf :default
  [entry qn file]
  ;; The row's `line:` was measured in the bytes that were indexed. On other
  ;; bytes (another checkout's copy, or the file before an edit) it lands on
  ;; whatever form sits there now, so that form answers only when it defines
  ;; the row's name (20261021011127-085eb65d).
  (when-let [form-data (or (named-form-data qn file)
                           (when-let [line (entry-line entry)]
                             (when-let [at (extract-form-at-line* file line)]
                               (when (pedn/edn-path? file) at)))
                           (defining-form entry qn file))]
    (cond-> {:file      file
             :line      (:start-line form-data)
             :col       1
             :form-text (:form-str form-data)}
      (:end-line form-data) (assoc :end-line (:end-line form-data)))))

(defn- locate-edn
  "Key-path navigation for edn nodes; top-level-form fallback on miss
   (file drifted since scan)."
  [entry qn file]
  (or (when-let [src (rescue nil (slurp file))]
        (when-let [{:keys [key-line key-col val-line val-col val-str]}
                   (pedn/locate-key-path src (qn->key-path qn))]
          {:file        file
           :line        key-line
           :col         key-col
           :form-text   val-str
           :leaf?       true
           :target-line val-line
           :target-col  val-col}))
      ((get-method locate-leaf :default) entry qn file)))

(defmethod locate-leaf :edn-entry      [entry qn file] (locate-edn entry qn file))
(defmethod locate-leaf :edn-map        [entry qn file] (locate-edn entry qn file))
(defmethod locate-leaf :edn-vector     [entry qn file] (locate-edn entry qn file))
(defmethod locate-leaf :edn-coordinate [entry qn file] (locate-edn entry qn file))