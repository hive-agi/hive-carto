;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
(ns hive-carto.carto-editing.reindex-pending
  "Files whose post-write reindex is still running, so a qn that misses the
   KG right after a write can be told apart from a qn that does not exist.

   A form verb (write-form, insert-form, delete-form) answers :reindex
   :pending and re-projects on its own, asynchronously. Until that lands, a
   plan verb (extract-namespace, inline, rename) that resolves through the KG
   misses the forms the write just put on disk. This store remembers those
   files, keyed by canonical path: {path {:file :ns :scope :since}}.

   `mark`, `settle`, `live` and `prune` are pure over the state; `mark!`,
   `settle!`, `pending-for-ns` and `snapshot` are the boundary over one
   process-local atom. An entry older than `*ttl-ms*` is no longer pending: a
   pass that never settles (a lost future) cannot leave a namespace reported
   pending forever, and `mark!` drops such entries from the store.

   `snapshot` is what carto-editing-status reports under :reindex-pending."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-carto.carto-editing.bridges :as bridges]
            [hive-carto.carto-editing.file-guard :as fg]
            [malli.core :as m]))

(def ^:dynamic *ttl-ms*
  "How long a mark stays pending without a settle."
  120000)

(def PendingEntry
  [:map
   [:file :string]
   [:ns {:optional true} [:maybe :string]]
   [:scope {:optional true} [:maybe :string]]
   [:since :int]])

(def PendingState [:map-of :string PendingEntry])

(defn mark
  "STATE with FILE pending since SINCE."
  [state {:keys [file ns scope since]}]
  (let [k (fg/canonical-path file)]
    (assoc state k (cond-> {:file k :since since}
                     ns    (assoc :ns ns)
                     scope (assoc :scope scope)))))

(defn settle
  "STATE without FILE, unless FILE was marked again after STARTED (a newer
   write whose own reindex is still running)."
  [state file started]
  (let [k (fg/canonical-path file)]
    (if (and started (some-> (get-in state [k :since]) (> started)))
      state
      (dissoc state k))))

(defn- live?
  [now entry]
  (< (- now (:since entry)) *ttl-ms*))

(defn live
  "The entries of STATE still pending at NOW."
  [state now]
  (filterv #(live? now %) (vals state)))

(defn prune
  "STATE without the entries no longer pending at NOW."
  [state now]
  (into {} (filter (fn [[_ e]] (live? now e))) state))

(defn- declared-ns
  "The namespace FILE declares in its leading ns form, or nil. The path is
   only a fallback: a file whose path does not follow its ns is still found
   by the ns it declares."
  [file]
  (try
    (with-open [r (java.io.PushbackReader. (io/reader (io/file file)))]
      (let [form (binding [*read-eval* false]
                   (read {:eof nil :read-cond :allow} r))]
        (when (and (seq? form) (= 'ns (first form)) (symbol? (second form)))
          (str (second form)))))
    (catch Exception _ nil)))

(defn- under?
  "Whether canonical FILE lies under directory DIR."
  [file dir]
  (let [root (fg/canonical-path (str dir))
        root (if (str/ends-with? root "/") root (str root "/"))]
    (str/starts-with? (str file) root)))

(defn in-scope?
  "Whether pending ENTRY belongs to the caller's checkout: under PROJECT-DIR
   when that is known (two checkouts of one project share a scope id, never a
   directory), else marked under the same SCOPE. Neither known: no."
  [entry scope project-dir]
  (cond
    (not (str/blank? (str project-dir))) (under? (:file entry) project-dir)
    (not (str/blank? (str scope)))       (= (str scope) (:scope entry))
    :else                                false))

(defonce ^:private pending-files (atom {}))

(defn mark!
  "Record that FILE (in SCOPE) has a reindex running. Answers the mark time."
  [file scope]
  (when (and file (not= "" (str file)))
    (let [now (System/currentTimeMillis)]
      (swap! pending-files
             (fn [state]
               (mark (prune state now)
                     {:file  (str file)
                      :ns    (or (declared-ns (str file))
                                 (try (bridges/file-path->ns-name (str file))
                                      (catch Exception _ nil)))
                      :scope (some-> scope str)
                      :since now})))
      now)))

(defn settle!
  "FILE's reindex that started at STARTED finished, whatever its outcome."
  [file started]
  (when (and file (not= "" (str file)))
    (swap! pending-files settle (str file) started)))

(defn pending-for-ns
  "The newest live pending entry of the caller's checkout (SCOPE /
   PROJECT-DIR, see `in-scope?`) whose file declares namespace NS-STR, or nil."
  [ns-str scope project-dir]
  (when ns-str
    (->> (live @pending-files (System/currentTimeMillis))
         (filter #(and (= (str ns-str) (:ns %)) (in-scope? % scope project-dir)))
         (sort-by :since >)
         first)))

(defn pending?
  "Whether FILE has a live pending reindex."
  [file]
  (boolean (and file
                (some #(= (fg/canonical-path file) (:file %))
                      (live @pending-files (System/currentTimeMillis))))))

(defn snapshot
  "Every live pending entry, newest first, each with its :age-ms."
  []
  (let [now (System/currentTimeMillis)]
    (->> (live @pending-files now)
         (sort-by :since >)
         (mapv #(assoc % :age-ms (- now (:since %)))))))

(defn reset-for-test!
  "Forget every pending entry."
  []
  (reset! pending-files {}))

(m/=> mark [:=> [:cat PendingState [:map [:file :string] [:since :int]]] PendingState])
(m/=> settle [:=> [:cat PendingState :string [:maybe :int]] PendingState])
(m/=> live [:=> [:cat PendingState :int] [:vector PendingEntry]])
(m/=> prune [:=> [:cat PendingState :int] PendingState])
(m/=> in-scope? [:=> [:cat PendingEntry :any :any] :boolean])
