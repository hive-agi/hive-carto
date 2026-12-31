;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.crystallize
  "Crystallize an applied formula-instance into memory, behind the memory port.

   A formula apply that lands is knowledge worth keeping: WHICH formula, in
   WHICH mode, with WHICH bindings, at what certificate tier, touching which
   files. `instance-entry` is the pure projection of the `:applied` envelope
   to a memory entry; `crystallize!` writes it through any
   `hive-spi.memory.ports/IMemoryStore`. No host (hive-mcp) namespace is
   required: the host installs its store in `hive-spi.memory.registry`, and
   `default-crystallize` reads it from there.

   Crystallization is a side record, never a gate: a store that is missing,
   throws or refuses leaves the apply that already happened untouched and is
   reported as data under `:crystallized` on the envelope."
  (:require [hive-spi.memory.ids :as ids]
            [hive-spi.memory.ports :as ports]
            [hive-spi.memory.registry :as registry]))

(def instance-tag
  "Tag every crystallized formula-instance carries."
  "formula-instance")

(defn- op-summary [op]
  (select-keys op [:op :file :ns :qn :reason]))

(defn- instance-data
  "The EDN-safe facts of an applied envelope worth remembering."
  [envelope]
  (let [cert (:certificate envelope)]
    {:formula (:formula envelope)
     :mode (get-in envelope [:delta :mode])
     :bindings (get-in envelope [:delta :bindings])
     :ops (mapv op-summary (get-in envelope [:delta :ops]))
     :tier (:tier cert)
     :verdict (:verdict cert)
     :requirements (:requirements envelope)
     :files-changed (vec (get-in envelope [:apply :files-changed]))}))

(defn instance-entry
  "Pure: the memory entry for an `:applied` formula envelope under `scope`.

   The content is deterministic for a given instance (no clock, no id), so
   re-applying the same instance yields the same content hash and
   `crystallize!` can recognise it as already remembered."
  [envelope scope]
  (let [data (instance-data envelope)
        tags (cond-> [instance-tag
                      (str "formula:" (some-> (:formula data) name))
                      (str "mode:" (some-> (:mode data) name))]
               (:tier data) (conj (str "tier:" (name (:tier data))))
               (:verdict data) (conj (str "verdict:" (name (:verdict data)))))
        content (str "Formula instance: " (pr-str (:formula data))
                     " (" (pr-str (:mode data)) ")\n\n"
                     (pr-str data))]
    (cond-> {:type "note"
             :content content
             :content-hash (ids/content-hash content)
             :tags tags
             :duration "long"}
      (some? scope) (assoc :project-id (str scope)))))

(defn crystallize!
  "Write the applied `envelope` to `store` (an IMemoryStore) -> data.

   {:status :stored :id id}      new entry written
   {:status :duplicate :id id}   an identical instance is already remembered
   {:status :failed :error msg}  the store threw; nothing else is affected
   {:status :skipped :reason r}  there is nothing to write or nowhere to write"
  [store envelope scope]
  (cond
    (not= :applied (:status envelope))
    {:status :skipped :reason :not-applied}

    (nil? store)
    {:status :skipped :reason :no-memory-store}

    :else
    (try
      (let [entry (instance-entry envelope scope)
            dup (ports/find-duplicate store (:type entry) (:content-hash entry)
                                      (cond-> {}
                                        (:project-id entry)
                                        (assoc :project-id (:project-id entry))))]
        (if dup
          {:status :duplicate :id (:id dup)}
          {:status :stored :id (ports/add-entry! store entry)}))
      (catch Throwable t
        {:status :failed :error (or (ex-message t) (str (class t)))}))))

(defn default-crystallize
  "Crystallize through the host-installed `:default` memory store, or skip
   when none is installed. Shape: (envelope scope) -> `crystallize!` data."
  [envelope scope]
  (crystallize! (when (registry/store-set?) (registry/get-store))
                envelope scope))
