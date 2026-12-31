;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.vector-health
  "Does the :carto vector collection still match the embedder that writes
   and queries it? (an earlier bug report, action 4.)

   During the 2560-d migration the :carto collection kept its old width while
   the embedder moved on, and semantic-grep went quiet instead of failing.
   This probe names that state as :carto/vector-dim-mismatch.

   THE MEASUREMENT PROBLEM. `IMemoryStore/store-status` is not required to
   report a live collection width, and qdrant's does not: it answers
   `(:vector-size config default-vector-size)` — the CONFIGURED width
   (hive-qdrant store.clj). So config AND embedder can both move to 2560
   while the live collection is still 768 wide, and a probe that compares the
   two numbers reports a confident pass for a collection nothing can match.
   Width is therefore read WITH ITS PROVENANCE and the verdict ranks:

     disagreement  -> mismatch, whatever the provenance. If the two numbers
                      differ one of them is wrong, so agreeing-by-luck is
                      impossible and a fail is always earned.
     agreement     -> a checked pass ONLY when the collection width was
                      MEASURED. A configured width that merely equals the
                      embedder is UNCHECKED: it is a claim, not an
                      observation.

   CPPB:
     Collect   `collection-dim`         - the width a store-status map reports
     Collect   `collection-measurement` - that width AND whether it was
                                          measured or only asserted
     Promote   `dim-verdict`            - widths + provenance -> Result
     Boundary  `probe`                  - reads both widths through the
                                          injected runtime ports, never throws

   Ports (hive-carto.runtime.ports):
     :memory/store         (fn [slot]) -> the :carto IMemoryStore, whose
                           store-status may report :vector-size or :dimension
                           (asserted) and a live one under
                           :collection-dimension / :measured-dimension /
                           :live-dimension, or with a provenance marker
                           (:dimension-provenance / :vector-size-provenance /
                           :dimension-source = :live)
     :embedding/dimension  (fn [memory-type]) -> int width the host routes
                           memory-type to (optional; absent = unchecked)

   A side that cannot be read makes the verdict UNCHECKED (r/ok with
   :checked? false and the :unknown sides named). It never reads as a pass.

   FOLLOW-UP (not this card): hive-qdrant should answer a live collection
   width from a collection-info read, and stamp it with
   :dimension-provenance :live, so this probe can turn a checked pass on for
   qdrant. Until then qdrant reports configured and the probe is honestly
   unchecked against it."
  (:require [hive-dsl.result :as r]
            [hive-spi.memory.ports :as memory]
            [hive-carto.runtime.ports :as ports]))

(def embed-memory-type
  "The memory type carto snippets are embedded as (see vectordb.embedding)."
  :carto-snippet)

(def measurement-keys
  "store-status keys that name a width as a MEASUREMENT of the live collection.
   A store that reads collection metadata reports one of these."
  [:collection-dimension :measured-dimension :live-dimension])

(def asserted-width-keys
  "store-status keys that report a width which MAY only be configuration
   (qdrant answers :vector-size from config). Provenance decides."
  [:dimension :vector-size])

(def provenance-keys
  "store-status keys carrying the provenance of an asserted width."
  [:dimension-provenance :vector-size-provenance :dimension-source])

(def ^:private live-markers #{:live :measured true "live" "measured"})
(def ^:private configured-markers
  #{:config :configured :default "config" "configured" "default"})

;;; ---------------------------------------------------------------------------
;;; Collect (pure)
;;; ---------------------------------------------------------------------------

(defn- first-width
  [m ks]
  (some (fn [k] (let [v (get m k)] (when (pos-int? v) v))) ks))

(defn- any-width
  "The first width the map reports; measurement keys win over asserted keys."
  [m]
  (or (first-width m measurement-keys)
      (first-width m asserted-width-keys)))

(defn collection-dim
  "The vector width a store-status map reports, or nil when it does not say.
   Provenance-free: see `collection-measurement` for whether it was measured."
  [status]
  (when (map? status) (any-width status)))

(defn collection-measurement
  "What a store-status map says about its collection width, and whether that
   width is a MEASUREMENT of live metadata or a mere assertion.

   -> {:width n|nil :source :live|:config|:unknown :reason kw|nil}

   :source :live    the store read collection metadata (a measurement key, or
                    an asserted width carrying a live provenance marker)
   :source :config  a width is reported but nothing proves it was measured:
                    qdrant's :vector-size is the configured width, so equal
                    numbers on both sides are not evidence of a match
   :source :unknown no width at all, with :reason naming why

   Fail-closed on every ambiguity: a status with no provenance marker counts
   as asserted, and a disconnected store counts as unmeasured even when it
   still echoes its config."
  [status]
  (if-not (map? status)
    {:width nil :source :unknown :reason :no-status}
    (if (false? (:connected? status))
      {:width nil :source :unknown :reason :disconnected}
      (if-let [w (first-width status measurement-keys)]
        {:width w :source :live :reason :measurement-key}
        (if-let [w (first-width status asserted-width-keys)]
          (let [marks (keep #(get status %) provenance-keys)]
            (cond
              (some live-markers marks)
              {:width w :source :live :reason :live-provenance}

              (some configured-markers marks)
              {:width w :source :config :reason :configured-provenance}

              :else
              {:width w :source :config :reason :no-live-provenance}))
          {:width nil :source :unknown :reason :no-width})))))

;;; ---------------------------------------------------------------------------
;;; Promote (pure)
;;; ---------------------------------------------------------------------------

(defn dim-verdict
  "Compare the collection width with the embedder width, honouring provenance.

   r/err :carto/vector-dim-mismatch {:collection n :embedder m}  widths differ
   r/ok {:checked? true :dim n}                             measured widths agree
   r/ok {:checked? false :unknown #{...} ...}                a side is unmeasured

   A DISAGREEMENT is always the mismatch error: two different numbers cannot
   both be right, so the fail is earned whatever the provenance. An AGREEMENT
   is a checked pass only when `:collection-source` is :live; a configured
   width that happens to equal the embedder is UNCHECKED, because changing
   config and embedder together reproduces that state against any collection."
  [{:keys [collection embedder collection-source collection-reason]}]
  (let [measured? (= :live collection-source)
        unknown   (cond-> #{}
                    (not (pos-int? collection)) (conj :collection)
                    (not (pos-int? embedder))   (conj :embedder))]
    (cond
      (seq unknown)
      (r/ok (cond-> {:checked? false :unknown unknown
                     :collection collection :embedder embedder}
              collection-source (assoc :collection-source collection-source)
              collection-reason (assoc :collection-reason collection-reason)))

      (not= collection embedder)
      (r/err :carto/vector-dim-mismatch
             (cond-> {:collection collection
                      :embedder   embedder
                      :message    (str "carto vector collection "
                                       (if measured? "is " "is configured ")
                                       collection "-d but the embedder emits "
                                       embedder "-d: semantic-grep cannot match. "
                                       "Re-create the :carto collection at "
                                       embedder "-d and rescan, or route "
                                       ":carto-snippet to a "
                                       embedder "-d embedder.")}
               (not measured?)
               (assoc :collection-source (or collection-source :config)
                      :note (str "width is asserted, not measured: the live "
                                 "collection may differ from both numbers"))))

      measured?
      (r/ok {:checked? true :dim collection})

      :else
      (r/ok {:checked? false :unknown #{:collection}
             :collection collection :embedder embedder
             :collection-source (or collection-source :config)
             :collection-reason (or collection-reason :no-live-provenance)
             :note (str "the store reports " collection
                        "-d from configuration, not from the live collection: "
                        "equal numbers are not proof the collection matches. "
                        "Read collection metadata (or set "
                        ":dimension-provenance :live) to check for real.")}))))

;;; ---------------------------------------------------------------------------
;;; Boundary
;;; ---------------------------------------------------------------------------

(defn- read-collection-measurement [store]
  (try (collection-measurement (memory/store-status store))
       (catch Throwable _ {:width nil :source :unknown :reason :status-threw})))

(defn- read-embedder-dim []
  (try (ports/invoke-or :embedding/dimension nil embed-memory-type)
       (catch Throwable _ nil)))

(defn probe
  "Read both widths through the runtime ports and return `dim-verdict`.
   No :carto store registered is r/err :carto/store-unavailable. Never throws."
  []
  (if-let [store (try (ports/invoke-or :memory/store nil :carto)
                      (catch Throwable _ nil))]
    (let [{:keys [width source reason]} (read-collection-measurement store)]
      (dim-verdict {:collection        width
                    :embedder          (read-embedder-dim)
                    :collection-source source
                    :collection-reason reason}))
    (r/err :carto/store-unavailable {:slot :carto})))
