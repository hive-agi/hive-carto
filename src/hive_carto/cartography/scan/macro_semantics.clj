;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.macro-semantics
  "L3 facade + Boundary: teach the parser the naming grammar of every macro a
   scanned scope's dependencies provide, so its call sites become addressable
   carto forms.

   Collect  — each injected source reads its own evidence (hive's declared
              table, the project descriptor, clj-kondo `:lint-as`, the
              dependency-macro sources the scan already collected).
   Promote  — infer/* turns evidence into Registrations.
   Pipeline — `collect` folds them, strongest origin per head.
   Boundary — `install!` binds them into the parse registry.

   Carto never replaces a binding it did not make: a head registered by another
   component is left alone."
  (:require [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.scan.macro-semantics.infer :as infer]
            [hive-carto.cartography.scan.macro-semantics.ports :as ports]
            [hive-carto.cartography.scan.macro-semantics.schema :as schema]
            [hive-carto.cartography.scan.macro-semantics.sources :as sources]))

(defonce ^:private installed
  (atom {}))

(defn installed-origins
  "Snapshot of {head -> origin} for the grammars carto installed."
  []
  @installed)

(defn generation
  "A token for the state of the grammars carto installed: which heads it
   installed, and whether the live parse registry still binds each one. It
   changes when carto installs a new head, when the ledger is reset (its
   namespace reloaded or removed) and when the registry is reset under it
   (`hive-shape.parse.semantics` reloaded, a test restoring a snapshot), so a
   prep or a projection cached against the old state is redone. Cheap: one
   registry lookup per installed head."
  ([] (generation (sources/shape-registry) installed))
  ([registry origins]
   (hash (into {} (map (fn [[head origin]]
                         [head [origin (some? (ports/-registered registry head))]]))
               @origins))))

(defn default-sources
  "The four grammar sources, weakest evidence first."
  []
  [(sources/dependency-macro-source)
   (sources/kondo-source)
   (sources/project-source)
   (sources/declared-source)])

(defn collect
  "Pipeline: fold every source's contribution into the winning Registration per
   head. A source that throws contributes nothing and never fails the fold."
  [srcs ctx]
  (reduce (fn [acc source]
            (infer/merge-registrations
             acc
             (r/rescue {} (ports/-grammars source ctx))))
          {}
          (or srcs [])))

(defn installable?
  "True when `registration` may take the head.

   Unbound heads are free. A head carto bound before yields only to a stronger
   origin; a head bound by anything else is never taken."
  [{:keys [bound? prior-origin]} registration]
  (cond
    (not bound?)        (some? registration)
    (nil? prior-origin) false
    :else               (infer/stronger? registration {:provenance {:origin prior-origin}})))

(defn install!
  "Boundary: bind each Registration into `registry`, honouring `installable?`.

   `origins` is the ledger atom of {head -> origin} carto has installed; it is
   injected so a test drives its own and never touches the process-wide one.
   Returns {:installed [head …] :skipped [head …]}."
  ([registry registrations]
   (install! registry installed registrations))
  ([registry origins registrations]
   (reduce-kv
    (fn [acc head registration]
      (let [state {:bound?       (some? (ports/-registered registry head))
                   :prior-origin (get @origins head)}]
        (if (installable? state registration)
          (do (ports/-install! registry head
                               (infer/grammar->semantics (:grammar registration)))
              (swap! origins assoc head (get-in registration [:provenance :origin]))
              (update acc :installed conj head))
          (update acc :skipped conj head))))
    {:installed [] :skipped []}
    (or registrations {}))))

(defn register-for-scope!
  "Collect and install every macro grammar `ctx` makes available.

   ctx is {:project-dir str :dependency-entries {qn -> entry}}; the entries are
   the dependency surface a scan has already built, so no classpath is walked
   twice. Never throws — a scope whose grammars cannot be read is simply
   indexed with the grammars already known."
  ([ctx]
   (register-for-scope! (default-sources) (sources/shape-registry) installed ctx))
  ([srcs registry ctx]
   (register-for-scope! srcs registry installed ctx))
  ([srcs registry origins ctx]
   (r/rescue-log "carto/macro-semantics"
     {:installed [] :skipped []}
     (let [result (install! registry origins (collect srcs ctx))]
       (when (seq (:installed result))
         (log/debug "carto macro grammars installed"
                    {:project-dir (:project-dir ctx)
                     :installed   (count (:installed result))
                     :skipped     (count (:skipped result))}))
       result))))

(defn ensure-defaults!
  "Install the declared grammars alone, for read paths that run before any scan."
  []
  (register-for-scope! [(sources/declared-source)] (sources/shape-registry) {}))

(m/=> installable? [:=> [:cat [:maybe :map] [:maybe :map]] :boolean])

(m/=> collect [:=> [:cat [:maybe [:sequential :any]] [:maybe :map]]
               schema/Registrations])

(m/=> installed-origins [:=> [:cat] [:map-of :symbol schema/Origin]])
