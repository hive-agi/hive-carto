;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.test-support.carto-isolation
  "Test-isolation strategy for the :carto code-graph slot + seed helpers.

   Registers (defmethod hive-test.isolation/emit-isolation :carto ...) so a
   test gets a FRESH in-memory :carto KG store — write a synthetic
   code-graph with `seed-edges!` and query it via carto datalog with NO disk
   scan and NO prod mutation. OCP: extends the open emit-isolation
   multimethod (hive-test stays free of hive-knowledge / hive-mcp deps; the
   defmethod lives here, downstream of both).

   hive-mcp is reached via `requiring-resolve` ONLY — hive-knowledge must not
   compile-time-depend on hive-mcp (carto lives inside hive-knowledge and
   hive-mcp depends on it; a compile-time require would cycle). The fixture
   binds slots/*slot-overrides* at RUNTIME and runs the test fn INSIDE the
   binding, because `with-slot-store` is a dynamic-binding macro —
   register-and-return would leak the override past the test."
  (:require [clojure.test]
            [hive-test.isolation :as iso]
            [hive-dsl.result :refer [rescue]]
            [hive-carto.cartography.slots :as slots]
            [hive-carto.cartography.test-support.mem-slot :as mem-slot]
            [hive-carto.runtime.ports :as ports]))

(defn- try-resolve*
  "requiring-resolve `sym`, or nil."
  [sym]
  (rescue nil (requiring-resolve sym)))

(defn- resolve*
  "requiring-resolve `sym` or throw a clear error if the host is absent."
  [sym]
  (or (try-resolve* sym)
      (throw (ex-info (str "carto-isolation: cannot resolve " sym
                           " — is a host owning the :carto slot on the test "
                           "classpath?")
                      {:sym sym}))))

(def slot-overrides-sym 'hive-mcp.knowledge-graph.slots/*slot-overrides*)
(def create-store-sym 'hive-mcp.knowledge-graph.store.datascript/create-store)

(defn host-available?
  "True when a host owning the :carto KG slot is on this classpath."
  []
  (boolean (and (try-resolve* slot-overrides-sym)
                (try-resolve* create-store-sym))))

;; Names of the tests :carto isolation could not run, so a CI gate can assert
;; the count rather than read a green suite that silently exercised nothing.
(defonce skipped (atom []))

(defn skip-note!
  "Record and PRINT that `t` did not run. The line is the CI signal: a suite
   that stops running reports fewer tests while still looking orderly, so the
   release job counts these rather than trusting a green summary."
  [t reason]
  (swap! skipped conj t)
  (println (str "SKIP [carto-isolation] " t " — " reason
                "; this test did NOT run.")))

(defn when-host
  "Call `f` when a host owning the :carto slot is on the classpath; otherwise
   SKIP, naming `t`.

   For ^:integration tests that need REAL scanned data or the host's own
   analytic plane — the in-memory store substitutes a STORE, not a populated
   production index, so those cannot be made to pass cold and must skip
   loudly rather than error the runner."
  [t f]
  (if (host-available?)
    (f)
    (skip-note! t "no host owning the :carto slot on this classpath")))

(defn- probe-query
  "One row from the :carto index for `scope`, resolved through the var at call
   time so this namespace need not require the query ns at load."
  [scope]
  ((requiring-resolve 'hive-carto.carto-editing.queries/carto-search)
   {:ns-pattern "" :scope scope :limit 1}))

(defn index-populated?
  "True when the :carto index ANSWERS for `scope` — at least one row. False when
   it answers empty AND when the query fails, because neither can serve a test
   that needs real rows.

   A different question from `host-available?`, deliberately under a different
   name: that one asks whether a host owning the slot is on the CLASSPATH, which
   is what `emit-isolation :carto` needs in order to substitute a store. This
   one asks whether there is DATA. A cold JVM answers true to the first and
   false to the second.

   `query-fn` is the injection seam: (fn [scope] rows)."
  ([scope] (index-populated? scope probe-query))
  ([scope query-fn]
   (rescue false (boolean (seq (query-fn scope))))))

(defn when-indexed
  "Call `f` when the :carto index answers for `scope`; otherwise SKIP, naming `t`.

   The guard for a test that needs REAL scanned rows. `when-host` is too weak
   for that: the host can be on the classpath with an empty index, and the test
   then fails on a fact about data that was never loaded."
  [t scope f]
  (if (index-populated? scope)
    (f)
    (skip-note! t (str "the :carto index has no rows for scope " (pr-str scope)
                       " — this test needs a populated index, and a substituted"
                       " store is not one"))))

(defmethod iso/emit-isolation :carto [_]
  (fn [f]
    (if-let [ov-var (and (host-available?) (resolve* slot-overrides-sym))]
      (let [store ((resolve* create-store-sym))]
        (with-bindings {ov-var (assoc (deref ov-var) :carto store)}
          (f)))
      ;; No host. Install an in-memory store through runtime.ports rather
      ;; than skipping: every carto read and write goes through
      ;; cartography.slots, which prefers an installed port over the host
      ;; var, so this is a complete substitute and not a stub. These tests
      ;; used to SKIP here — a green suite that had exercised nothing.
      (let [store (mem-slot/create!)]
        (try
          (ports/with-ports (mem-slot/port-map store) (f))
          (finally (mem-slot/destroy! store)))))))

(defn seed-edges!
  "Transact synthetic :kg-edge/* maps into the active :carto KG slot.
   MUST be called INSIDE the :carto isolation fixture. Each edge needs at
   least :kg-edge/id (unique), :kg-edge/from, :kg-edge/to, :kg-edge/relation.
   See `edge` for an ergonomic builder.

   Goes through `cartography.slots`, so it writes to whichever store the
   fixture installed — the host's when one is present, the in-memory one
   otherwise."
  [edges]
  (slots/transact! :carto (vec edges)))

(defn edge
  "Build a minimal valid :kg-edge map. `relation` is a keyword
   (:depends-on, :implements, ...). Optional `scope` tags the edge."
  ([id from to relation] (edge id from to relation nil))
  ([id from to relation scope]
   (cond-> {:kg-edge/id       id
            :kg-edge/from     from
            :kg-edge/to       to
            :kg-edge/relation relation}
     scope (assoc :kg-edge/scope scope))))
