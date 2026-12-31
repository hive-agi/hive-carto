;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.composition
  "The composition root: one live namespace in, one complete preview port set
   and goal out.

   Nothing is decided here. Observation lives in `candidate.observe`,
   enumeration adapters in `candidate.enumeration`, path projection in
   `candidate.projection`, verification in `candidate.verification`. This
   namespace only wires them to a scope, a repository and a namespace, and
   refuses loudly when that territory cannot be resolved."
  (:require [hive-carto.artisan.carto.suggest.graph :as suggest-graph]
            [hive-carto.candidate.action-source :as action-source]
            [hive-carto.candidate.enumeration :as enumeration]
            [hive-carto.candidate.hydration :as hydration]
            [hive-carto.candidate.observe :as observe]
            [hive-carto.candidate.projection :as projection]
            [hive-carto.candidate.verification :as verification]
            [hive-dsl.result :as r]
            [hive-shape.fs.ops :as file-ops]
            [hive-carto.candidate.partition-carto :as partition-carto]
            [hive-carto.cartography.handlers.candidate-preview :as handler]
            [clojure.string :as str] 
 [hive-carto.candidate.predict :as predict] 
 [hive-carto.candidate.meter :as meter]
            [hive-carto.structural :as structural]
            [hive-shape.fs.source-exts :as ext])
  (:import (java.io File)))

;;; ---------------------------------------------------------------------------
;;; L0 — territory resolution
;;; ---------------------------------------------------------------------------

(defn repo-relative
  "Path of `file` relative to the repository root."
  [repository file]
  (let [prefix (str repository "/")]
    (if (and (string? file) (.startsWith ^String file prefix))
      (subs file (count prefix))
      file)))

(defn ns-file
  "Concrete file backing `ns-name` inside `scope`, or nil."
  [scope ns-name]
  (r/rescue nil
            (file-ops/resolve-ns-to-file
             ns-name (structural/guess-project-dir scope))))

(defn union-graph
  "Union of the intra-namespace graphs of every namespace in `namespaces`."
  [scope namespaces]
  (reduce (fn [acc ns-name]
            (let [g (suggest-graph/build-intra-ns-graph ns-name scope)]
              (-> acc
                  (update :nodes into (:nodes g))
                  (update :edges into (:edges g)))))
          {:nodes #{} :edges #{}}
          namespaces))

(defn- territory-error
  [repository source-ns file graph]
  (cond
    (not (and (string? repository) (.isDirectory (File. ^String repository))))
    (r/err :composition/invalid-repository {:repository repository})

    (nil? file)
    (r/err :composition/unresolvable-namespace {:source-ns source-ns})

    (empty? (:nodes graph))
    (r/err :composition/unindexed-namespace {:source-ns source-ns})

    :else nil))

;;; ---------------------------------------------------------------------------
;;; L1 — the goal
;;; ---------------------------------------------------------------------------

(defn preview-goal
  "The PreviewGoal for one live namespace: the sealed world as it stands, the
   hit that anchors hydration, the intra-namespace graph, and the baseline
   assignment that puts every qn in the one partition it lives in today."
  [{:keys [scope repository source-ns hit-qn]}]
  (let [file (ns-file scope source-ns)
        graph (union-graph scope [source-ns])]
    (or (territory-error repository source-ns file graph)
        (let [qn (or hit-qn (first (sort (:nodes graph))))]
          (r/let-ok [world (observe/observe-world! scope repository [file])]
            (r/ok {:preview/world world
                   :preview/hit
                   {:qn qn
                    :content nil
                    :projection/basis-hash (:world/basis-hash world)}
                   :preview/graph graph
                   :preview/baseline (zipmap (:nodes graph) (repeat :base))}))))))

(def portable-dialect
  "The dialect every Clojure-syntax dialect can read: reader conditionals
   select the branch for the reading platform."
  :cljc)

(defn move-destination?
  "True when `candidate` (a path) may receive a form moved out of
   `source-file`: it is Clojure syntax, it is not the source itself, and it is
   either the SAME dialect as the source or the portable `.cljc`.

   A move never crosses compilation targets. The old filter offered a `.cljs`
   file to a form living in a `.clj` one, and widening it to every syntax
   dialect extended that to `.cljd`, `.bb` and the rest; a destination of
   another target is not verified by the fresh JVM that checks a move, and the
   form would compile, if at all, under a different runtime. A `.cljc` source
   moves only into `.cljc`, so a portable form never loses a platform."
  [source-file candidate]
  (let [source-dialect (ext/dialect-of-path source-file)
        dialect (ext/dialect-of-path candidate)]
    (boolean
     (and (string? candidate)
          (ext/clojure-syntax-ext? candidate)
          (not= source-file candidate)
          (some? source-dialect)
          (or (= dialect source-dialect)
              (= dialect portable-dialect))))))

(defn sibling-namespaces
  "Existing Clojure files next to `source-ns`'s own. Protocol/type-defining
   destinations remain eligible: their behavior is verified in a fresh JVM.

   Membership is `ext/clojure-syntax-exts`, every dialect carto indexes, not
   the three a literal spelled. With `#\"\\.clj[cs]?$\" this answered [] for a
   cljd, cljel, bb, lpy, cljr, cljrs or cljw namespace, so `move-findings` was
   empty and the enumeration reported no move candidates at all.

   Within that set a sibling must also be a `move-destination?`: the source's
   own dialect or `.cljc`, never another compilation target."
  [scope source-ns]
  (when-let [file (ns-file scope source-ns)]
    (let [dir (.getParentFile (File. ^String file))]
      (->> (or (seq (.listFiles dir)) [])
           (filter #(.isFile ^File %))
           (map #(.getAbsolutePath ^File %))
           (filter #(some (fn [e] (str/ends-with? % e)) ext/clojure-syntax-exts))
           (filter #(move-destination? file %))
           (remove #(= file %))
           sort
           vec))))

(defn move-findings
  "One `:architecture/move` finding per qn: move it into an existing sibling
   file. Deterministic (both sequences are sorted), and empty when the
   namespace has no siblings to move into. Bounding is the enumeration
   budget's job, so a dropped candidate is reported rather than absent."
  [{:keys [scope source-ns]}]
  (let [qns (vec (sort (:nodes (union-graph scope [source-ns]))))
        targets (vec (sibling-namespaces scope source-ns))]
    (if (empty? targets)
      []
      (into []
            (map (fn [idx]
                   {:finding/kind :architecture/move
                    :finding/qn (nth qns idx)
                    :finding/to-file (nth targets (mod idx (count targets)))}))
            (range (count qns)))))) 

 (defn- objective-keys-error
  "Refusal when the minimization objectives the move budget ranks by are
   absent or malformed; nil when they are a non-empty sequence of keywords."
  [objective-keys]
  (when-not (and (sequential? objective-keys)
                 (seq objective-keys)
                 (every? keyword? objective-keys))
    (r/err :composition/missing-objective-keys
           {:objective-keys objective-keys})))

;;; ---------------------------------------------------------------------------
;;; L2 — the port set
;;; ---------------------------------------------------------------------------

(defn preview-ports
  "The complete production port set for one live namespace preview.

   `findings` are the Carto findings the action providers turn into moves; an
   empty seq yields an enumeration that honestly finds nothing rather than
   inventing work. `edge-source` supplies further edges departing from a path's
   observed target; without one the search stays at one edge per path.
   `objective-keys` are the minimization objectives the move budget ranks by.
   `max-moves` bounds enumeration, and overflow is reported as a budget
   truncation rather than dropped.

   Refuses `:composition/missing-objective-keys` when no objective keys are
   supplied, and `:composition/unmetered-observer` unless the observer's
   overlay port is a metering decorator counting into the very meter the
   returned port set exposes as `:materialization-meter`."
  [{:keys [scope repository source-ns findings edge-source max-moves
           objective-keys]}]
  (let [file (ns-file scope source-ns)
        graph (union-graph scope [source-ns])
        materialization-meter (meter/atom-meter)
        decorated (atom nil)
        decoration-error (atom nil)
        wrap-overlay (fn [inner]
                       (let [wrapped (meter/metered-overlay
                                      inner materialization-meter)]
                         (if (r/ok? wrapped)
                           (do (reset! decorated (:ok wrapped)) (:ok wrapped))
                           (do (reset! decoration-error wrapped) inner))))]
    (or (territory-error repository source-ns file graph)
        (objective-keys-error objective-keys)
        (r/let-ok [observer (observe/overlay-patch-observer
                             scope repository wrap-overlay)]
          (let [registry (action-source/provider-registry
                          [(action-source/finding-action-provider
                            "carto-findings" (vec findings)
                            (predict/static-plan-predictor
                             "static-plan" scope (vec objective-keys)))])
                overlay-port (:overlay-port observer)]
            (cond
              (r/err? registry)
              registry

              (or (nil? @decorated)
                  (not (identical? @decorated overlay-port))
                  (not (meter/metered-overlay? overlay-port))
                  (not (identical? materialization-meter
                                   (:meter overlay-port))))
              (r/err :composition/unmetered-observer
                     (cond-> {:scope scope
                              :source-ns source-ns
                              :overlay-port (some-> overlay-port
                                                    class
                                                    .getName)}
                       @decoration-error (assoc :cause @decoration-error)))

              :else
              (r/ok
               (merge
                (enumeration/enumeration-ports scope observer)
                {:source-store
                 (hydration/git-exact-source-store
                  repository
                  (zipmap (:nodes graph)
                          (repeat (repo-relative repository file))))
                 :action-registry (:ok registry)
                 :materialization-meter materialization-meter
                 :max-moves max-moves
                 :objective-keys (vec objective-keys)
                 :path-projector (projection/->EnumeratedPathProjector
                                  edge-source)
                 :preview-verifier
                 (verification/->LadderPreviewVerifier
                  scope observer #(union-graph scope [source-ns]))
                 :partition-carto-ports (partition-carto/carto-ports)
                 :observer observer
                 :scope scope
                 :source-file (repo-relative repository file)}))))))))

(defn- ns-of
  [qn]
  (when (string? qn)
    (when-let [idx (str/last-index-of qn "/")]
      (subs qn 0 idx))))

(defn goal-namespace
  "The namespace a goal is about: the one its hit names."
  [goal]
  (ns-of (get-in goal [:preview/hit :qn])))

(defn with-projection-coordinates
  "The Carto partition generator can only render inert split patches when it
   knows which namespace and file it is splitting. Fill those in from the goal
   rather than making every caller repeat them."
  [config scope source-ns repository]
  (if (get-in config [:preview/partition-options :projection])
    config
    (assoc-in config [:preview/partition-options :projection]
              {:source-ns source-ns
               :source-file (repo-relative repository
                                           (ns-file scope source-ns))}))) 

 (defn config-objective-keys
  "The minimization objectives a preview config declares, as a vector. Empty
   when the config is not a map or declares none."
  [config]
  (let [ks (get-in config [:preview/search-options :objective-keys])]
    (if (and (sequential? ks) (seq ks) (every? keyword? ks))
      (vec ks)
      []))) 

 (defn- with-enumeration-budget
  "Bind `budget` as the config's proposal budget unless the config already
   declares one. Returns the config unchanged when it is not a map or when
   `budget` is nil."
  [config budget]
  (if (and (map? config)
           (some? budget)
           (nil? (:preview/max-proposals config)))
    (assoc config :preview/max-proposals budget)
    config))

(defn goal-scope
  "The Carto scope a goal is bound to. A sealed world names its own scope in
   the carto snapshot's id, so the runtime never needs to be told."
  [goal]
  (get-in goal [:preview/world :world/carto :snapshot/id]))

(defn goal-repository
  "The repository a goal is bound to — the git snapshot's own id."
  [goal]
  (get-in goal [:preview/world :world/source :snapshot/id]))

(defrecord ProductionPreviewRuntime [scope repository finding-limit]
  handler/ICandidatePreviewRuntime
  (run-preview [_ goal config]
    (let [source-ns (goal-namespace goal)
          scope (or scope (goal-scope goal))
          repository (or repository (goal-repository goal))
          objective-keys (config-objective-keys config)
          budget (or (when (map? config) (:preview/max-proposals config))
                     finding-limit)]
      (cond
        (nil? source-ns)
        (r/err :composition/goal-without-namespace {:hit (:preview/hit goal)})

        (not (and scope repository))
        (r/err :composition/goal-without-territory
               {:scope scope :repository repository})

        :else
        (r/let-ok [ports (preview-ports
                          {:scope scope
                           :repository repository
                           :source-ns source-ns
                           :max-moves budget
                           :objective-keys objective-keys
                           :findings (move-findings
                                      {:scope scope
                                       :source-ns source-ns})})]
          (handler/run-preview
           (handler/preview-runtime ports)
           goal
           (-> config
               (with-projection-coordinates scope source-ns repository)
               (with-enumeration-budget budget))))))))

(defn install-production-runtime!
  "Install the production preview runtime. With no arguments it binds nothing:
   each request takes its scope and repository from the goal's own sealed
   world, so one runtime serves every project the server has scanned.

   `finding-limit` is the default enumeration budget: moves beyond it are
   reported as a budget truncation, never silently dropped. A request that
   declares `:preview/max-proposals` overrides it.

   Until this runs the MCP command answers `:candidate-preview/runtime-
   unavailable` — it never falls back to a fixture."
  ([]
   (install-production-runtime! nil nil 8))
  ([scope repository]
   (install-production-runtime! scope repository 8))
  ([scope repository finding-limit]
   (handler/install-runtime!
    (->ProductionPreviewRuntime scope repository finding-limit))))
