;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.core.deps
  "Pure dependency plane for cross-repo relocation.

   `consumer-index` combines three independent positive probes. `dep-delta`
   emits reviewable data only; this namespace has no filesystem dependency and
   can never write deps.edn or local.deps.edn."
  (:require [clojure.string :as str]))

(def ^:private probe-count 3.0)

(defn artifact-name
  "Artifact/repo basename used only for conservative coordinate correlation."
  [x]
  (some-> x name (str/split #"/") last))

(defn repo-lib
  "Best-effort tools.deps lib symbol for a RepoRef id."
  [{:keys [:repo/id]}]
  (if-let [nsp (namespace id)]
    (symbol nsp (name id))
    (symbol (name id))))

(defn- same-root? [a b]
  (and (string? a) (string? b)
       (= (str/replace a #"/+$" "")
          (str/replace b #"/+$" ""))))

(defn dependency-on-repo?
  "True when a normalized declaration identifies `repo` by local root or by
   lib identity. Qualified repo ids require an exact lib match; only an
   unqualified repo id may use the conservative artifact-basename fallback."
  [repo dep]
  (let [coord    (:dep-decl/coord dep)
        repo-id  (:repo/id repo)
        dep-lib  (:dep-decl/lib dep)
        exact-lib (repo-lib repo)]
    (or (and (= :coord/local (:coord/type coord))
             (same-root? (:repo/root repo) (:coord/value coord)))
        (= exact-lib dep-lib)
        (and (nil? (namespace repo-id))
             (= (artifact-name repo-id)
                (artifact-name dep-lib))))))

(defn- stable-refs [refs]
  (->> refs
       (filter #(and (#{:cut-edge :kondo-ref} (:ref/probe %))
                     (seq (:ref/to %))))
       distinct
       (sort-by (juxt (comp str :ref/probe) :ref/from :ref/to :ref/file :ref/line))
       vec))

(defn- stable-deps [deps]
  (->> deps
       distinct
       (sort-by (juxt (comp str :dep-decl/lib)
                      (comp str :dep-decl/target)
                      :dep-decl/manifest
                      (comp pr-str :dep-decl/coord)))
       vec))

(defn consumer-index
  "Combine boundary facts into deterministic Consumers.

   Confidence is positive-evidence coverage across the three named probes:
   cut-edge, kondo-ref and dep-coord. A repo with no positive probe is omitted."
  [source-repo facts]
  (->> facts
       (keep
        (fn [{:keys [:consumer-fact/repo :consumer-fact/refs :consumer-fact/deps]}]
          (let [refs       (stable-refs refs)
                deps       (stable-deps deps)
                source-dep (some #(dependency-on-repo? source-repo %) deps)
                probes     (cond-> #{}
                             (some #(= :cut-edge (:ref/probe %)) refs) (conj :cut-edge)
                             (some #(= :kondo-ref (:ref/probe %)) refs) (conj :kondo-ref)
                             source-dep                                  (conj :dep-coord))]
            (when (seq probes)
              {:consumer/repo         repo
               :consumer/probes       probes
               :consumer/confidence   (/ (double (count probes)) probe-count)
               :consumer/references   refs
               :consumer/dependencies deps}))))
       (sort-by (comp str :repo/id :consumer/repo))
       vec))

(defn- coordinate-target [coordinate]
  (if (#{:coord/mvn :coord/git} (:coord/type coordinate))
    :committed
    :override))

(defn- already-declared? [consumer target-repo]
  (some #(dependency-on-repo? target-repo %)
        (:consumer/dependencies consumer)))

(defn dep-delta
  "Return advisory [DepEdit]. Never applies it.

   Two-arity form uses a local target coordinate, therefore targets the
   uncommitted override manifest. Three-arity form permits an explicitly known
   Maven/git coordinate and then targets committed deps.edn."
  ([target-repo consumers]
   (dep-delta target-repo
              {:coord/type :coord/local :coord/value (:repo/root target-repo)}
              consumers))
  ([target-repo target-coordinate consumers]
   (let [lib    (repo-lib target-repo)
         target (coordinate-target target-coordinate)]
     (->> consumers
          (remove #(already-declared? % target-repo))
          (map (fn [consumer]
                 {:dep/action :add
                  :dep/repo   (get-in consumer [:consumer/repo :repo/id])
                  :dep/lib    lib
                  :dep/target target
                  :dep/coord  target-coordinate
                  :dep/reason :relocation-consumer}))
          (sort-by (comp str :dep/repo))
          vec))))

(defn enrich-manifest
  "Attach typed consumer evidence and report-only dependency delta."
  ([manifest target-repo consumers]
   (enrich-manifest manifest target-repo nil consumers))
  ([manifest target-repo target-coordinate consumers]
   (assoc manifest
          :manifest/consumers (vec consumers)
          :manifest/dep-delta (if target-coordinate
                                (dep-delta target-repo target-coordinate consumers)
                                (dep-delta target-repo consumers)))))
