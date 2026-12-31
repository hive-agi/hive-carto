;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.registry
  "EDN formula loader + registry: zero-eval parse (clojure.edn), malli
   validation against :hive.formula/entry, :gen and :params-schema keyword
   resolution, and an id-keyed registry. Formulas ship under
   resources/carto/formulas/."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [malli.core :as m]
            [hive-dsl.result :as r]
            [hive-carto.cartography.formulas.emit :as emit]
            [hive-spi.schema.registry :as reg]
            [hive-carto.cartography.formulas.schema]
            [hive-carto.cartography.formulas.edges :as edges]
            [hive-carto.cartography.formulas.rewrites :as rewrites]
            [hive-carto.cartography.formulas.laws :as flaws]))

(def ^:const default-formula-root
  "Classpath root for shipped EDN formulas."
  "carto/formulas")

(defonce formulas
  (atom {}))

(def ^:private result-of
  "Result shape for m/=> contracts (registry-free)."
  [:or [:map [:ok :any]] [:map [:error :qualified-keyword]]])

(def ^:private entry-schema
  (delay (reg/schema :hive.formula/entry)))

(defn blueprint-gens
  "Distinct :gen keywords across every form-gen of `entry`'s blueprint."
  [entry]
  (->> (get-in entry [:blueprint :nses])
       (mapcat :forms)
       (map :gen)
       distinct
       vec))

(m/=> blueprint-gens [:=> [:cat :map] [:vector :qualified-keyword]])

(defn- unknown-gens
  "Gens of `entry` with no emit-form method."
  [entry]
  (let [known (set (keys (methods emit/emit-form)))]
    (vec (remove known (blueprint-gens entry)))))

(defn- resolvable-schema?
  [k]
  (try (some? (reg/schema k)) (catch Exception _ false)))

(defn parse-entry
  "EDN string -> r/ok validated formula entry | r/err. Zero eval. Errors:
   :formula/parse, :formula/invalid-entry, :formula/unknown-gen (a :gen
   with no emit-form method), :formula/unknown-params-schema,
   :formula/unknown-edges-fn, :formula/unknown-rewrite-fn,
   :formula/unknown-obligation (an :obligations id no law family registers)."
  [s]
  (let [parsed (try {:v (edn/read-string s)}
                    (catch Exception e {:e (ex-message e)}))]
    (if (:e parsed)
      (r/err :formula/parse {:message (:e parsed)})
      (let [entry (:v parsed)]
        (cond
          (not (m/validate @entry-schema entry))
          (r/err :formula/invalid-entry
                 {:explain (m/explain @entry-schema entry)})

          (seq (unknown-gens entry))
          (r/err :formula/unknown-gen {:gens (unknown-gens entry)})

          (not (resolvable-schema? (:params-schema entry)))
          (r/err :formula/unknown-params-schema
                 {:params-schema (:params-schema entry)})

          (not (edges/known? (:edges-fn entry)))
          (r/err :formula/unknown-edges-fn {:edges-fn (:edges-fn entry)})

          (and (:rewrite-fn entry)
               (not (rewrites/known? (:rewrite-fn entry))))
          (r/err :formula/unknown-rewrite-fn {:rewrite-fn (:rewrite-fn entry)})

          (seq (flaws/unregistered (:obligations entry)))
          (r/err :formula/unknown-obligation
                 {:obligations (flaws/unregistered (:obligations entry))})

          :else (r/ok entry))))))

(m/=> parse-entry [:=> [:cat :string] result-of])

(defn register!
  "Register a validated entry under its :formula/id. Returns the entry."
  [entry]
  (swap! formulas assoc (:formula/id entry) entry)
  entry)

(defonce authored
  (atom {}))

(defn register-authored!
  "Register an agent-authored entry and record it as :unproven, together with
   the pending file its review gate reads. Returns the entry."
  [entry pending-file]
  (register! entry)
  (swap! authored assoc (:formula/id entry)
         {:proof-status :unproven :pending-file pending-file})
  entry)

(defn authored-formulas
  "{id {:proof-status :pending-file}} for every agent-authored entry."
  []
  @authored)

(defn get-formula
  "Registered entry for `id` | nil."
  [id]
  (get @formulas id))

(defn list-formulas
  "Registered formula ids, sorted."
  []
  (vec (sort (keys @formulas))))

(defn- list-classpath-edn-resources
  "Absolute paths of .edn files under classpath `root-dir` (file protocol
   only; non-file classpath URLs are skipped)."
  [root-dir]
  (let [root-url (io/resource root-dir)]
    (if (and root-url (= "file" (.getProtocol root-url)))
      (->> (file-seq (io/file (.toURI root-url)))
           (filter (fn [^java.io.File f]
                     (and (.isFile f) (str/ends-with? (.getName f) ".edn"))))
           (mapv #(.getAbsolutePath ^java.io.File %)))
      [])))

(defn load-edn-formulas!
  "Parse + validate + register every EDN formula under classpath `root-dir`
   (default carto/formulas). Idempotent (register! overwrites by id).
   Returns {:files [path] :registered n :skipped [{:file :error}]}."
  ([] (load-edn-formulas! default-formula-root))
  ([root-dir]
   (reduce
    (fn [acc path]
      (let [res (parse-entry (slurp path))]
        (if (r/ok? res)
          (do (register! (:ok res))
              (-> acc
                  (update :files conj path)
                  (update :registered inc)))
          (update acc :skipped conj {:file path :error (:error res)}))))
    {:files [] :registered 0 :skipped []}
    (list-classpath-edn-resources root-dir))))
