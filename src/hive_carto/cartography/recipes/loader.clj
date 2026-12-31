;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipes.loader
  "EDN recipe loader (M1.3-followup) — slurps `resources/carto/recipes/*.edn`,
   deserialises each entry, and registers it through `recipes.core/register!`.

   Each EDN file holds a top-level vector of recipe-entry maps:

       [{:name        \"some-port\"
         :description \"…\"
         :match       (foo ?x)        ;; rewrite-clj pattern
         :rewrite     (bar ?x)        ;; substitution template
         :guard       {:ns-not-in #{…}}
         :ensure-require [{:ns \"…\" :as \"…\"}]}
        ...]

   Loaded into the registry under `(keyword (:name entry))`. The `:match`
   and `:rewrite` forms are EDN — read as plain Clojure data, not
   evaluated. They reach the `data-scan` interpreter unchanged.

   Idempotent: `register!` overwrites by key, so reloading the same EDN
   file is a no-op (only the latest definition wins)."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.cartography.recipes.core :as registry]
            [hive-spi.log.ports :as log]))

;; ============================================================================
;; Resource enumeration
;; ============================================================================

(def ^:const default-recipe-root
  "Classpath root for shipped EDN recipes."
  "carto/recipes")

(defn- list-classpath-edn-resources
  "Enumerate EDN resources under the given classpath dir.

   Walks the filesystem under each classpath entry that contains
   `<root-dir>/`. Returns a vec of absolute paths (file://) — the
   loader uses these to slurp + parse each file.

   Test-friendly: resources only resolve inside hive-knowledge's
   resources/ tree (no third-party leakage)."
  [root-dir]
  (let [root-url (io/resource root-dir)]
    (cond
      (nil? root-url)
      []

      (= "file" (.getProtocol root-url))
      (let [d (io/file (.toURI root-url))]
        (->> (file-seq d)
             (filter (fn [^java.io.File f]
                       (and (.isFile f)
                            (str/ends-with? (.getName f) ".edn"))))
             (mapv #(.getAbsolutePath ^java.io.File %))))

      :else
      (do (log/debug "loader: non-file classpath URL skipped" (str root-url))
          []))))

;; ============================================================================
;; EDN parsing → registration
;; ============================================================================

(defn- parse-edn-file
  "Read `path`, return the EDN value or nil on failure.

   `clojure.edn/read-string` is used — no eval, no class loading.
   `:match` and `:rewrite` forms come back as ordinary lists/symbols
   that the data-scan interpreter consumes as-is."
  [path]
  (r/rescue
   nil
   (edn/read-string (slurp path))))

(defn- valid-entry?
  "True iff the entry can be registered by `registry/register!`.
   The registry itself enforces (or :scan-fn :match) — we just sanity
   check `:name` and `:match` shapes here so the loader can log
   per-entry failures with file context."
  [entry]
  (and (map? entry)
       (string? (:name entry))
       (some? (:match entry))))

(defn register-entries!
  "Register each entry from `entries` via `registry/register!`. Returns
   `{:registered N :skipped [{:name :reason}]}`. Pure with respect to
   the entries vec (only the registry atom is mutated).

   Per-entry failures are isolated — one bad entry doesn't poison the
   batch. The skipped vec carries `:name` (or `\"<missing>\"`) and a
   short `:reason` so `loader-status!` can surface them."
  [entries]
  (reduce
   (fn [acc entry]
     (cond
       (not (valid-entry? entry))
       (update acc :skipped conj
               {:name   (or (:name entry) "<missing>")
                :reason "missing :name or :match"})

       :else
       (let [k (keyword (:name entry))
             res (r/rescue nil (registry/register! k entry))]
         (if res
           (update acc :registered inc)
           (update acc :skipped conj
                   {:name   (:name entry)
                    :reason "registry/register! threw"})))))
   {:registered 0 :skipped []}
   entries))

(defn load-edn-recipes!
  "Discover + register every EDN recipe under classpath `<root-dir>`
   (default `carto/recipes`). Returns a summary map suitable for
   logging:

       {:files     [\"…ttrack_port_clocks.edn\"]
        :registered N
        :skipped    [{:file :name :reason} …]}

   Idempotent: running twice keeps the registry state consistent."
  ([] (load-edn-recipes! default-recipe-root))
  ([root-dir]
   (let [paths (list-classpath-edn-resources root-dir)]
     (reduce
      (fn [acc path]
        (let [entries (parse-edn-file path)]
          (cond
            (nil? entries)
            (update acc :skipped conj
                    {:file path :name "<parse-failed>"
                     :reason "edn/read-string threw"})

            (not (sequential? entries))
            (update acc :skipped conj
                    {:file path :name "<malformed>"
                     :reason "top-level form must be a vector/seq"})

            :else
            (let [{:keys [registered skipped]}
                  (register-entries! entries)]
              (-> acc
                  (update :files conj path)
                  (update :registered + registered)
                  (update :skipped into
                          (mapv #(assoc % :file path) skipped)))))))
      {:files [] :registered 0 :skipped []}
      paths))))
