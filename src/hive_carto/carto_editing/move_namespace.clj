;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.move-namespace
  "Namespace-level move operation for Carto.

   Moves a whole Clojure namespace as data:
   - resolves source ns -> file
   - rewrites the moved file's `(ns ...)` declaration
   - rewrites project-wide requires from old ns to new ns
   - rewrites fully-qualified symbols `old.ns/name` to `new.ns/name`
   - writes the target file and removes the old file with rollback"
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-dsl.result :as r]
            [hive-shape.fs.source-exts :as ext]
            [hive-shape.fs.ops :as file-ops]
            [hive-shape.validate :as validate]
            [rewrite-clj.zip :as z]
            [hive-system.fs.core :as sys-fs]
            [hive-system.protocols :as sys-proto]
            [hive-carto.carto-editing.ns-form :as ns-form]))

(def ^:private absent ::absent)

(defprotocol NamespaceMoveFilesystem
  (fs-exists? [this path]
    "Return true when path exists.")
  (fs-directory? [this path]
    "Return true when path is a directory.")
  (fs-regular-file? [this path]
    "Return true when path is a regular file.")
  (fs-absolute? [this path]
    "Return true when path is absolute.")
  (fs-absolute-path [this path]
    "Return absolute path string for path.")
  (fs-children [this path]
    "Return immediate child paths.")
  (fs-read [this path]
    "Read path as text.")
  (fs-write! [this path source]
    "Write source text to path.")
  (fs-delete! [this path]
    "Delete path.")
  (fs-make-parents! [this path]
    "Create parent directories for path."))

(defn- result-value
  [result fallback]
  (if (and (map? result) (contains? result :ok))
    (:ok result)
    fallback))

(defrecord JvmNamespaceMoveFilesystem [path-query]
  NamespaceMoveFilesystem
  (fs-exists? [_ path]
    (boolean (result-value (sys-proto/path-exists? path-query path) false)))
  (fs-directory? [_ path]
    (boolean (result-value (sys-proto/path-directory? path-query path) false)))
  (fs-regular-file? [_ path]
    (boolean (result-value (sys-proto/path-file? path-query path) false)))
  (fs-absolute? [_ path]
    (boolean (result-value (sys-proto/path-absolute? path-query path) false)))
  (fs-absolute-path [_ path]
    (.getAbsolutePath (io/file path)))
  (fs-children [_ path]
    (result-value (sys-proto/path-children path-query path {:filter :all}) []))
  (fs-read [_ path]
    (slurp path))
  (fs-write! [_ path source]
    (fg/guarded-write! path source))
  (fs-delete! [_ path]
    (fg/guarded-delete! path))
  (fs-make-parents! [_ path]
    (io/make-parents path)))

(defn default-filesystem []
  (->JvmNamespaceMoveFilesystem (sys-fs/make-path-query)))

(defn- files-under
  [fs path]
  (cond
    (fs-regular-file? fs path)
    [path]

    (fs-directory? fs path)
    (mapcat #(files-under fs %) (fs-children fs path))

    :else
    []))

(defn ns->path
  "Convert `foo.bar-baz` to `foo/bar_baz`."
  [ns-str]
  (-> ns-str
      (str/replace "." "/")
      (str/replace "-" "_")))

(defn conventional-file
  [project-dir ns-str]
  (str project-dir "/src/" (ns->path ns-str) ".clj"))

(defn target-file
  ([params]
   (target-file (or (:filesystem params) (default-filesystem)) params))
  ([fs {:keys [project-dir target-ns target-file]}]
   (cond
     (str/blank? target-file) (conventional-file project-dir target-ns)
     (fs-absolute? fs target-file) target-file
     :else (str project-dir "/" target-file))))

(defn clojure-source-file?
  [^java.io.File f]
  (and (.isFile f)
       (ext/clojure-syntax-ext? (.getName f))))

(defn project-files
  "Return all Clojure source files under the project's discovered source roots."
  ([project-dir]
   (project-files (default-filesystem) project-dir))
  ([fs project-dir]
   (let [roots (file-ops/discover-source-roots project-dir)]
     (->> roots
          (map #(str project-dir "/" %))
          (filter #(fs-exists? fs %))
          (mapcat #(files-under fs %))
          (filter #(and (fs-regular-file? fs %)
                        (ext/clojure-syntax-ext? (.getName (io/file %)))))
          (map #(fs-absolute-path fs %))
          distinct
          vec))))

(defn rewrite-ns-declaration
  "Pure source transform: `(ns old.ns ...)` -> `(ns new.ns ...)`, the ns form
   found by `ns-form/locate-ns-form` (beneath reader metadata too)."
  [source old-ns new-ns]
  (or
   (r/rescue
    {:source source :changed? false :error "rewrite-ns-declaration threw"}
    (let [ns-loc   (ns-form/locate-ns-form source)
          name-loc (some-> ns-loc z/down z/right)
          current  (some-> name-loc z/sexpr str)]
      (cond
        (nil? ns-loc)
        {:source source :changed? false :error "No ns form found"}

        (not= old-ns current)
        {:source source :changed? false
         :error (str "Expected ns " old-ns ", found " current)}

        :else
        {:source   (z/root-string
                    (z/replace name-loc (z/node (z/of-string new-ns))))
         :changed? true})))
   {:source source :changed? false :error "rewrite-ns-declaration failed"}))

(defn rename-require-source
  [source old-ns new-ns]
  (let [res (validate/ns-edit {:source source
                               :op :rename-require
                               :ns old-ns
                               :new-ns new-ns})]
    (cond
      (:new-content res)
      {:source (:new-content res) :changed? (boolean (:changed? res))}

      ;; No require clause or no old-ns require is a legal no-op for a
      ;; project-wide rewrite pass.
      (:error res)
      {:source source :changed? false}

      :else
      {:source source :changed? false})))

(defn- qualified-symbol-from-old-ns?
  [old-ns zloc]
  (and (= :token (z/tag zloc))
       (let [s (r/rescue nil (z/sexpr zloc))]
         (and (symbol? s)
              (= old-ns (namespace s))))))

(defn rewrite-qualified-symbols
  "Pure source transform: `old.ns/name` tokens -> `new.ns/name` tokens."
  [source old-ns new-ns]
  (let [counter (atom 0)]
    (or
     (r/rescue
      {:source source :changed? false :replacements 0}
      (let [root  (z/of-string* source {:track-position? true})
            final (z/postwalk
                   root
                   #(qualified-symbol-from-old-ns? old-ns %)
                   (fn [zloc]
                     (let [s (z/sexpr zloc)]
                       (swap! counter inc)
                       (z/replace zloc
                                  (z/node
                                   (z/of-string
                                    (str new-ns "/" (name s))))))))]
        {:source       (z/root-string final)
         :changed?     (pos? @counter)
         :replacements @counter}))
     {:source source :changed? false :replacements 0})))

(defn rewrite-reference-source
  "Rewrite one non-moved file for the namespace move."
  [source old-ns new-ns]
  (let [r1 (rename-require-source source old-ns new-ns)
        r2 (rewrite-qualified-symbols (:source r1) old-ns new-ns)]
    {:source (:source r2)
     :changed? (or (:changed? r1) (:changed? r2))
     :qualified-replacements (:replacements r2)}))

(defn rewrite-moved-source
  [source old-ns new-ns]
  (let [r1 (rewrite-ns-declaration source old-ns new-ns)]
    (if (:error r1)
      r1
      (let [r2 (rewrite-qualified-symbols (:source r1) old-ns new-ns)]
        {:source (:source r2)
         :changed? (or (:changed? r1) (:changed? r2))
         :qualified-replacements (:replacements r2)}))))

(defn snapshot-files
  ([paths]
   (snapshot-files (default-filesystem) paths))
  ([fs paths]
   (into {}
         (map (fn [p]
                [p (if (fs-exists? fs p)
                     (fs-read fs p)
                     absent)]))
         (distinct paths))))

(defn restore-files!
  ([snapshot]
   (restore-files! (default-filesystem) snapshot))
  ([fs snapshot]
   (reduce-kv
    (fn [ok? path content]
      (let [this-ok?
            (r/rescue false
              (if (= absent content)
                (when (fs-exists? fs path)
                  (fs-delete! fs path))
                (do (fs-make-parents! fs path)
                    (fs-write! fs path content)))
              true)]
        (and ok? this-ok?)))
    true
    snapshot)))

(defn plan-move-namespace
  "Plan a namespace move. Returns {:ok plan} or {:error ...}."
  [{:keys [source-ns target-ns project-dir filesystem] :as params}]
  (cond
    (str/blank? source-ns)
    {:error "Provide 'source-ns' - namespace to move"}

    (str/blank? target-ns)
    {:error "Provide 'target-ns' - destination namespace"}

    (str/blank? project-dir)
    {:error "Provide 'project-dir' - absolute project directory"}

    (= source-ns target-ns)
    {:error "source-ns and target-ns are identical"}

    :else
    (let [fs           (or filesystem (default-filesystem))
          source-file  (file-ops/resolve-ns-to-file source-ns project-dir)
          target-file  (target-file fs (assoc params :project-dir project-dir))
          source-file' (when source-file (fs-absolute-path fs source-file))
          target-file' (when target-file (fs-absolute-path fs target-file))]
      (cond
        (nil? source-file')
        {:error (str "Could not resolve source namespace " source-ns)}

        (and (not= source-file' target-file')
             (fs-exists? fs target-file'))
        {:error (str "Target file already exists: " target-file')}

        :else
        (let [moved (rewrite-moved-source (fs-read fs source-file') source-ns target-ns)]
          (if (:error moved)
            {:error (:error moved)}
            (let [files (project-files fs project-dir)
                  ref-edits
                  (->> files
                       (remove #{source-file'})
                       (keep (fn [f]
                               (let [source (fs-read fs f)
                                     edit   (rewrite-reference-source
                                             source source-ns target-ns)]
                                 (when (:changed? edit)
                                   {:file f
                                    :source (:source edit)
                                    :qualified-replacements
                                    (:qualified-replacements edit)}))))
                       vec)
                  operations
                  (cond-> [{:op :move-file
                            :from source-file'
                            :to target-file'}
                           {:op :rewrite-ns
                            :file target-file'
                            :from source-ns
                            :to target-ns}]
                    (seq ref-edits)
                    (into (mapv (fn [{:keys [file qualified-replacements]}]
                                  {:op :rewrite-references
                                   :file file
                                   :qualified-replacements
                                   qualified-replacements})
                                ref-edits)))]
              {:ok {:source-ns source-ns
                    :target-ns target-ns
                    :project-dir project-dir
                    :source-file source-file'
                    :target-file target-file'
                    :target-source (:source moved)
                    :reference-edits ref-edits
                    :operations operations
                    :filesystem fs
                    :changed-files (vec (distinct
                                         (concat [source-file' target-file']
                                                 (map :file ref-edits))))}})))))))

(defn apply-plan!
  ([plan]
   (apply-plan! (or (:filesystem plan) (default-filesystem)) plan))
  ([fs {:keys [source-file target-file target-source reference-edits changed-files]}]
   (let [snapshot (snapshot-files fs changed-files)]
     (try
       (fs-make-parents! fs target-file)
       (fs-write! fs target-file target-source)
       (doseq [{:keys [file source]} reference-edits]
         (fs-write! fs file source))
       (when (not= source-file target-file)
         (fs-delete! fs source-file))
       {:ok {:changed-files changed-files
             :source-file source-file
             :target-file target-file
             :reference-files (mapv :file reference-edits)}}
       (catch Throwable t
         (let [rollback-ok? (restore-files! fs snapshot)]
           {:error :rollback
            :message (ex-message t)
            :rollback-ok? rollback-ok?}))))))

(defn move-namespace
  "Plan or apply a whole-namespace move.

   Params:
     :source-ns   old namespace
     :target-ns   new namespace
     :project-dir absolute project dir
     :target-file optional explicit target file
     :preview?    when true, returns the plan without writes"
  [{:keys [preview?] :as params}]
  (let [planned (plan-move-namespace params)]
    (if-let [plan (:ok planned)]
      (if preview?
        {:ok (-> plan
                 (dissoc :target-source :reference-edits :filesystem)
                 (assoc :preview? true))}
        (let [applied (apply-plan! plan)]
          (if (:ok applied)
            {:ok (merge (select-keys plan [:source-ns :target-ns :operations])
                        (:ok applied))}
            applied)))
      planned)))