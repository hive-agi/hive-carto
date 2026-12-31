;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.test-support.carto-sandbox
  "Declarative, disposable filesystem + git + Carto-slot fixtures.

   `run!` is the one test entrypoint: describe a primary tree, optional sibling
   roots, git state and whether to scratch-scan; supply one operation function;
   receive a data result after every filesystem root and the fixture-owned
   in-memory :carto slot have been torn down.

   The runtime port override is unconditional. Even in a host JVM, Carto slot
   reads/writes resolve to the fresh Datahike memory store, never the live slot."
  (:refer-clojure :exclude [run!])
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [hive-carto.cartography.scan.adapters :as scan-adapters]
            [hive-carto.cartography.scan.collect :as collect]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-carto.cartography.scan.edge :as scan-edge]
            [hive-carto.cartography.scan.edge-writer :as edge-writer]
            [hive-carto.cartography.scan.kondo-data :as kondo-data]
            [hive-carto.cartography.scan.paths :as scan-paths]
            [hive-carto.cartography.slots :as slots]
            [hive-carto.cartography.test-support.mem-slot :as mem-slot]
            [hive-carto.runtime.ports :as runtime-ports]
            [hive-test.sandbox :as sandbox]
            [malli.core :as m]))

(defn safe-relative-path?
  "True for a non-empty relative path with no traversal segment."
  [x]
  (and (string? x)
       (not (str/blank? x))
       (not (.isAbsolute (io/file x)))
       (not-any? #{"" "." ".."} (str/split x #"[\\/]+"))))

(def SafeRelativePath
  [:fn {:error/message "must be a safe relative path"} safe-relative-path?])

(def FileTree
  "Declarative relative path -> UTF-8 body; nil denotes an empty directory."
  [:map-of SafeRelativePath [:maybe :string]])

(def GitMode [:maybe [:enum :init :clean :dirty]])

(def RootSpec
  [:map {:closed true}
   [:tree {:optional true} FileTree]
   [:git {:optional true} GitMode]])

(def SandboxSpec
  [:and
   [:map {:closed true}
    [:tree {:optional true} FileTree]
    [:git {:optional true} GitMode]
    [:scan? {:optional true} :boolean]
    [:extra-roots {:optional true} [:map-of :keyword RootSpec]]]
   [:fn {:error/message ":primary is reserved for the primary root"}
    (fn [spec] (not (contains? (:extra-roots spec) :primary)))]])

(def GitSnapshot
  [:map {:closed true}
   [:mode GitMode]
   [:repository? :boolean]
   [:head? :boolean]
   [:clean? [:maybe :boolean]]
   [:status [:vector :string]]])

(def FixtureSnapshot
  [:map {:closed true}
   [:roots [:map-of :keyword :string]]
   [:trees [:map-of :keyword [:map-of :string :string]]]
   [:git [:map-of :keyword GitSnapshot]]
   [:slot-edge-count :int]])

(def ErrorData
  [:map {:closed true}
   [:phase :keyword]
   [:class :string]
   [:message :string]
   [:data [:maybe :map]]])

(def TeardownResult
  [:map {:closed true}
   [:roots-removed? :boolean]
   [:slot-released? :boolean]
   [:ports-restored? :boolean]])

(def OperationResult
  "Serializable harness outcome. Runtime handles never escape this boundary."
  [:map {:closed true}
   [:status [:enum :ok :error]]
   [:value :any]
   [:error [:maybe ErrorData]]
   [:scan :any]
   [:fixture [:maybe FixtureSnapshot]]
   [:teardown TeardownResult]])

(def RunOptions
  [:map {:closed true}
   [:scan-fn {:optional true} fn?]])

(defn operation-result?
  "Schema predicate for the data returned by `run!`."
  [x]
  (m/validate OperationResult x))

(defn canonical-tree
  "Canonical, byte-order-stable projection of a declarative file tree."
  [tree]
  (into (sorted-map) tree))

(defn- normalize-root [{:keys [tree git]}]
  {:tree (canonical-tree (or tree {}))
   :git  git})

(defn- normalize-spec [{:keys [tree git scan? extra-roots]}]
  {:tree        (canonical-tree (or tree {}))
   :git         git
   :scan?       (true? scan?)
   :extra-roots (into (sorted-map)
                      (map (fn [[k root]] [k (normalize-root root)]))
                      (or extra-roots {}))})

(defn- validate-spec! [spec]
  (when-not (m/validate SandboxSpec spec)
    (throw (ex-info "invalid Carto sandbox spec"
                    {:explain (m/explain SandboxSpec spec)})))
  (normalize-spec spec))

(defn- shell-result [dir & args]
  (apply shell/sh (concat ["git"] args [:dir dir])))

(defn- git! [dir & args]
  (let [{:keys [exit err] :as result} (apply shell-result dir args)]
    (when-not (zero? exit)
      (throw (ex-info "Carto sandbox git command failed"
                      {:dir dir :args (vec args) :exit exit :err err})))
    result))

(defn- prepare-git! [dir mode]
  (when mode
    (git! dir "init" "-q")
    (when (#{:clean :dirty} mode)
      (git! dir "config" "user.email" "carto-sandbox@example.invalid")
      (git! dir "config" "user.name" "Carto Sandbox")
      (git! dir "add" "-A")
      (git! dir "commit" "-q" "--allow-empty" "-m" "carto sandbox baseline"))
    (when (= :dirty mode)
      (spit (io/file dir ".carto-sandbox-dirty") "dirty\n"))))

(defn- git-snapshot [dir mode]
  (let [repository? (.isDirectory (io/file dir ".git"))]
    (if-not repository?
      {:mode mode :repository? false :head? false :clean? nil :status []}
      (let [status-result (shell-result dir "status" "--short")
            head-result   (shell-result dir "rev-parse" "--verify" "HEAD")
            lines         (->> (str/split-lines (:out status-result))
                               (remove str/blank?)
                               vec)]
        {:mode        mode
         :repository? true
         :head?       (zero? (:exit head-result))
         :clean?      (empty? lines)
         :status      lines}))))

(defn- relative-path [root file]
  (str (.relativize (.toPath (io/file root)) (.toPath ^java.io.File file))))

(defn- git-internal? [rel]
  (or (= ".git" rel) (str/starts-with? rel (str ".git" java.io.File/separator))))

(defn- snapshot-tree [root]
  (into (sorted-map)
        (comp
         (filter #(.isFile ^java.io.File %))
         (map (fn [file] [(relative-path root file) file]))
         (remove (fn [[rel _]] (git-internal? rel)))
         (map (fn [[rel file]] [rel (slurp file)])))
        (file-seq (io/file root))))

(defn- source-file? [file]
  (and (.isFile ^java.io.File file)
       (some #(str/ends-with? (.getName ^java.io.File file) %)
             [".clj" ".cljc" ".cljs"])))

(defn- source-files [root]
  (->> (file-seq (io/file root))
       (filter source-file?)
       (map #(.getAbsolutePath ^java.io.File %))
       sort
       vec))

(defn- entries-for-file [file var-defs]
  (let [outline    (scan-adapters/get-outline file)
        ns-name    (or (:ns outline) (:ns (first var-defs)))
        structural (when (and outline ns-name)
                     (collect/forms->entries (:forms outline) file ns-name))]
    (if ns-name
      (collect/merge-var-def-entries structural var-defs file ns-name)
      {})))

(defn scan-sandbox!
  "Scratch-scan the primary root with Carto's kondo, outline, identity and
   edge-writer components. Snippet entries stay in the returned value; call
   edges are written only to the fixture's in-memory :carto slot."
  [{:keys [root]}]
  (let [files      (source-files root)
        analysis   (kondo-data/resolve-for-files {:files files})
        var-defs   (or (:var-defs analysis) [])
        by-file    (group-by #(scan-paths/file-uri->path (:file %)) var-defs)
        entries    (reduce (fn [acc file]
                             (merge acc (entries-for-file file (get by-file file))))
                           {}
                           files)
        ids        (into (sorted-map)
                         (map (fn [qn] [qn (digest/generate-entry-id qn "carto-sandbox")]))
                         (keys entries))
        edges      (if (:error analysis)
                     []
                     (scan-edge/collect-call-edges (:call-graph analysis) ids))
        edge-write (edge-writer/stream-edges!
                    scan-adapters/resolve-edge-transact edges "carto-sandbox")]
    {:files      (mapv #(relative-path root (io/file %)) files)
     :entries    entries
     :ids        ids
     :analysis   (cond-> {:var-defs   (count var-defs)
                          :call-graph (count (:call-graph analysis))}
                   (:error analysis) (assoc :error (:error analysis)
                                            :message (:message analysis)))
     :edge-write edge-write}))

(defn- root-specs [spec]
  (into [[:primary (select-keys spec [:tree :git])]] (:extra-roots spec)))

(defn- materialize! [handles* [root-key {:keys [tree git]}]]
  (let [handle (sandbox/sandbox! tree {:prefix (str "carto-sandbox-" (name root-key) "-")})]
    (swap! handles* conj [root-key handle])
    (prepare-git! (:dir handle) git)
    handle))

(defn- roots-map [handles]
  (into (sorted-map) (map (fn [[k h]] [k (:dir h)])) handles))

(defn- slot-edge-count []
  (long
   (or (slots/query :carto
                    '[:find (count ?e) .
                      :where [?e :kg-edge/id ?id]])
       0)))

(defn- fixture-snapshot [handles spec]
  (let [roots (roots-map handles)]
    {:roots roots
     :trees (into (sorted-map)
                  (map (fn [[k root]] [k (snapshot-tree root)]))
                  roots)
     :git (into (sorted-map)
                (map (fn [[k root]]
                       [k (git-snapshot root
                                        (if (= :primary k)
                                          (:git spec)
                                          (get-in spec [:extra-roots k :git])))]))
                roots)
     :slot-edge-count (slot-edge-count)}))

(defn- error-data [phase throwable]
  {:phase   phase
   :class   (.getName (class throwable))
   :message (or (ex-message throwable) (str throwable))
   :data    (ex-data throwable)})

(defn- destroy-roots! [handles]
  (doseq [[_ handle] (reverse handles)]
    (sandbox/destroy! handle))
  (every? (fn [[_ handle]] (not (.exists (io/file (:dir handle))))) handles))

(defn run!
  "Materialize `spec`, optionally scratch-scan, call `(operation context)`, and
   return an OperationResult after unconditional teardown.

   Context keys: :root, :roots, :file, :files, :slot, :scan and :index.
   opts: {:scan-fn fn}; default `scan-sandbox!`."
  ([spec operation] (run! spec operation {}))
  ([spec operation {:keys [scan-fn] :or {scan-fn scan-sandbox!}}]
   (let [phase*       (atom :spec)
         handles*     (atom [])
         store*       (atom nil)
         normalized*  (atom nil)
         outcome*     (atom {:status :error :value nil :error nil :scan nil :fixture nil})
         before-ports (runtime-ports/snapshot)
         teardown*    (atom {:roots-removed? false
                             :slot-released? false
                             :ports-restored? false})]
     (try
       (let [spec (validate-spec! spec)]
         (reset! normalized* spec)
         (reset! phase* :materialize)
         (doseq [root-spec (root-specs spec)]
           (materialize! handles* root-spec))
         (let [handles @handles*
               primary (second (first handles))
               roots   (roots-map handles)
               store   (mem-slot/create!)]
           (reset! store* store)
           (runtime-ports/with-ports (mem-slot/port-map store)
             (let [base-context {:root  (:dir primary)
                                 :roots roots
                                 :file  (:file primary)
                                 :files (:paths primary)
                                 :slot  :carto}
                   _            (reset! phase* :scan)
                   scan-result  (when (:scan? spec) (scan-fn base-context))
                   context      (assoc base-context
                                       :scan scan-result
                                       :index (:entries scan-result))]
               (reset! phase* :operation)
               (let [value (operation context)]
                 (reset! phase* :snapshot)
                 (reset! outcome*
                         {:status  :ok
                          :value   value
                          :error   nil
                          :scan    scan-result
                          :fixture (fixture-snapshot handles spec)}))))))
       (catch Throwable throwable
         (let [fixture (when (and (seq @handles*) @store*)
                         (try
                           (runtime-ports/with-ports (mem-slot/port-map @store*)
                             (fixture-snapshot @handles* (or @normalized* {})))
                           (catch Throwable _ nil)))]
           (reset! outcome*
                   {:status  :error
                    :value   nil
                    :error   (error-data @phase* throwable)
                    :scan    (:scan @outcome*)
                    :fixture fixture})))
       (finally
         (let [slot-released?
               (try
                 (when @store* (mem-slot/destroy! @store*))
                 true
                 (catch Throwable _ false))
               roots-removed?
               (try
                 (destroy-roots! @handles*)
                 (catch Throwable _ false))]
           (reset! teardown*
                   {:roots-removed? roots-removed?
                    :slot-released? slot-released?
                    :ports-restored? (= before-ports (runtime-ports/snapshot))}))))
     (assoc @outcome* :teardown @teardown*))))

(m/=> canonical-tree [:=> [:cat FileTree] FileTree])
(m/=> operation-result? [:=> [:cat :any] :boolean])
(m/=> scan-sandbox! [:=> [:cat :map] :map])
(m/=> run!
      [:function
       [:=> [:cat SandboxSpec fn?] OperationResult]
       [:=> [:cat SandboxSpec fn? RunOptions] OperationResult]])
