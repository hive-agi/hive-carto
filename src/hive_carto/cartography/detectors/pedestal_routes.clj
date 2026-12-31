;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.pedestal-routes
  "Read mounted Pedestal mutation routes from an explicit source snapshot."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.tools.reader :as reader]
            [clojure.tools.reader.reader-types :as rt]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-carto.cartography.scope-path :as scope-path]
            [hive-carto.cartography.source-forms :as source-forms])
  (:import [java.nio.file Files]))

(def ^:private mutation-methods #{:post :put :patch :delete})
(def ^:private read-methods #{:get :head :options})

(defn- namespace-info [{:keys [file text] :as source}]
  (when-let [diagnostic (source-forms/read-diagnostic text)]
    (throw (ex-info "Could not read route source" (assoc diagnostic :file file))))
  (let [[op ns-name & clauses]
        (binding [reader/*read-eval* false]
          (reader/read (rt/indexing-push-back-reader text 1)))]
    (when-not (and (= 'ns op) (symbol? ns-name))
      (throw (ex-info "Route source requires an ns declaration" {:file file})))
    (let [requires (for [clause (filter seq? clauses)
                         :when (= :require (first clause))
                         [target & opts] (filter vector? (rest clause))]
                     [target (into {} (map vec) (partition 2 opts))])
          aliases (into {} (keep (fn [[ns-name opts]]
                                   (when-let [alias (or (:as opts) (:as-alias opts))]
                                     [alias ns-name])))
                        requires)
          referred (into {}
                         (mapcat (fn [[ns-name opts]]
                                   (for [id (filter symbol? (when (sequential? (:refer opts))
                                                               (:refer opts)))]
                                     [id (symbol (str ns-name) (name id))])))
                         requires)
          forms (binding [reader/*alias-map* aliases
                          reader/*read-eval* false
                          reader/*data-readers* {}
                          reader/*default-data-reader-fn* tagged-literal]
                  (let [input (rt/source-logging-push-back-reader text 1)
                        eof (Object.)
                        opts {:eof eof :read-cond :allow :features source-forms/default-features}]
                    (try
                      (loop [forms []]
                        (let [form (reader/read opts input)]
                          (if (identical? eof form) forms (recur (conj forms form)))))
                      (catch Exception error
                        (throw (ex-info "Could not read route source" {:file file} error))))))]
      {:namespace ns-name :aliases aliases :referred referred
       :file file :sha256 (:sha256 source) :forms forms})))

(defn- definitions [sources]
  (reduce (fn [index [qn entry]]
            (when (contains? index qn)
              (throw (ex-info "Duplicate route source definition" {:definition qn})))
            (assoc index qn entry))
          {}
          (for [{:keys [namespace forms] :as source} (map namespace-info sources)
                [op id :as form] (filter seq? forms)
                :when (and (#{'def 'defn 'defn- 'clojure.core/defn} op) (symbol? id))]
            [(symbol (str namespace) (name id))
             (assoc (dissoc source :forms) :form form)])))

(defn- qualified [{:keys [namespace aliases referred locals definitions]} id]
  (when (and (symbol? id) (not (contains? locals id)))
    (if-let [prefix (clojure.core/namespace id)]
      (symbol (str (get aliases (symbol prefix) prefix)) (name id))
      (let [local (symbol (str namespace) (name id))]
        (or (get referred id) (when (contains? definitions local) local)
            (symbol "clojure.core" (name id)))))))

(defn- location [{:keys [file sha256 form table]} node]
  {:file file :line (or (:line (meta node)) (:line (meta form)) 1)
   :sha256 sha256 :table table})

(defn- diagnostic [ctx node reason]
  {:unresolved (assoc (location ctx node) :reason reason)})

(defn- core-call? [ids operation]
  (and (symbol? operation)
       (contains? #{nil "clojure.core"} (namespace operation))
       (contains? ids (symbol (name operation)))))

(defn- named-handler [ctx chain]
  (let [tail (cond
               (vector? chain) (peek chain)
               (and (seq? chain) (= 'clojure.core/conj (qualified ctx (first chain)))) (last chain)
               :else chain)
        qn (qualified ctx (if (seq? tail) (first tail) tail))]
    (when (and qn (not= "clojure.core" (namespace qn))) qn)))

(defn- route-row [ctx [path method chain & options :as route]]
  (if-let [handler (named-handler ctx chain)]
    [{:route {:method method :path path :handler handler
              :route-name (some (fn [[k v]] (when (= :route-name k) v))
                                (partition 2 options))
              :source (location ctx route)}}]
    [(update (diagnostic ctx route :unresolved-handler) :unresolved assoc
             :method method :path path)]))

(defn- method-filter [ctx predicate]
  (let [[function args test] (when (seq? predicate) predicate)
        [equal method lookup] (when (seq? test) test)
        [accessor read-route] (when (seq? lookup) lookup)]
    (when (and (core-call? #{'fn 'fn*} function) (= 3 (count predicate))
               (vector? args) (= 1 (count args)) (symbol? (first args))
               (= 'clojure.core/= (qualified ctx equal)) (= 3 (count test)) (keyword? method)
               (= 'clojure.core/second (qualified ctx accessor)) (= 2 (count lookup))
               (= (first args) read-route))
      method)))

(defn- function-body [form]
  (let [[params & forms] (drop-while #(or (string? %) (map? %)) (drop 2 form))]
    (when (and (vector? params) (every? symbol? params) (not-any? #{'&} params))
      [params (last forms)])))

(defn- bound [ctx bindings]
  (reduce (fn [scope [id value]]
            (assoc-in scope [:locals id] [scope value]))
          ctx
          bindings))

(declare expand)

(defn- expand-table [ctx qn args call]
  (let [{form :form :as definition} (get (:definitions ctx) qn)]
    (cond
      (nil? definition) [(diagnostic ctx call :unknown-route-builder)]
      (contains? (:active ctx) qn) [(diagnostic ctx call :recursive-route-builder)]
      :else
      (let [inside (merge ctx definition {:table qn :locals {} :active (conj (:active ctx) qn)})]
        (if (= 'def (first form))
          (expand inside (last form))
          (let [[params body] (function-body form)]
            (if (and params (= (count params) (count args)))
              (expand (assoc inside :locals (zipmap params (map #(vector ctx %) args))) body)
              [(diagnostic inside form :unsupported-route-builder)])))))))

(defn- expands-preflight? [{:keys [definitions] :as ctx} xform]
  (let [[op lambda] (when (seq? xform) xform)
        [function params call-form] (when (seq? lambda) lambda)
        [call passed-path] (when (seq? call-form) call-form)
        [declared-params route] (some-> (get definitions (qualified ctx call)) :form function-body)]
    ;; A mapper that always produces OPTIONS cannot add to the mutation catalog.
    (and (= 'clojure.core/map (qualified ctx op)) (= 2 (count xform))
         (core-call? #{'fn 'fn*} function) (= 3 (count lambda))
         (vector? params) (= 1 (count params)) (symbol? (first params))
         (= (first params) passed-path)
         (vector? route) (= :options (second route)) (= (first declared-params) (first route)))))

(defn- call-shape? [ctx operation argument-count form]
  (and (seq? form)
       (= (inc argument-count) (count form))
       (= operation (qualified ctx (first form)))))

(defn- handler-preserved? [ctx chain form]
  (or (= chain form)
      (and (seq? form)
           (<= 3 (count form))
           (= 'clojure.core/conj (qualified ctx (first form)))
           (let [initial (second form)
                 terminal (last form)]
             (and (call-shape? ctx 'clojure.core/pop 1 initial)
                  (= chain (second initial))
                  (call-shape? ctx 'clojure.core/peek 1 terminal)
                  (= chain (second terminal)))))))

(defn- tuple-preserved? [ctx [path method chain tail :as fields] form]
  (cond
    (call-shape? ctx 'clojure.core/if 3 form)
    (and (tuple-preserved? ctx fields (nth form 2))
         (tuple-preserved? ctx fields (nth form 3)))

    (call-shape? ctx 'clojure.core/into 2 form)
    (let [[_ prefix extras] form]
      (and (= tail extras)
           (vector? prefix) (= 3 (count prefix))
           (= path (first prefix)) (= method (second prefix))
           (handler-preserved? ctx chain (peek prefix))))

    :else false))

(defn- preserves-route-tuples? [ctx xform]
  (when (call-shape? ctx 'clojure.core/map 1 xform)
    (let [lambda (second xform)
          [operator params body] (when (seq? lambda) lambda)
          tuple (when (and (vector? params) (= 1 (count params))) (first params))]
      (when (and (core-call? #{'fn 'fn*} operator) (= 3 (count lambda))
                 (not (contains? (:locals ctx) operator))
                 (vector? tuple) (= 5 (count tuple)))
        (let [[path method chain amp tail] tuple
              fields [path method chain tail]]
          (and (= '& amp) (every? symbol? fields) (= 4 (count (set fields)))
               ;; Both branches preserve the route key, the last interceptor,
               ;; and the route options. Intermediate interceptors can change.
               (tuple-preserved? (update ctx :locals into (zipmap fields (repeat nil)))
                                 fields body)))))))

(defn- expand-expression [ctx [operator & args :as form]]
  (let [op (qualified ctx operator)]
    (case op
      (clojure.core/let clojure.core/let*)
      (expand (bound ctx (partition 2 (first args))) (last args))

      (clojure.core/set clojure.core/vec io.pedestal.http.route/expand-routes)
      (expand ctx (first args))

      (clojure.set/union clojure.core/concat clojure.core/vector clojure.core/hash-set)
      (mapcat #(expand ctx %) args)

      clojure.core/remove
      (if-let [removed (and (= 2 (count args)) (method-filter ctx (first args)))]
        (remove #(= removed (get-in % [:route :method])) (expand ctx (second args)))
        [(diagnostic ctx form :unknown-route-filter)])

      clojure.core/into
      (let [[base xform input] args
            routes (expand ctx base)]
        (case (count args)
          2 (concat routes (expand ctx xform))
          3 (cond
              (expands-preflight? ctx xform) routes
              (and (or (vector? base) (set? base)) (preserves-route-tuples? ctx xform))
              (concat routes (expand ctx input))
              :else (conj (vec routes) (diagnostic ctx form :unknown-route-transducer)))
          [(diagnostic ctx form :unsupported-route-expression)]))

      (expand-table ctx op args form))))

(defn- expand [ctx node]
  (cond
    (nil? node) []
    (and (vector? node) (string? (first node)) (str/starts-with? (first node) "/"))
    (cond
      (read-methods (second node)) []
      (mutation-methods (second node)) (route-row ctx node)
      :else [(update (diagnostic ctx node :unknown-route-method) :unresolved assoc
                     :path (first node))])
    (or (vector? node) (set? node)) (mapcat #(expand ctx %) node)
    (contains? (:locals ctx) node)
    (let [[outer value] (get (:locals ctx) node)]
      (expand (assoc outer :active (:active ctx)) value))
    (symbol? node) (expand-table ctx (qualified ctx node) [] node)
    (seq? node) (expand-expression ctx node)
    :else [(diagnostic ctx node :unsupported-route-expression)]))

(defn mounted-mutations
  "Project mutating routes reachable from the named mount. Each source carries
   its exact bytes' SHA-256, absolute file name and decoded text."
  [sources mount]
  (let [index (definitions sources)
        {form :form :as definition} (get index mount)]
    (when-not definition
      (throw (ex-info "Unknown Pedestal mount" {:mount mount})))
    (let [[params body] (function-body form)]
      (when-not params
        (throw (ex-info "Expected a single-arity Pedestal mount function" {:mount mount})))
      (let [ctx (merge definition {:definitions index :table mount :active #{mount}})
            locals (zipmap params (repeat [ctx ::opaque-parameter]))
            rows (expand (assoc ctx :locals locals) body)]
        {:routes (->> rows (keep :route) distinct
                      (sort-by (juxt :path :method :handler (comp :line :source))) vec)
         :unresolved (->> rows (keep :unresolved) distinct (sort-by (juxt :file :line :reason)) vec)}))))

(defn- read-source [root relative]
  (when (or (not (string? relative)) (str/blank? relative)
            (.isAbsolute (io/file relative)))
    (throw (ex-info "Expected a scope-relative route source path" {:path relative})))
  (let [file (scope-path/real-path (io/file root relative))]
    (when-not (and (scope-path/path-under? file root) (.isFile (io/file file)))
      (throw (ex-info "Route source must be a file inside the scope" {:path relative})))
    (let [text (Files/readString (.toPath (io/file file)))]
      {:file file :text text :sha256 (digest/sha256 text)})))

(defn mutations-in-files
  "Read each selected UTF-8 file once and report mounted mutations and gaps."
  [root paths mount]
  (when-not (and (sequential? paths) (seq paths) (= (count paths) (count (set paths))))
    (throw (ex-info "Expected unique scope-relative route sources" {})))
  (let [root (scope-path/real-path root)
        snapshots (mapv #(read-source root %) paths)]
    (assoc (mounted-mutations snapshots mount)
           :sources (mapv #(select-keys % [:file :sha256]) snapshots))))
