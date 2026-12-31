(ns hive-carto.candidate.image-safe-worker
  "Minimal fresh-JVM loader for image-unsafe candidate behavior checks."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.set :as set]))

(defn- portable-outcome
  [f input]
  (let [invocation
        (try
          {:value (apply f input)}
          (catch Throwable t
            {:throw (.getName (class t))}))]
    (if-let [throw-class (:throw invocation)]
      {:outcome/status :throw :outcome/class throw-class}
      (try
        (let [representation (pr-str (:value invocation))]
          (edn/read-string representation)
          {:outcome/status :returned :outcome/repr representation})
        (catch Throwable t
          {:outcome/status :unsupported
           :outcome/class (.getName (class (:value invocation)))
           :outcome/cause (.getName (class t))})))))

(defn- ns-form
  [path]
  (with-open [reader (java.io.PushbackReader. (io/reader path))]
    (read reader)))

(defn- required-namespaces
  [form]
  (let [clause (some #(when (and (seq? %) (= :require (first %))) %)
                     (drop 2 form))]
    (into #{}
          (keep (fn [spec]
                  (cond
                    (symbol? spec) spec
                    (and (vector? spec) (symbol? (first spec))) (first spec)
                    :else nil)))
          (rest clause))))

(defn- file-info
  [path]
  (let [form (ns-form path)]
    (when-not (and (seq? form) (= 'ns (first form)) (symbol? (second form)))
      (throw (ex-info "changed file has no readable ns form" {:file path})))
    {:namespace (second form)
     :requires (required-namespaces form)
     :file path}))

(defn- load-order
  [infos]
  (loop [remaining (into {} (map (juxt :namespace identity)) infos)
         order []]
    (if (empty? remaining)
      order
      (let [changed (set (keys remaining))
            ready (->> (vals remaining)
                       (filter #(empty? (set/intersection
                                         changed (:requires %))))
                       (sort-by (comp str :namespace))
                       vec)]
        (when (empty? ready)
          (throw (ex-info "changed namespace dependency cycle"
                          {:namespaces (vec (sort (map str changed)))})))
        (recur (apply dissoc remaining (map :namespace ready))
               (into order ready))))))

(defn- load-changed-files!
  [files]
  (let [ordered (load-order (mapv file-info files))]
    (doseq [{:keys [file]} ordered]
      (load-file file))
    (mapv :namespace ordered)))

(defn- callable-root
  [v]
  (when (and (var? v) (bound? v))
    (let [root @v]
      (when (ifn? root)
        root))))

(defn- relocated-root
  [qn changed-nses]
  (let [local-name (symbol (name (symbol qn)))
        matches (into []
                      (keep #(some-> (ns-resolve % local-name)
                                     callable-root))
                      changed-nses)]
    ;; A move keeps the local name but changes its namespace. Only use that
    ;; correspondence when the materialized image has one unambiguous target.
    (when (= 1 (count matches))
      (first matches))))

(defn- resolve-bindings
  [qns changed-nses]
  (into {}
        (keep
         (fn [qn]
           (try
             (when-let [root (or (some-> (requiring-resolve (symbol qn))
                                         callable-root)
                                 (relocated-root qn changed-nses))]
               [qn root])
             (catch Throwable _ nil))))
        qns))

(defn- observe-bindings
  [qns bindings samples-by-qn]
  (into {}
        (map
         (fn [qn]
           (let [f (get bindings qn)
                 samples (get samples-by-qn qn)]
             [qn
              (cond
                (not (ifn? f)) {:observation/status :unresolvable}
                (empty? samples) {:observation/status :no-samples}
                :else
                {:observation/status :observed
                 :observation/outcomes
                 (mapv #(portable-outcome f %) samples)})])))
        qns))

(defn- worker-response
  [{:keys [changed-files anchor-qns samples-by-qn]}]
  (try
    (let [changed-nses (load-changed-files! changed-files)]
      {:worker/status :ok
       :worker/observations
       (observe-bindings anchor-qns
                         (resolve-bindings anchor-qns changed-nses)
                         samples-by-qn)})
    (catch Throwable t
      {:worker/status :error
       :worker/error :load-or-observe-failed
       :worker/class (.getName (class t))
       :worker/message (ex-message t)})))

(defn -main
  [request-path response-path]
  (let [response
        (try
          (worker-response (edn/read-string (slurp request-path)))
          (catch Throwable t
            {:worker/status :error
             :worker/error :invalid-request
             :worker/class (.getName (class t))
             :worker/message (ex-message t)}))]
    (spit response-path (pr-str response))))
