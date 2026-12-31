(ns hive-carto.candidate.image-safe
  "Behavioral verification for source that cannot be reloaded safely in the
   serving JVM. The parent observes PRE functions, a fresh JVM observes POST
   functions from the materialized tree, and only EDN data crosses the seam."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-dsl.result :as r])
  (:import (java.io File)
           (java.nio.file Files Path)
           (java.nio.file.attribute FileAttribute)
           (java.util.concurrent TimeUnit)
           (java.util.regex Pattern)))

(def ^:private worker-main
  "hive-carto.candidate.image-safe-worker")

(def ^:private worker-timeout-ms 30000)
(def ^:private response-limit-bytes 1048576)

(defn- portable-outcome
  [f input]
  (let [invocation
        (try
          {:value (apply f input)}
          (catch Throwable t
            {:throw (.getName (class t))}))]
    (if-let [throw-class (:throw invocation)]
      {:outcome/status :throw
       :outcome/class throw-class}
      (try
        (let [representation (pr-str (:value invocation))]
          ;; Refuse values whose printed representation cannot cross an EDN
          ;; process boundary. They become explicit unsamplable evidence.
          (edn/read-string representation)
          {:outcome/status :returned
           :outcome/repr representation})
        (catch Throwable t
          {:outcome/status :unsupported
           :outcome/class (.getName (class (:value invocation)))
           :outcome/cause (.getName (class t))})))))

(defn- observe-bindings
  [qns bindings samples-by-qn]
  (into {}
        (map
         (fn [qn]
           (let [f (get bindings qn)
                 samples (get samples-by-qn qn)]
             [qn
              (cond
                (not (ifn? f))
                {:observation/status :unresolvable}

                (empty? samples)
                {:observation/status :no-samples}

                :else
                {:observation/status :observed
                 :observation/outcomes
                 (mapv #(portable-outcome f %) samples)})])))
        qns))

(defn- canonical-existing
  [path]
  (let [file (io/file path)]
    (when (.exists file)
      (.getCanonicalFile file))))

(defn- resolve-scoped-files
  [scope files]
  (if-let [^File root (canonical-existing scope)]
    (if-not (.isDirectory root)
      (r/err :behavior/image-safe-scope-invalid {:scope scope})
      (let [^Path root-path (.toPath root)
            resolved
            (mapv
             (fn [path]
               (let [file (io/file path)
                     file (if (.isAbsolute file)
                            file
                            (io/file root path))]
                 (canonical-existing file)))
             files)
            outside
            (keep-indexed
             (fn [idx ^File file]
               (when (or (nil? file)
                         (not (.startsWith (.toPath file) root-path)))
                 {:file/index idx :file/path (nth files idx)}))
             resolved)]
        (if (seq outside)
          (r/err :behavior/image-safe-files-outside-scope
                 {:scope (.getAbsolutePath root)
                  :outside (vec outside)})
          (r/ok {:scope-root (.getAbsolutePath root)
                 :changed-files (mapv #(.getAbsolutePath ^File %) resolved)}))))
    (r/err :behavior/image-safe-scope-missing {:scope scope})))

(defn- classpath-entry
  [path]
  (some-> path canonical-existing .getAbsolutePath))

(defn- worker-classpath
  [scope-root]
  (let [scope (io/file scope-root)
        scope-entries
        (keep classpath-entry
              [(io/file scope "src")
               (io/file scope "test")
               (io/file scope "dev")
               scope])
        current-entries
        (->> (str/split (or (System/getProperty "java.class.path") "")
                        (re-pattern (Pattern/quote File/pathSeparator)))
             (remove str/blank?)
             (keep classpath-entry))]
    (str/join File/pathSeparator
              (distinct (concat scope-entries current-entries)))))

(defn- temp-path
  [prefix suffix]
  (str (Files/createTempFile prefix suffix (make-array FileAttribute 0))))

(defn- delete-path!
  [path]
  (when path
    (r/rescue nil
              (Files/deleteIfExists (.toPath (io/file path))))))

(defn- captured-output
  [path]
  (r/rescue ""
            (let [text (slurp path)]
              (subs text 0 (min 4096 (count text))))))

(defn- read-response
  [path]
  (let [file (io/file path)]
    (cond
      (not (.isFile file))
      (r/err :behavior/image-safe-response-missing {:path path})

      (> (.length file) response-limit-bytes)
      (r/err :behavior/image-safe-response-too-large
             {:path path :limit-bytes response-limit-bytes})

      :else
      (r/try-effect* :behavior/image-safe-response-invalid
                     (edn/read-string (slurp file))))))

(defn run-worker!
  "Observe POST behavior in a fresh JVM. Request and response are EDN-only;
   process failure is a typed Result and never falls back to live reload."
  [{:keys [scope-root changed-files anchor-qns samples-by-qn]}]
  (let [request-path (temp-path "candidate-image-safe-request-" ".edn")
        response-path (temp-path "candidate-image-safe-response-" ".edn")
        output-path (temp-path "candidate-image-safe-output-" ".log")
        process (atom nil)]
    (try
      (spit request-path
            (pr-str {:changed-files changed-files
                     :anchor-qns (vec anchor-qns)
                     :samples-by-qn samples-by-qn}))
      ;; Prove the request is genuinely EDN before launching the boundary.
      (edn/read-string (slurp request-path))
      (let [command [(str (io/file (System/getProperty "java.home")
                                   "bin" "java"))
                     "-cp" (worker-classpath scope-root)
                     "clojure.main" "-m" worker-main
                     request-path response-path]
            builder (doto (ProcessBuilder. ^java.util.List command)
                      (.directory (io/file scope-root))
                      (.redirectErrorStream true)
                      (.redirectOutput (io/file output-path)))
            child (.start builder)]
        (reset! process child)
        (if-not (.waitFor child worker-timeout-ms TimeUnit/MILLISECONDS)
          (do
            (.destroyForcibly child)
            (r/err :behavior/image-safe-worker-timeout
                   {:timeout-ms worker-timeout-ms}))
          (let [exit (.exitValue child)
                response (read-response response-path)]
            (cond
              (not (zero? exit))
              (r/err :behavior/image-safe-worker-exit
                     {:exit exit :output (captured-output output-path)})

              (r/err? response)
              response

              (not= :ok (:worker/status (:ok response)))
              (r/err :behavior/image-safe-worker-refused
                     {:worker-response (:ok response)
                      :output (captured-output output-path)})

              :else
              (r/ok (:worker/observations (:ok response)))))))
      (catch Throwable t
        (r/err :behavior/image-safe-worker-threw
               {:class (.getName (class t))
                :message (ex-message t)
                :output (captured-output output-path)}))
      (finally
        (when-let [^Process child @process]
          (when (.isAlive child)
            (.destroyForcibly child)))
        (delete-path! request-path)
        (delete-path! response-path)
        (delete-path! output-path)))))

(defn- add-unsamplable
  [faults qn reason]
  (update faults :unsamplable conj {:qn qn :reason reason}))

(defn- compare-outcome
  [faults qn input pre post]
  (let [pre-status (:outcome/status pre)
        post-status (:outcome/status post)
        arity-class "clojure.lang.ArityException"]
    (cond
      (or (= :unsupported pre-status) (= :unsupported post-status))
      (add-unsamplable faults qn :non-edn-output)

      (and (= :returned pre-status) (= :returned post-status))
      (if (= (:outcome/repr pre) (:outcome/repr post))
        faults
        (update faults :divergences conj
                {:qn qn :input (vec input)
                 :pre-output (:outcome/repr pre)
                 :post-output (:outcome/repr post)}))

      (and (= :throw pre-status) (= :throw post-status)
           (= (:outcome/class pre) (:outcome/class post)))
      faults

      (or (= arity-class (:outcome/class pre))
          (= arity-class (:outcome/class post)))
      (update faults :arity-mismatches conj
              {:qn qn :input (vec input) :reason :arity-changed})

      :else
      (update faults :divergences conj
              {:qn qn :input (vec input)
               :pre-class (if (= :throw pre-status)
                            (:outcome/class pre) :ok)
               :post-class (if (= :throw post-status)
                             (:outcome/class post) :ok)}))))

(defn classify-observations
  "Pure classification of PRE and fresh-JVM POST observations."
  [qns samples-by-qn pre-observations post-observations]
  (let [faults
        (reduce
         (fn [faults qn]
           (let [pre (get pre-observations qn)
                 post (get post-observations qn)
                 samples (get samples-by-qn qn)]
             (cond
               (= :unresolvable (:observation/status pre))
               (add-unsamplable faults qn :var-not-resolvable)

               (= :no-samples (:observation/status pre))
               (add-unsamplable faults qn :no-samples-supplied)

               (not= :observed (:observation/status post))
               (add-unsamplable faults qn :post-var-not-resolvable)

               (not= (count (:observation/outcomes pre))
                     (count (:observation/outcomes post)))
               (add-unsamplable faults qn :observation-count-mismatch)

               :else
               (reduce (fn [acc [input pre-out post-out]]
                         (compare-outcome acc qn input pre-out post-out))
                       faults
                       (map vector samples
                            (:observation/outcomes pre)
                            (:observation/outcomes post))))))
         {:divergences [] :arity-mismatches [] :unsamplable []}
         qns)
        faults (update faults :unsamplable #(vec (distinct %)))
        samples-run (reduce + 0 (map #(count (get samples-by-qn %)) qns))
        base {:behavior/isolation :fresh-jvm
              :forms-checked (count qns)
              :samples-run samples-run
              :unsamplable (:unsamplable faults)}]
    (if (and (empty? (:divergences faults))
             (empty? (:arity-mismatches faults)))
      (r/ok (assoc base :behavior-equivalent? true))
      (r/err :behavior/divergent
             (assoc base
                    :behavior-equivalent? false
                    :divergences (:divergences faults)
                    :arity-mismatches (:arity-mismatches faults))))))

(defn- worker-abstention
  [qns samples-by-qn worker-error]
  (r/ok {:behavior/isolation :fresh-jvm
         :behavior-equivalent? true
         :forms-checked (count qns)
         :samples-run (reduce + 0 (map #(count (get samples-by-qn %)) qns))
         :unsamplable
         (mapv (fn [qn]
                 {:qn qn :reason :isolated-worker-failed})
               qns)
         :worker-error worker-error}))

(defn verify!
  "Compare captured PRE bindings with POST bindings loaded only in a fresh JVM.
   Infrastructure refusal becomes loud unsamplable evidence, never green proof
   and never a fallback reload in the caller's image."
  [{:keys [scope anchor-qns pre-bindings samples-by-qn changed-files]}]
  (let [qns (vec (sort anchor-qns))
        samples-by-qn (or samples-by-qn {})
        pre-observations (observe-bindings qns pre-bindings samples-by-qn)
        scoped (resolve-scoped-files scope (vec changed-files))]
    (if (r/err? scoped)
      (worker-abstention qns samples-by-qn scoped)
      (let [{:keys [scope-root changed-files]} (:ok scoped)
            worker
            (run-worker! {:scope-root scope-root
                          :changed-files changed-files
                          :anchor-qns qns
                          :samples-by-qn samples-by-qn})]
        (if (r/err? worker)
          (worker-abstention qns samples-by-qn worker)
          (classify-observations qns samples-by-qn
                                 pre-observations (:ok worker)))))))
