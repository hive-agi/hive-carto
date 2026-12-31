;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.scope-files-reference
  "Reference copy of `discovery/scope-files` and the ignore-verdict cache it
   calls, kept verbatim so a test can compare the current implementation
   against it on arbitrary inputs."
  (:require [clojure.core.cache.wrapped :as cw]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [hive-cache.core :as cache-core]
            [hive-dsl.result :as r]))

(defn scope-file?
  [path ignored boundaries]
  (let [p (str/replace (str path) "\\" "/")]
    (and (not (contains? ignored p))
         (not-any? (fn [boundary]
                     (let [b (str/replace (str boundary) "\\" "/")]
                       (or (= p b) (str/starts-with? p (str b "/")))))
                   boundaries))))

(defn- nul-fields [s]
  (into #{}
        (remove str/blank?)
        (enumeration-seq (java.util.StringTokenizer. (str s) "\u0000"))))

(defn git-ignored [root rel-paths]
  (if (empty? rel-paths)
    (r/ok #{})
    (let [{:keys [exit out err]}
          (r/rescue {:exit -1 :out "" :err "git could not be run"}
            (shell/sh "git" "-C" (str root) "check-ignore" "-z" "--stdin"
                      :in (str/join "\u0000" rel-paths)))]
      (case exit
        0 (r/ok (nul-fields out))
        1 (r/ok #{})
        (r/err :universe/oracle-unavailable
               {:root (str root) :exit exit :message (str/trim (str err))})))))

(def ^:private verdicts-per-root-cap 50000)

(defn- file-stamp [^java.io.File f]
  (r/rescue nil
    (let [p    (.toPath f)
          opts (make-array java.nio.file.LinkOption 0)]
      (when (java.nio.file.Files/exists p opts)
        [(.to (java.nio.file.Files/getLastModifiedTime p opts)
              java.util.concurrent.TimeUnit/NANOSECONDS)
         (java.nio.file.Files/size p)]))))

(defn- git-layout [root]
  (r/rescue nil
    (loop [^java.io.File dir (.getCanonicalFile (java.io.File. (str root)))]
      (when dir
        (let [dot (java.io.File. dir ".git")]
          (cond
            (.isDirectory dot)
            {:top dir :git-dir dot :common-dir dot}

            (.isFile dot)
            (let [line (str/trim (slurp dot))
                  gd   (when (str/starts-with? line "gitdir:")
                         (let [f (java.io.File. (str/trim (subs line 7)))]
                           (if (.isAbsolute f) f (java.io.File. dir (str f)))))
                  cd   (when gd
                         (let [c (java.io.File. ^java.io.File gd "commondir")]
                           (if (.isFile c)
                             (let [f (java.io.File. (str/trim (slurp c)))]
                               (if (.isAbsolute f) f (java.io.File. ^java.io.File gd (str f))))
                             gd)))]
              (when gd {:top dir :git-dir gd :common-dir cd}))

            :else (recur (.getParentFile dir))))))))

(defn- global-stamp-files [root {:keys [^java.io.File top git-dir common-dir]}]
  (let [home  (System/getProperty "user.home")
        xdg   (or (System/getenv "XDG_CONFIG_HOME") (str home "/.config"))
        stop  (.getParentFile top)
        above (loop [^java.io.File d (.getCanonicalFile (java.io.File. (str root))) acc []]
                (if (or (nil? d) (= d stop))
                  acc
                  (recur (.getParentFile d) (conj acc (java.io.File. d ".gitignore")))))]
    (into [(java.io.File. ^java.io.File git-dir "HEAD")
           (java.io.File. ^java.io.File git-dir "index")
           (java.io.File. ^java.io.File common-dir "info/exclude")
           (java.io.File. ^java.io.File common-dir "config")
           (java.io.File. ^java.io.File common-dir "worktrees")
           (java.io.File. (str xdg "/git/ignore"))
           (java.io.File. (str home "/.gitconfig"))]
          above)))

(defn- dir-stamp-files [root rel]
  (loop [ps (butlast (str/split (str rel) #"/")) prefix "" acc []]
    (if-let [p (first ps)]
      (let [d (str prefix p "/")]
        (recur (rest ps) d (conj acc (str root "/" d ".gitignore"))))
      acc)))

(defn cached-git-ignored
  ([root rel-paths] (cached-git-ignored root rel-paths nil))
  ([root rel-paths {:keys [oracle-fn cache] :or {oracle-fn git-ignored}}]
   (let [cache  (or cache (cache-core/bounded-cache {}))
         layout (when (seq rel-paths) (git-layout root))]
     (if (nil? layout)
       (oracle-fn root rel-paths)
       (let [k       (str root)
             globals (map #(.getPath ^java.io.File %) (global-stamp-files root layout))
             needed  (into (set globals) (mapcat #(dir-stamp-files k %)) rel-paths)
             now     (into {} (map (fn [f] [f (file-stamp (java.io.File. ^String f))])) needed)
             entry   (cw/lookup cache k)
             entry   (when (and entry
                                (every? (fn [[f s]] (or (not (contains? (:stamps entry) f))
                                                        (= s (get-in entry [:stamps f]))))
                                        now))
                       entry)
             known   (:verdicts entry {})
             misses  (into [] (comp (remove #(contains? known %)) (distinct)) rel-paths)
             answer  (if (seq misses) (oracle-fn root misses) (r/ok #{}))]
         (if (r/err? answer)
           answer
           (let [ignored  (:ok answer)
                 fresh    (into {} (map (fn [rel] [rel (contains? ignored rel)])) misses)
                 verdicts (merge (if (> (+ (count known) (count fresh)) verdicts-per-root-cap)
                                   {} known)
                                 fresh)]
             (when (or (seq misses) (nil? entry))
               (cw/miss cache k {:stamps   (merge (:stamps entry) now)
                                 :verdicts verdicts}))
             (r/ok (into #{} (filter #(get verdicts %)) rel-paths)))))))))

(defn scope-files
  [root paths]
  (let [^java.nio.file.Path base (.normalize (.toAbsolutePath (.toPath (java.io.File. ^String root))))
        norm   (fn ^java.nio.file.Path [^String p]
                 (.normalize (.toAbsolutePath (.toPath (java.io.File. p)))))
        rel    (fn [p] (str (.relativize base (norm p))))
        paths  (into #{} (filter #(let [^java.nio.file.Path n (norm %)]
                                    (and (.startsWith n base) (not= n base))))
                     (filter string? paths))
        result (cached-git-ignored root (mapv rel paths))
        _      (when (r/err? result)
                 (throw (ex-info "scope universe undecidable: git's ignore oracle did not answer"
                                 result)))
        excluded (:ok result)
        boundaries (into #{}
                         (mapcat (fn [^String path]
                                   (let [f (java.io.File. path)]
                                     (loop [^java.io.File dir (.getParentFile f) acc []]
                                       (if (or (nil? dir) (= (.toPath dir) base))
                                         acc
                                         (recur (.getParentFile dir)
                                                (if (.exists (java.io.File. dir ".git"))
                                                  (conj acc (rel (.getAbsolutePath dir))) acc)))))))
                         paths)]
    (into #{} (filter #(scope-file? (rel %) excluded boundaries)) paths)))
