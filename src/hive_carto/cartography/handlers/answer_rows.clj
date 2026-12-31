;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.answer-rows
  "Pure shaping of callers/callees edge rows before an agent reads them:
   which rows it can act on, and what was left out. Re-exported from
   `kg-queries`."
  (:require [clojure.string :as str]
            [hive-carto.cartography.scope-path :as scope-path]
            [malli.core :as m]))

(defn- require-site?
  "A row whose qn names `ns`: the target's require in an ns form, not a call."
  [{:keys [qn]}]
  (let [s (str qn)
        i (str/index-of s "/")]
    (boolean (and i (= "ns" (subs s (inc i)))))))

(defn- unresolved?
  "A missing entry whose qn is only a UUID: there is no name to act on."
  [{:keys [qn missing-entry?]}]
  (boolean (and missing-entry? (string? qn) (parse-uuid qn))))

(defn usable-rows
  "Split edge `rows` into the ones an agent can act on and counts of the
   ones it cannot: `{:rows kept :dropped {:require-sites n :unresolved n
   :duplicates n}}`, zero counts omitted. Require sites (qn `<ns>/ns`) and
   UUID-only missing entries are dropped. A missing entry that names its
   target is kept. Repeats of (qn, file, line) keep the first. Pure."
  [rows]
  (let [row-key (juxt :qn :file :line)
        step    (fn [{:keys [seen] :as acc} row]
                  (if-let [k (cond (require-site? row)              :require-sites
                                   (unresolved? row)                :unresolved
                                   (contains? seen (row-key row))   :duplicates)]
                    (update-in acc [:dropped k] (fnil inc 0))
                    (-> acc
                        (update :rows conj row)
                        (update :seen conj (row-key row)))))
        {kept :rows dropped :dropped} (reduce step {:rows [] :seen #{} :dropped {}} rows)]
    {:rows    (if (empty? dropped) rows kept)
     :dropped dropped}))

(defn resolve-path
  "Normalize an absolute path and resolve its nearest existing ancestor so
   symlinked roots also match files that have not yet been created. Lexical
   normalization happens first: `link/../outside` cannot enter `link`."
  [s]
  (when (and (string? s) (not (str/blank? s)))
    (let [p (.normalize (java.nio.file.Paths/get s (make-array String 0)))]
      (when (.isAbsolute p)
        (loop [ancestor p suffix ()]
          (if (java.nio.file.Files/exists ancestor (make-array java.nio.file.LinkOption 0))
            (reduce (fn [^java.nio.file.Path path part] (.resolve path ^java.nio.file.Path part))
                    (.toRealPath ancestor (make-array java.nio.file.LinkOption 0)) suffix)
            (when-let [parent (.getParent ancestor)]
              (recur parent (conj suffix (.getFileName ancestor))))))))))

(defn under-dir?
  "True when absolute `file` is beneath `root` at a directory boundary.
   `resolve` is an injectable filesystem path resolver (string -> Path)."
  ([root file] (under-dir? resolve-path root file))
  ([resolve root file]
   (boolean (when (and (string? root) (string? file))
              (let [r (resolve root) f (resolve file)]
                (and r f (not= r f) (.startsWith ^java.nio.file.Path f ^java.nio.file.Path r)))))))

(defn rows-under-scope-roots
  "Keep only absolute row files beneath a resolved scope root. Count every
   missing, relative, or outside file as out of scope. `resolve` is an injected
   filesystem path resolver (string -> Path) for deterministic tests."
  ([root-of rows] (rows-under-scope-roots resolve-path root-of rows))
  ([resolve root-of rows]
   (let [roots    (fn [row] (let [r (root-of row)]
                              (filter string? (if (string? r) [r] r))))
         outside? (fn [row]
                    (let [f (:file row)]
                      (not (and (string? f)
                                (some #(under-dir? resolve % f) (roots row))))))
         kept     (into [] (remove outside?) rows)
         n        (- (count rows) (count kept))]
     (if (zero? n)
       {:rows rows :dropped {}}
       {:rows kept :dropped {:out-of-scope n}}))))

(defn answer-checks
  "What a compact answer checked, so an agent need not re-grep to verify it.
   Input is the compact answer (`:rows` with `:file` relative to `:root`, and
   `:dropped`), plus an optional `:basis` naming what was searched (callers
   and callees default to analysed call edges). Answers
   `{:source-roots {\"src\" n ...} :excluded {...} :basis str}`:
   `:source-roots` counts rows by the first segment of their file;
   `:excluded` counts quoted-symbol rows (late-bound, not calls), the
   require sites and unresolved rows `usable-rows` dropped, and the rows
   `rows-under-scope-roots` dropped as out of scope, zero counts omitted.
   Pure."
  [{:keys [rows dropped basis]}]
  (let [root-of  (fn [f]
                   (let [s (str f)
                         s (if (str/starts-with? s "/") (subs s 1) s)
                         i (str/index-of s "/")]
                     (when-not (str/blank? s) (if i (subs s 0 i) s))))
        quoted   (count (filter #(= "quoted-symbol" (:kind %)) rows))
        excluded (into {}
                       (filter (comp pos? val))
                       {:quoted-symbol quoted
                        :require-site  (get dropped :require-sites 0)
                        :unresolved    (get dropped :unresolved 0)
                        :out-of-scope  (get dropped :out-of-scope 0)})]
    {:source-roots (frequencies (keep (comp root-of :file) (filter :file rows)))
     :excluded     excluded
     :basis        (or basis "analysed call edges; docstrings and comments cannot match")}))

(defn top-dir
  "The top directory, under `root`, of `file`: \"src\", \"test\", ... A file
   directly under `root` is \".\". A relative `file` is read as relative to
   `root`. nil when `file` is blank or an absolute path outside `root`. Pure."
  [root file]
  (let [r   (when (string? root)
              (str (apply str (reverse (drop-while #{\/} (reverse root)))) "/"))
        f   (str file)
        rel (cond
              (and r (str/starts-with? f r)) (subs f (count r))
              (str/starts-with? f "/")      nil
              (str/blank? f)                nil
              :else                         f)
        i   (when rel (str/index-of rel "/"))]
    (cond (nil? rel) nil
          i          (subs rel 0 i)
          :else      ".")))

(defn namespaces-by-root
  "`namespaces` grouped by the top directory, under `root`, of the files their
   rows live in: `{\"src\" [ns ...] \"test\" [...]}`, each vector sorted. A
   namespace is filed by its first row that names a file; a file directly
   under `root` files as \".\", one outside `root` or a namespace with no file
   as \"other\". `row-ns` maps a row to its namespace. Pure."
  [root row-ns rows namespaces]
  (let [ns->top (reduce (fn [m row]
                          (let [n (row-ns row)
                                t (top-dir root (:file row))]
                            (if (and n t (not (contains? m n))) (assoc m n t) m)))
                        {}
                        rows)]
    (into (sorted-map)
          (map (fn [[k v]] [k (vec (sort v))]))
          (group-by #(get ns->top % "other") namespaces))))

(defn resolve-paths
  "`paths` (strings) as absolute normalized directories: a relative path is
   resolved against `root`, an absolute one kept. Blank entries are dropped;
   with no usable `root` a relative path is dropped too. Pure."
  [root paths]
  (let [norm (fn [^String s]
               (str (.normalize (java.nio.file.Paths/get s (make-array String 0)))))]
    (into []
          (comp (filter string?)
                (map str/trim)
                (remove str/blank?)
                (keep (fn [p]
                        (cond
                          (str/starts-with? p "/") (norm p)
                          (and (string? root) (str/starts-with? root "/"))
                          (norm (str (str/replace root #"/+$" "") "/" p)))))
                (distinct))
          paths)))

(defn rows-under-paths
  "Keep the `rows` whose absolute `:file` lies at or under one of `abs-paths`
   (bounded by a directory). Answers `{:rows kept :dropped {:outside-paths n}}`,
   zero count omitted. A row with no file, or a relative one, cannot be placed
   and counts as outside. Pure."
  [abs-paths rows]
  (let [inside? (fn [{:keys [file]}]
                  (and (string? file) (str/starts-with? file "/")
                       (some #(scope-path/path-under? file %) abs-paths)))
        kept    (filterv inside? rows)
        n       (- (count rows) (count kept))]
    {:rows    kept
     :dropped (if (pos? n) {:outside-paths n} {})}))

(defn copy-filter
  "The worktree/test exclusion `params` ask for, as the options map of
   `scope-path/exclude-copies`. Worktree copies are excluded unless
   :include-worktrees (wire alias :include_worktrees) is true; test code is
   excluded only when :exclude-tests (alias :exclude_tests) is true. Each
   accepts a boolean or the string \"true\". Pure."
  [params]
  (let [on? (fn [& vs] (boolean (some #(contains? #{true "true"} %) vs)))]
    {:include-worktrees? (on? (:include-worktrees params) (:include_worktrees params)
                              (:include-worktrees? params))
     :exclude-tests?     (on? (:exclude-tests params) (:exclude_tests params)
                              (:exclude-tests? params))}))

(defn- row-caller
  "The caller identity of an edge row: its qn, else its id."
  [row]
  (or (:qn row) (:id row)))

(defn site-counts
  "Call-site counts of edge `rows`, one row per call form: `{:call-sites n
   :caller-fns m :by-root {top {:call-sites n :caller-fns m}}}`.
   `:caller-fns` counts distinct enclosing definitions. `top-of` maps a row to
   its top directory (nil files under \"other\"). Rows whose `:kind` or
   `:source-type` is quoted-symbol are late-bound references, not calls, and
   are not counted. Pure."
  [top-of rows]
  (let [quoted? (fn [{:keys [kind source-type]}]
                  (or (= "quoted-symbol" kind) (= "quoted-symbol" (some-> source-type name))))
        real    (remove quoted? rows)
        tally   (fn [rs] {:call-sites (count rs)
                          :caller-fns (count (distinct (keep row-caller rs)))})]
    (assoc (tally real)
           :by-root (into (sorted-map)
                          (map (fn [[k rs]] [k (tally rs)]))
                          (group-by #(or (top-of %) "other") real)))))

(def ^:private Tally
  [:map [:call-sites nat-int?] [:caller-fns nat-int?]])

(m/=> top-dir [:=> [:cat :any :any] [:maybe :string]])
(m/=> resolve-paths [:=> [:cat :any [:maybe [:sequential :any]]] [:vector :string]])
(m/=> rows-under-paths [:=> [:cat [:sequential :string] [:sequential :map]]
                        [:map [:rows [:vector :map]] [:dropped :map]]])
(m/=> site-counts [:=> [:cat ifn? [:sequential :map]]
                   [:map [:call-sites nat-int?] [:caller-fns nat-int?]
                    [:by-root [:map-of :string Tally]]]])

(defn edge-index-verdict
  "Whether a zero-row edge answer read an index for `scope`.
   `edges?` is the edge-layer probe (nil = undetermined); `project-dir` the
   canonical root of the project `scope` resolved to. Answers nil,
   `{:indexed? true}`, `{:indexed? false}`, or `{:indexed? false :reason
   :scope-outside-index :index-root dir}` when an absolute-path scope lies
   outside that root, so its rows can never match. Pure."
  [{:keys [scope edges? project-dir]}]
  (cond
    (nil? edges?)   nil
    (false? edges?) {:indexed? false}
    (and (string? scope) (str/starts-with? scope "/")
         (string? project-dir) (str/starts-with? project-dir "/")
         (not (scope-path/path-under? scope project-dir)))
    {:indexed? false :reason :scope-outside-index :index-root project-dir}
    :else           {:indexed? true}))

(defn answer-summary
  "One line stating what a compact callers/callees answer covers, replacing a
   verifying grep: `noun` rows (quoted-symbol rows not counted) in how many
   namespaces, split by source root, what was excluded, and the edge basis.
   Each row is one CALL SITE (one call form). The answer may also carry
   `:fn-noun` (e.g. \"caller fns\"): the count of distinct definitions
   holding those sites is then stated as its own clause, and `:paths` (the
   display spelling of a paths filter): the line then says it covers only
   those paths.

   Input is the compact answer (`:rows`, `:dropped`) and optionally the
   zero-answer index verdict. An empty answer claims no coverage when the
   verdict is `:indexed? false` (blind scope), `:reason :target-not-indexed`
   (the qn has no entry in an indexed scope) or `:reason :undetermined` (the
   index could not be probed). Pure."
  ([answer noun] (answer-summary answer noun nil))
  ([{:keys [rows dropped fn-noun paths]} noun index]
   (let [under (when (seq paths) (str " under " (str/join ", " paths)))]
     (cond
       (and (empty? rows) (false? (:indexed? index)))
       (str "0 " noun under "; BLIND: "
            (if (= :no-indexed-forms (:reason index))
              "scope holds no indexed forms"
              "scope not resolved to an indexed project")
            (when-let [root (:index-root index)] (str " (index root " root ")"))
            ", not proof of absence")

       (and (empty? rows) (= :target-not-indexed (:reason index)))
       (str "0 " noun under "; target qn has no entry in this scope's index"
            " (not indexed here, or misspelled), not proof of absence")

       (and (empty? rows) (= :undetermined (:reason index)))
       (str "0 " noun under "; UNVERIFIED: the index could not be probed"
            ", not proof of absence")

       :else
       (let [{quoted true real false} (group-by #(= "quoted-symbol" (:kind %)) rows)
             {:keys [source-roots excluded]} (answer-checks {:rows real :dropped dropped})
             nss      (count (distinct (keep #(let [s (str (:qn %)) i (str/index-of s "/")]
                                               (when (and i (pos? i)) (subs s 0 i)))
                                            real)))
             fns      (count (distinct (keep row-caller real)))
             excluded (cond-> excluded
                        (seq quoted) (assoc :quoted-symbol (count quoted))
                        (pos? (get dropped :outside-paths 0))
                        (assoc :outside-paths (:outside-paths dropped)))]
         (str (count real) " " noun " in " nss " ns"
              (when (seq source-roots)
                (str " (" (str/join ", " (for [[r n] (sort source-roots)] (str r " " n))) ")"))
              under
              (when (and fn-noun (seq real))
                (str "; " fns " distinct " fn-noun))
              (when (seq excluded)
                (str "; excluded " (str/join ", " (for [[k n] (sort excluded)] (str (name k) " " n)))
                     (when (seq quoted) " (quoted: late-bound, not called)")))
              "; analysed edges, aliases resolved, no docstring/comment hits"))))))

(defn answer-files
  "Delay of the files an edge answer cites: each row's `:file`, then the
   target's files from `target-files` (0-arg fn, called only when forced)."
  [rows target-files]
  (delay (into (vec (keep :file rows)) (target-files))))

