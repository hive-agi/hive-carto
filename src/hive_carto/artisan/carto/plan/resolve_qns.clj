;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.plan.resolve-qns
  "Resolve qualified-name references to source locations + form text.

   Three-stage resolution:
     1. KG-backed `resolve-form-location` (via carto interceptors)
     2. file-ops/fallback-resolve
     3. direct file read via file-ops/read-form-file

   Belongs to the `plan/` stratum — recipes call this to translate
   user-facing qns into concrete file:line:form-text shaped for patching."
  (:require [clojure.java.io :as io]
            [hive-carto.carto-editing.bridges :as bridges]
            [hive-carto.carto-editing.reindex-pending :as pending]
            [rewrite-clj.parser :as rparser]
            [hive-shape.fs.ops :as file-ops]
            [malli.core :as m]))

(defn- parse-error
  "Why FILE's text does not parse as Clojure, or nil when it does. The
   form reader below tolerates unbalanced text, so this is checked first."
  [file]
  (try (rparser/parse-string-all (slurp (str file))) nil
       (catch Exception e (or (ex-message e) (str (class e))))))

(defn- read-from-file
  "QN read straight from FILE (KG-free): {:resolved map} when FILE declares
   it; {:unreadable err} when FILE exists but does not parse; {:missing err}
   when FILE parses but declares no such name (ERR is read-form-file's text,
   its \"Did you mean\" suggestion included); nil when FILE is nil or not on
   disk."
  [qn file]
  (when (and file (.isFile (io/file (str file))))
    (if-let [perr (parse-error file)]
      {:unreadable perr :file (str file)}
      (let [result (file-ops/read-form-file {:file (str file) :qn qn})]
        (if (:error result)
          {:missing (:error result) :file (str file)}
          {:resolved {:qn        qn
                      :file      (:file result)
                      :line      (:line result)
                      :form-text (:content result)
                      :entry-id  nil}})))))

(defn- unresolved-error
  "The terminal miss for QN, after the KG and every disk read (READS, the
   `read-from-file` answers in the order tried) missed. PENDING is the
   caller-scope `reindex-pending` entry of QN's namespace, or nil.

   - A file on disk parses and lacks the name: that file is the truth (writes
     land on disk before their reindex starts), so a retry, a reindex or :file
     cannot find it. Answer the read's own text, \"Did you mean\" included,
     with the remedy to check the name (:qn-not-found-in-file).
   - The pending file does not parse right now: a later write can repair it,
     so retry and :file can work (:qn-reindex-pending), and
     carto-editing-status lists the file under :reindex-pending.
   - Otherwise nothing on disk answered: the old not-indexed text."
  [qn scope pending reads]
  (let [missing    (first (filter :missing reads))
        unreadable (first (filter #(and (:unreadable %) (= (:file %) (:file pending)))
                                  reads))]
    (cond
      missing
      {:error  (str "Cannot resolve qn '" qn "': " (:missing missing)
                    (when (and pending (= (:file pending) (:file missing)))
                      (str " A reindex of that file is still running, but the file"
                           " on disk already holds the write, so waiting will not"
                           " change this."))
                    " Check the name (and its namespace) against " (:file missing) ".")
       :reason :qn-not-found-in-file
       :file   (:file missing)}

      unreadable
      {:error  (str "Cannot resolve qn '" qn "': namespace '" (:ns pending)
                    "' has a reindex running for " (:file pending)
                    " (a recent write), and that file does not parse right now: "
                    (:unreadable unreadable)
                    ". Fix or finish the write, then retry; carto-editing-status lists"
                    " the file under :reindex-pending until its reindex settles. Pass :file \""
                    (:file pending) "\" to read it directly once it parses. Do not run"
                    " carto sync for this one namespace: it races the running reindex.")
       :reason :qn-reindex-pending
       :file   (:file pending)}

      :else
      {:error  (str "Cannot resolve qn '" qn "' — not indexed in the carto KG "
                    "and no ns→file fallback matched. Either run "
                    "`carto scan :scope " (or scope "<project-dir>")
                    "` to index the project, or pass an explicit :file for "
                    "single-file mode (KG-free).")
       :reason :qn-not-indexed})))

(defn- stale-row-error
  "The terminal miss for a QN that IS indexed, but whose row does not fit the
   file on disk; nil for any other miss. The resolver's own explanation is the
   text: neither `carto scan` advice for an unindexed qn nor a rename of
   whatever carries the name is right for it."
  [qn scope]
  (when-let [diagnose (bridges/try-resolve
                       'hive-carto.artisan.carto.apply.interceptors/resolve-form-location*)]
    (let [{:resolved/keys [miss data]} (diagnose qn scope)]
      (when (= :resolved/index-stale miss)
        {:error  (str "Cannot resolve qn '" qn "': " (:hint data))
         :reason :qn-index-stale
         :file   (:file data)}))))

(defn- terminal-miss
  "`stale-row-error` when it applies, else `unresolved-error`."
  [qn scope pending reads]
  (or (stale-row-error qn scope)
      (unresolved-error qn scope pending reads)))

(defn resolve-qn
  "Resolve a single qualified name to its source location.
   Tries KG-backed resolve-form-location first, then file-ops/fallback-resolve,
   then the namespace's file under :project-dir, then the file of a write
   whose reindex is still running (`reindex-pending`), so the forms a write
   just landed resolve before the KG has them. With :source-file only that
   file is read after the KG misses.
   Returns {:qn :file :line :form-text :entry-id} or {:error str :reason kw};
   :reason :qn-index-stale says the index has the name and the file does not."
  [qn scope & {:keys [source-file project-dir]}]
  (let [resolve-fn (bridges/try-resolve
                     'hive-carto.artisan.carto.apply.interceptors/resolve-form-location)]
    (if-let [resolved (when resolve-fn (resolve-fn qn scope))]
      {:qn        qn
       :file      (:file resolved)
       :line      (:line resolved)
       :form-text (:form-text resolved)
       :entry-id  (:entry-id resolved)}
      (if-let [fallback (file-ops/fallback-resolve qn scope)]
        {:qn        qn
         :file      (:file fallback)
         :line      (:line fallback)
         :form-text (:form-text fallback)
         :entry-id  nil}
        (if source-file
          (let [result (file-ops/read-form-file {:file source-file :qn qn})]
            (if (:error result)
              {:error  (str "Cannot resolve qn '" qn "' in " source-file ": "
                            (:error result))
               :reason :qn-not-found-in-file}
              {:qn        qn
               :file      (:file result)
               :line      (:line result)
               :form-text (:content result)
               :entry-id  nil}))
          (let [ns-part (first (file-ops/parse-qn qn))
                pending (pending/pending-for-ns ns-part scope project-dir)
                ns-file (when (and ns-part project-dir)
                          (file-ops/resolve-ns-to-file ns-part project-dir))
                reads   (keep #(read-from-file qn %)
                              (distinct (remove nil? [ns-file (:file pending)])))]
            (or (some :resolved reads)
                (terminal-miss qn scope pending reads))))))))

(defn resolve-qn-group
  "Expand `qn` to its extraction unit — a VECTOR of resolved form-maps
   ordered by source line.

   Multimethod grouping: when `qn` points to a form whose name is shared
   across a defmulti + one-or-more defmethods in the same source file,
   the unit covers ALL of them (the defmulti first, then every defmethod).
   This prevents partial extractions that would orphan either side of the
   multimethod.

   Defmethod-without-defmulti: if the qn name resolves only to defmethods
   (no defmulti declaration in the same file), normally returns
   `{:error :unextractable-form-kind :detail {...}}` so callers either
   include the defmulti's qn explicitly or pass `:allow-method-forms
   true`. Under `allow-method-forms`, the defmethods are returned with
   `:method-form? true` so extract-namespace can keep dispatch wired by
   adding a `(require '<source-ns>)` to the target file.

   Returns:
     {:forms [{:qn :file :line :end-line :form-text :type :name :entry-id :method-form?}]}
   or {:error str|kw :detail map}."
  [qn scope & {:keys [source-file allow-method-forms project-dir]}]
  (let [single (resolve-qn qn scope :source-file source-file :project-dir project-dir)]
    (if (:error single)
      single
      (let [file         (:file single)
            all-result   (file-ops/read-all-forms-by-name {:file file :qn qn})]
        (if (:error all-result)
          ;; Fallback: KG had something but outline didn't — keep the single.
          {:forms [(assoc single :type nil :end-line nil :name
                          (second (file-ops/parse-qn qn)))]}
          (let [all-forms (:forms all-result)
                types     (into #{} (map :type) all-forms)
                multi?    (or (contains? types :defmulti)
                              (contains? types :defmethod))]
            (cond
              ;; Not a multimethod family — keep just the single resolution.
              (not multi?)
              {:forms [(assoc single
                              :type     (:type (first all-forms))
                              :end-line (:end-line (first all-forms))
                              :name     (:name (first all-forms)))]}

              ;; Multimethod family but no defmulti in source.
              (not (contains? types :defmulti))
              (if allow-method-forms
                ;; Caller opted in — return the defmethods, marked so the
                ;; ns-extraction layer can wire (require 'source-ns) into
                ;; the target file (otherwise dispatch goes silent).
                {:forms (mapv (fn [f]
                                (-> f
                                    (assoc :entry-id nil)
                                    (assoc :method-form? true)))
                              all-forms)}
                ;; Default: refuse — moving defmethods alone would orphan
                ;; the multimethod registration unless the new ns requires
                ;; the source ns at load time.
                {:error  :unextractable-form-kind
                 :detail {:kind :defmethod
                          :qn   qn
                          :hint (str "Cannot extract '" qn
                                     "' without its defmulti. Either include the "
                                     "defmulti's qn 'ns/" (second (file-ops/parse-qn qn))
                                     "' in source-qns, or pass "
                                     ":allow-method-forms true to keep the "
                                     "defmethods registered against the source ns.")}})

              ;; Full multimethod group — include defmulti + all defmethods.
              :else
              {:forms (mapv (fn [f]
                              (assoc f :entry-id nil))
                            all-forms)})))))))

(defn dedupe-forms
  "Dedupe a flat vec of form-maps by {:file :line} key, preserving first seen."
  [forms]
  (->> forms
       (reduce (fn [{:keys [seen acc]} f]
                 (let [k [(:file f) (:line f)]]
                   (if (contains? seen k)
                     {:seen seen :acc acc}
                     {:seen (conj seen k) :acc (conj acc f)})))
               {:seen #{} :acc []})
       :acc))

(defn resolve-all-qns
  "Resolve all source-qns into a flat vec of form-maps.

   Each qn is expanded to its extraction group (defmulti + defmethods when
   applicable) via `resolve-qn-group`, then groups are flattened and
   deduped by {:file :line} so repeated multimethod-qn listings don't
   duplicate work.

   Pass `:allow-method-forms true` to permit moving defmethods without
   their defmulti — extracted forms are tagged `:method-form? true`.
   `:project-dir` lets a KG miss read the namespace's file from disk.

   Returns {:resolved [form-map ...]} or {:error str|kw :detail map}
   on first failure."
  [source-qns scope & {:keys [source-file allow-method-forms project-dir]}]
  (loop [remaining source-qns
         resolved  []]
    (if (empty? remaining)
      {:resolved (dedupe-forms resolved)}
      (let [result (resolve-qn-group (first remaining) scope
                                     :source-file source-file
                                     :allow-method-forms allow-method-forms
                                     :project-dir project-dir)]
        (if (:error result)
          result
          (recur (rest remaining)
                 (into resolved (:forms result))))))))

(def ResolveError
  "Why a qn did not resolve."
  [:map [:error [:or :string :keyword]]])

(def ResolvedQn
  [:map [:qn :any] [:file :any] [:line :any] [:form-text :any] [:entry-id :any]])

(def ^:private ResolveOpts
  [:* [:alt [:cat [:= :source-file] :any]
             [:cat [:= :allow-method-forms] :any]
             [:cat [:= :project-dir] :any]]])

(m/=> resolve-qn [:=> [:cat :string :any ResolveOpts] [:or ResolvedQn ResolveError]])

(m/=> resolve-qn-group [:=> [:cat :string :any ResolveOpts]
                        [:or [:map [:forms [:vector :map]]] ResolveError]])

(m/=> dedupe-forms [:=> [:cat [:sequential :map]] [:vector :map]])

(m/=> resolve-all-qns [:=> [:cat [:sequential :string] :any ResolveOpts]
                       [:or [:map [:resolved [:vector :map]]] ResolveError]])

;; =============================================================================
;; NS Form Builder
;; =============================================================================

