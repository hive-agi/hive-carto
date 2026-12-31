;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.load-verify
  "Evidence behind live reload verification (`patch-apply/verify-load!`).

   Two questions a bare `load-file` return value cannot answer:

   1. Did the reload actually redefine the patched Var? Evaluating a `def`
      always installs a freshly built metadata map on its Var, so a Var whose
      identity, root AND metadata map are all the very same objects after the
      reload was not evaluated by it. When the pre-image shows that the Var's
      on-disk definition changed, that is a CONFIRMED silent no-op: the file
      says one thing and the JVM still runs another (`:drift`). Every case the
      witness cannot decide stays `:unverifiable`; a reload that did run is
      never reported as drift.

   2. Did the load fail only because an alias in the reloaded namespace still
      points at another namespace? That is detected from the compiler's own
      message and, when the caller opted in, repaired with `ns-unalias` and
      retried once. No namespace is ever removed."
  (:require [clojure.string :as str]
            [hive-shape.parse.forms :as sform]
            [rewrite-clj.node :as n]
            [rewrite-clj.parser :as p]))

;; =============================================================================
;; Live Var witness
;; =============================================================================

(defn target-qns
  "The qualified names of QNS that can name a Var, as a set."
  [qns]
  (set (filter #(and (string? %) (str/includes? % "/")) qns)))

(defn- live-var
  "The interned Var QN names, or nil. Never throws on an unloaded namespace."
  ^clojure.lang.Var [qn]
  (let [[ns-name short-name] (str/split qn #"/" 2)]
    (when-not (or (str/blank? ns-name) (str/blank? short-name))
      (when-let [ns-obj (find-ns (symbol ns-name))]
        (.findInternedVar ^clojure.lang.Namespace ns-obj (symbol short-name))))))

(defn- var-state
  "Identity witness of QN's Var: the Var, its raw root and its metadata map."
  [qn]
  (let [v       (live-var qn)
        rooted? (boolean (and v (.hasRoot v)))]
    {:var     v
     :rooted? rooted?
     :root    (when rooted? (.getRawRoot v))
     :meta    (some-> v meta)}))

(defn snapshot-vars
  "Witness of every Var in QNS, taken BEFORE a reload: {qn var-state}."
  [qns]
  (into {} (map (juxt identity var-state)) qns))

(defn- untouched?
  "True when the Var existed before and is, object for object, what it was:
   same Var, same root, same metadata map. No evaluated `def` leaves that."
  [prior now]
  (boolean (and (some? (:var prior))
                (identical? (:var prior) (:var now))
                (= (:rooted? prior) (:rooted? now))
                (identical? (:root prior) (:root now))
                (identical? (:meta prior) (:meta now)))))

;; =============================================================================
;; On-disk definition, read independently of the outline
;; =============================================================================

(def ^:private core-def-heads
  "Definition heads whose expansion is known to evaluate a `def` of the name
   that follows them."
  '#{def defn defn- defmacro defonce defmulti})

(defn- significant
  [node]
  (remove #(or (n/whitespace-or-comment? %) (= :uneval (n/tag %)))
          (n/children node)))

(defn- bare-symbol
  "The symbol NODE spells, looking through reader metadata; nil otherwise."
  [node]
  (cond
    (nil? node)                     nil
    (#{:meta :meta*} (n/tag node))  (recur (last (significant node)))
    (n/symbol-node? node)           (n/sexpr node)
    :else                           nil))

(defn top-level-forms
  "Head symbol, defined name and literal text of every top-level form of
   SOURCE, in file order. nil when SOURCE does not parse, or holds a top-level
   node that is not a plain list (reader conditional, bare metadata, ...): such
   a file is outside what this witness reasons about."
  [source]
  (when (string? source)
    (try
      (let [nodes (significant (p/parse-string-all source))]
        (when (every? #(= :list (n/tag %)) nodes)
          (mapv (fn [node]
                  (let [[head nm] (significant node)]
                    {:head (bare-symbol head)
                     :name (bare-symbol nm)
                     :text (n/string node)}))
                nodes)))
      (catch Exception _ nil))))

(defn declared-ns
  "The namespace FORMS (of `top-level-forms`) load into, when that is decided
   by one leading `ns` form and nothing else switches namespace; else nil."
  [forms]
  (let [switches (filter #(#{'ns 'in-ns} (:head %)) forms)]
    (when (and (= 1 (count switches))
               (= 'ns (:head (first forms))))
      (some-> (first forms) :name str))))

(defn- sole-definition
  [forms short-name]
  (let [hits (filter #(and (contains? core-def-heads (:head %))
                           (= short-name (some-> (:name %) str)))
                     forms)]
    (when (= 1 (count hits)) (first hits))))

(defn- core-head?
  "True when HEAD still means clojure.core's definition form inside NS-OBJ."
  [ns-obj head]
  (or (= 'def head)
      (try
        (let [core (ns-resolve (the-ns 'clojure.core) head)]
          (and (some? core) (identical? core (ns-resolve ns-obj head))))
        (catch Exception _ false))))

(defn definition-changed?
  "True only when PRE and POST each hold exactly one plain top-level core
   definition of SHORT-NAME, POST loads into NS-NAME alone, and the two
   definitions differ textually. Anything else answers false: unknown is not
   changed."
  [pre post ns-name short-name]
  (let [pre-forms  (top-level-forms pre)
        post-forms (top-level-forms post)
        ns-obj     (find-ns (symbol ns-name))
        before     (some-> pre-forms (sole-definition short-name))
        after      (some-> post-forms (sole-definition short-name))]
    (boolean (and ns-obj before after
                  (= ns-name (declared-ns post-forms))
                  (core-head? ns-obj (:head after))
                  (not= (:text before) (:text after))))))

;; =============================================================================
;; Line evidence
;; =============================================================================

(def ^:private line-checked-types
  #{:def :defn :defn- :defmacro :defmacro- :defonce :defmulti})

(defn- qn-evidence
  [outline source pre-image before qn]
  (let [[ns-name short-name] (str/split qn #"/" 2)
        candidates (filter #(= short-name (:name %)) (:forms outline))
        form       (first candidates)
        expected   (:line form)
        now        (var-state qn)
        actual     (some-> (:meta now) :line)
        same?      (untouched? (get before qn) now)
        drift?     (and same?
                        (definition-changed? pre-image source ns-name short-name))
        ;; A line mismatch may also be deliberate Var metadata. Without
        ;; independent provenance it is not proof of drift.
        abstain    (cond
                     (not= ns-name (str (:ns outline)))          :namespace-mismatch
                     (> (count candidates) 1)                    :ambiguous-definition
                     (empty? candidates)                         :absent-definition
                     (not (line-checked-types (:type form)))     :unsupported-form
                     (not (integer? expected))                   :missing-source-line
                     (nil? (:var now))                           :absent-var
                     (not (integer? actual))                     :missing-var-line
                     (not= expected actual)                      :ambiguous-metadata
                     same?                                       :cannot-distinguish-reload)]
    (cond-> {:qn qn :expected-line expected :actual-line actual
             :line-verdict (cond drift? :drift abstain :unverifiable :else :confirmed)}
      drift?                     (assoc :reason :reload-not-observed)
      (and abstain (not drift?)) (assoc :reason abstain))))

(defn line-evidence
  "Three-valued line evidence for QNS after FILE reported a successful load,
   as keys to merge into its load result.

   BEFORE is `snapshot-vars` taken ahead of the reload; PRE-IMAGE is the
   file's content before the edit, or nil when the caller holds none. A target
   proven not redefined although its on-disk definition changed turns the
   result into `:status :line-drift`; nothing else can fail a load."
  [file qns before pre-image]
  (if-not (str/ends-with? file ".clj")
    {:line-verdict :unverifiable :reason :unsupported-source}
    (let [source   (slurp file)
          outline  (sform/file-outline source)
          evidence (mapv #(qn-evidence outline source pre-image before %) (sort qns))
          drifted  (filterv #(= :drift (:line-verdict %)) evidence)]
      (cond-> {:line-evidence evidence
               :line-verdict  (cond
                                (seq drifted)                                    :drift
                                (every? #(= :confirmed (:line-verdict %)) evidence) :confirmed
                                :else                                            :unverifiable)
               :reason        (or (:reason (first drifted)) (some :reason evidence))}
        (seq drifted)
        (assoc :status :line-drift
               :error  (str "reload reported success but did not redefine "
                            (str/join ", " (map :qn drifted))
                            ": the definition on disk changed and the loaded Var"
                            " is still the one from before the edit"))))))

;; =============================================================================
;; Orphaned alias: detection and opt-in repair
;; =============================================================================

(def ^:private alias-conflict-re
  #"Alias (\S+) already exists in namespace (\S+), aliasing (\S+)")

(defn alias-conflict
  "The stale-alias conflict a failed LOAD-RESULT reports, or nil:
   {:alias :ns :stale-target :repair}. :repair is the exact form that clears
   it by hand."
  [load-result]
  (when (= :error (:status load-result))
    (when-let [[_ alias-name ns-name target]
               (some #(when (string? %) (re-find alias-conflict-re %))
                     [(:cause load-result) (:error load-result)])]
      {:alias        alias-name
       :ns           ns-name
       :stale-target target
       :repair       (str "(ns-unalias (the-ns '" ns-name ") '" alias-name ")")})))

(defn- conflict-hint
  [{:keys [alias ns stale-target repair]}]
  (str "Alias " alias " in namespace " ns " still points at " stale-target
       " from an earlier load, so the file's own require of that alias is"
       " refused. Clear it with " repair " and reload, or pass"
       " repair-aliases? true to let carto do exactly that and retry once."))

(defn- unalias-stale!
  "Remove the stale alias CONFLICT names, only while every fact it states still
   holds and FILE is the source of the namespace that owns the alias. Returns
   {:repaired? true :previous ns} or {:repaired? false :reason kw}."
  [file {:keys [alias ns stale-target]}]
  (let [ns-obj  (find-ns (symbol ns))
        sym     (symbol alias)
        current (some-> ns-obj ns-aliases (get sym))
        file-ns (declared-ns (top-level-forms (try (slurp file)
                                                   (catch Exception _ nil))))]
    (cond
      (not= ns file-ns)                          {:repaired? false :reason :foreign-namespace}
      (nil? ns-obj)                              {:repaired? false :reason :namespace-not-loaded}
      (nil? current)                             {:repaired? false :reason :alias-not-present}
      (not= stale-target (str (ns-name current))) {:repaired? false :reason :alias-target-changed}
      :else (do (ns-unalias ns-obj sym)
                {:repaired? true :previous current}))))

(defn- restore-alias!
  "Put the alias back where it pointed before the repair. A failed retry must
   leave the JVM as it was found, whatever the retry bound meanwhile."
  [{:keys [alias ns]} previous]
  (let [ns-obj (find-ns (symbol ns))
        sym    (symbol alias)]
    (when ns-obj
      (ns-unalias ns-obj sym)
      (.addAlias ^clojure.lang.Namespace ns-obj sym previous)
      true)))

(defn reload-with-alias-repair
  "Run RELOAD! (a thunk returning one load result for FILE). A failure caused
   by a stale alias always gains :alias-conflict and a :hint naming the repair.

   With REPAIR? the stale alias is removed with `ns-unalias` and RELOAD! is
   retried exactly once; :alias-repair reports what was done. Only an alias of
   the namespace FILE itself declares is touched, no namespace is removed, and
   when the retry still fails the alias is put back as it was."
  [reload! file repair?]
  (let [attempt  (reload!)
        conflict (alias-conflict attempt)]
    (cond
      (nil? conflict)
      attempt

      (not repair?)
      (assoc attempt :alias-conflict conflict :hint (conflict-hint conflict))

      :else
      (let [fix    (unalias-stale! file conflict)
            report (select-keys conflict [:alias :ns :stale-target])]
        (if-not (:repaired? fix)
          (assoc attempt
                 :alias-conflict conflict
                 :hint (conflict-hint conflict)
                 :alias-repair (assoc report :repaired? false :reason (:reason fix)))
          (let [retry (reload!)]
            (if (= :ok (:status retry))
              (assoc retry :alias-repair (assoc report :repaired? true :retried? true))
              (let [restored? (boolean (restore-alias! conflict (:previous fix)))
                    again     (alias-conflict retry)]
                (cond-> (assoc retry :alias-repair
                               (assoc report :repaired? false :retried? true
                                      :reason :retry-failed :restored? restored?))
                  again (assoc :alias-conflict again
                               :hint (conflict-hint again)))))))))))
