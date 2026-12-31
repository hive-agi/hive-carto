;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.purity
  "Whether a subject may be WRAPPED and INVOKED with fabricated arguments.

   Classification is `purity-taint`'s: `effect-of-callee` over the shared
   impure-root vocabulary, and `compute-effect-sets` for the forward walk. This
   ns supplies that walk with a callee index read from the subject's SOURCE
   through the live image. The carto KG carries no `clojure.core` call edges
   and every vocabulary root is a `clojure.*` / `java.*` name, so a KG-sourced
   index reports every form pure.

   The walk expands through non-opaque callee vars and STOPS at
   `opaque-ns-prefixes`, where the vocabulary is the authority on which roots
   are impure.

   `effect-set` answers one of:

     (r/ok #{:state :io :clock :network})  determined; empty = no root reached
     (r/err :purity/undetermined {...})    NOT determined

   UNDETERMINED is never pure. A subject whose own defining form cannot be
   read, a walk that ran out of budget, and a non-opaque callee whose source
   cannot be read all read as undetermined.

   Reads source files and resolves symbols in the live image; defines,
   installs and invokes nothing."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-carto.cartography.detectors.purity-taint :as pt]
            [hive-dsl.result :as r]
            [malli.core :as m])
  (:import (clojure.lang LineNumberingPushbackReader)))

(def default-budget
  "Hard cap on defining forms read per subject walk."
  500)

(def opaque-ns-prefixes
  "Namespace prefixes the walk classifies by vocabulary alone, without
   expanding through them."
  ["clojure." "java." "javax." "jdk." "sun."])

(def undetermined-reasons
  "Closed set of reasons purity can fail to be determined."
  #{:not-a-var :source-unavailable :callee-source-unavailable :budget-exhausted})

(defn var-qn
  "\"ns/name\" for `v`."
  [v]
  (let [m (meta v)]
    (str (ns-name (:ns m)) "/" (:name m))))

(defn opaque-qn?
  "True when `qn` names a form the walk does not expand through."
  [qn]
  (boolean (some #(str/starts-with? (str qn) %) opaque-ns-prefixes)))

(defn defining-form
  "The form `v` was defined by, read from its source file as DATA. Located by
   classpath resource first, then by filesystem path. nil when the file cannot
   be located or the form cannot be read."
  [v]
  (let [{:keys [file line ns]} (meta v)]
    (when (and (string? file) (integer? line) (pos? line))
      (when-let [src (or (io/resource file)
                         (let [^java.io.File f (io/file file)]
                           (when (.exists f) f)))]
        (r/rescue nil
          (with-open [rdr (LineNumberingPushbackReader. (io/reader src))]
            (dotimes [_ (dec line)] (.readLine rdr))
            (binding [*read-eval* false
                      *ns* (or ns *ns*)]
              (read {:read-cond :allow :eof nil} rdr))))))))

(defn form-symbols
  "Every symbol appearing anywhere in `form`."
  [form]
  (into #{} (filter symbol?) (tree-seq coll? seq form)))

(defn callee-refs
  "Callee references of `form` as read in namespace `ns`:
   `{:qns #{qn-string} :vars {qn-string var}}`.

   Every symbol contributes its literal text — interop roots such as
   \"System/currentTimeMillis\" are vocabulary keys verbatim — plus, when it
   resolves to a var in `ns`, that var's qn."
  [form ns]
  (reduce
   (fn [acc sym]
     (let [acc (update acc :qns conj (str sym))
           v   (r/rescue nil (let [x (when ns (ns-resolve ns sym))]
                               (when (var? x) x)))]
       (if v
         (let [q (var-qn v)]
           (-> acc (update :qns conj q) (assoc-in [:vars q] v)))
         acc)))
   {:qns #{} :vars {}}
   (form-symbols form)))

(defn source-callee-index
  "`{qn -> #{callee-qn}}` reachable from the `seeds` vars by reading defining
   forms, in the shape `purity-taint/compute-effect-sets` consumes.

   Expands through non-opaque callee vars only, reading at most `:budget`
   forms. Returns `{:index idx :unreadable #{qn} :complete? bool}`."
  ([seeds] (source-callee-index seeds {}))
  ([seeds {:keys [budget] :or {budget default-budget}}]
   (loop [frontier (vec seeds)
          seen     #{}
          index    {}
          unread   #{}
          left     (long budget)]
     (let [v (first frontier)]
       (cond
         (nil? v)
         {:index index :unreadable unread :complete? true}

         (not (pos? left))
         {:index index :unreadable unread :complete? false}

         :else
         (let [qn    (var-qn v)
               queue (subvec frontier 1)]
           (if (contains? seen qn)
             (recur queue seen index unread left)
             (if-let [form (defining-form v)]
               (let [{:keys [qns vars]} (callee-refs form (:ns (meta v)))
                     next-vars (into []
                                     (keep (fn [[q cv]]
                                             (when-not (or (contains? seen q)
                                                           (opaque-qn? q))
                                               cv)))
                                     vars)]
                 (recur (into queue next-vars)
                        (conj seen qn)
                        (assoc index qn qns)
                        unread
                        (dec left)))
               (recur queue (conj seen qn) index (conj unread qn) (dec left))))))))))

(defn effect-set
  "Effect tags the subject var `v` reaches.

   `(r/ok #{...})` when purity was DETERMINED — an empty set means no impure
   root was reached anywhere in the source-derived closure. `(r/err
   :purity/undetermined {:qn q :reason k})` when it was not; `:reason` is one
   of `undetermined-reasons`.

   The tags are the UNION of `purity-taint/compute-effect-sets` over the
   closure and `purity-taint/effect-of-callee` over every qn in it: a forward
   walk that truncates can lose a hop, never the answer.

   `opts`:
     :budget         defining forms the walk may read (default `default-budget`)
     :effect-set-fn  var -> result, replacing the whole analysis"
  ([v] (effect-set v {}))
  ([v {:keys [effect-set-fn] :as opts}]
   (cond
     effect-set-fn
     (effect-set-fn v)

     (not (var? v))
     (r/err :purity/undetermined {:qn (str v) :reason :not-a-var})

     :else
     (let [qn (var-qn v)
           {:keys [index unreadable complete?]} (source-callee-index [v] opts)
           reached (into #{} cat (vals index))
           effects (into (get-in (pt/compute-effect-sets [qn] index) [qn :effects] #{})
                         (keep pt/effect-of-callee)
                         reached)]
       (cond
         (seq effects)
         (r/ok effects)

         (contains? unreadable qn)
         (r/err :purity/undetermined {:qn qn :reason :source-unavailable})

         (not complete?)
         (r/err :purity/undetermined {:qn qn :reason :budget-exhausted})

         (seq unreadable)
         (r/err :purity/undetermined {:qn qn :reason :callee-source-unavailable
                                      :unreadable (vec (sort unreadable))})

         :else
         (r/ok effects))))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def SubjectVar
  "A var the walk reads. Generates vars with distinct purity: a pure one, one
   reaching an impure root, and core vars the walk treats as opaque."
  [:fn {:gen/elements [#'clojure.core/inc #'clojure.core/println
                       #'clojure.core/swap! #'opaque-qn? #'form-symbols #'var-qn]}
   var?])

(def EffectTag
  "An effect tag from the impure-root vocabulary."
  [:keyword {:gen/elements [:state :io :clock :network]}])

(def EffectResult
  "`effect-set`'s answer: determined tags, or an undetermined refusal."
  [:or
   [:map [:ok [:set EffectTag]]]
   [:map [:error [:= :purity/undetermined]] [:qn :string]
    [:reason (into [:enum] (sort undetermined-reasons))]]])

(def CalleeIndex
  "`source-callee-index`'s answer."
  [:map
   [:index [:map-of :string [:set :string]]]
   [:unreadable [:set :string]]
   [:complete? :boolean]])

(m/=> var-qn [:=> [:cat SubjectVar] :string])
(m/=> opaque-qn? [:=> [:cat :any] :boolean])
(m/=> defining-form [:=> [:cat SubjectVar] :any])
(m/=> form-symbols [:=> [:cat :any] [:set :symbol]])
(m/=> callee-refs [:=> [:cat :any [:maybe [:fn {:gen/elements [(the-ns 'clojure.core)]} #(instance? clojure.lang.Namespace %)]]]
                   [:map [:qns [:set :string]] [:vars [:map-of :string SubjectVar]]]])
(m/=> source-callee-index [:function
                           [:=> [:cat [:sequential SubjectVar]] CalleeIndex]
                           [:=> [:cat [:sequential SubjectVar] [:map [:budget {:optional true} [:int {:min 0 :max 50}]]]]
                            CalleeIndex]])
(m/=> effect-set [:function
                  [:=> [:cat :any] EffectResult]
                  [:=> [:cat :any [:map [:budget {:optional true} [:int {:min 0 :max 50}]]]] EffectResult]])
