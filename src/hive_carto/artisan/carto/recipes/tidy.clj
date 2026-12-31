;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.recipes.tidy
  "Recipe: tidy — goimports-for-Clojure require cleanup.

   For one source file: (a) removes requires clj-kondo reports as
   :unused-namespace, (b) prunes :refer symbols clj-kondo reports as
   :unused-referred-var (dropping a require whose last refer is pruned and
   which has no :as alias), (c) sorts the :require libspecs alphabetically by
   namespace. clj-kondo is the oracle for what is unused; the sort is always
   applied. A :keep waiver set is never removed.

   `tidy-ns-source` is pure (content + findings -> new content + summary).
   `tidy-plan` adds the clj-kondo lint (IO). `tidy-file!` dispatches the
   mutation through :file/write with requester :carto-tidy so carto-propagate
   re-indexes. Supports .clj / .cljc / .cljs."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-carto.carto-editing.bridges :as bridges]
            [hive-carto.carto-editing.file-guard :as fg]
            [rewrite-clj.node :as n]
            [rewrite-clj.parser :as p]
            [rewrite-clj.zip :as z]
            [hive-spi.log.ports :as log]
            [hive-carto.carto-editing.write-seam :as write-seam]))

;; =============================================================================
;; clj-kondo findings -> unused sets
;; =============================================================================

(defn- parse-unused
  "Fold clj-kondo findings into {:unused-ns #{ns-str} :unused-refers {ns-str #{var-str}}}.
   Reads :unused-namespace (:ns) and :unused-referred-var (:ns + var parsed from
   the '#'ns/var is referred but never used' message)."
  [findings]
  (reduce (fn [acc {:keys [type ns message]}]
            (case type
              :unused-namespace
              (update acc :unused-ns conj (str ns))

              :unused-referred-var
              (let [fq  (second (re-find #"#'([^\s]+) is referred" (str message)))
                    var (when fq (subs fq (inc (.lastIndexOf ^String fq "/"))))]
                (cond-> acc
                  var (update-in [:unused-refers (str ns)] (fnil conj #{}) var)))

              acc))
          {:unused-ns #{} :unused-refers {}}
          findings))

;; =============================================================================
;; libspec node <-> data
;; =============================================================================

(defn- libspec-info
  "Structural read of one :require child node.
   Vector libspec -> {:kind :vec :ns str :as sym|nil :refer [str]|nil :opts map};
   bare symbol -> {:kind :sym :ns str}; anything else -> {:kind :opaque :ns str}."
  [node]
  (let [s (n/sexpr node)]
    (cond
      (vector? s) (let [opts (apply hash-map (rest s))]
                    {:kind  :vec
                     :ns    (str (first s))
                     :as    (:as opts)
                     :refer (when (vector? (:refer opts)) (mapv str (:refer opts)))
                     :opts  opts})
      (symbol? s) {:kind :sym :ns (str s)}
      :else       {:kind :opaque :ns (pr-str s)})))

(defn- render-libspec
  "Re-render a vector libspec from data, preserving :as, the (pruned) :refer,
   and any other opts (e.g. :rename, :exclude). Returns a rewrite-clj node.

   Deliberately NOT hive-shape.emit.ns-spec/spec->str or
   kernel.libspec/spec->str: both drop :rename/:exclude (and every other
   leftover opt), so converting would silently delete user options. It is
   also faster: measured 2026-10-23 (criterium, 3 libspecs) 24 us here vs
   263 us via spec->str + parse. an earlier bug report."
  [{:keys [ns as refer opts]}]
  (let [leftover (dissoc (or opts {}) :as :refer)]
    (p/parse-string
     (str "[" ns
          (when as (str " :as " as))
          (when (seq refer) (str " :refer [" (str/join " " refer) "]"))
          (apply str (for [[k v] leftover] (str " " (pr-str k) " " (pr-str v))))
          "]"))))

(defn- require-list?
  "True when zloc is a (:require ...) list node."
  [zloc]
  (and (= :list (z/tag zloc))
       (let [d (z/down zloc)] (and d (= :require (z/sexpr d))))))

;; =============================================================================
;; Pure transform
;; =============================================================================

(defn- tidy-require-clause
  "Pure: prune and sort ONE (:require ...) clause zloc.

   Returns {:node list-node|nil :removed-requires [ns-str]
            :removed-refers {ns-str [var-str]} :sorted? bool}.
   :node is nil when the clause needs no rewrite."
  [req-z keep-set unused-ns unused-refers]
  (let [kw-z        (z/down req-z)
        [_ kwcol]   (z/position kw-z)
        indent      (+ kwcol 8)
        child-nodes (loop [c (z/right kw-z) acc []]
                      (if (and c (not (z/end? c)))
                        (recur (z/right c)
                               (if (n/whitespace? (z/node c)) acc (conj acc (z/node c))))
                        acc))
        entries     (map (fn [nd] (assoc (libspec-info nd) :node nd)) child-nodes)
        removed-req (atom [])
        removed-ref (atom {})
        kept        (keep
                     (fn [{:keys [kind ns as refer] :as e}]
                       (let [keep? (contains? keep-set ns)]
                         (cond
                           (= kind :opaque) e

                           (and (contains? unused-ns ns) (not keep?))
                           (do (swap! removed-req conj ns) nil)

                           (and refer (get unused-refers ns))
                           (let [bad       (get unused-refers ns)
                                 new-refer (vec (remove bad refer))]
                             (swap! removed-ref assoc ns (vec (filter bad refer)))
                             (if (and (empty? new-refer) (nil? as) (not keep?))
                               (do (swap! removed-req conj ns) nil)
                               (assoc e :node (render-libspec
                                               (assoc e :refer (not-empty new-refer))))))

                           :else e)))
                     entries)
        orig-order  (mapv :ns kept)
        sorted      (sort-by :ns kept)
        sorted?     (not= orig-order (mapv :ns sorted))
        new-children (into [(n/keyword-node :require) (n/spaces 1)]
                           (comp (map-indexed
                                  (fn [i e]
                                    (if (zero? i)
                                      [(:node e)]
                                      [(n/newlines 1) (n/spaces indent) (:node e)])))
                                 cat)
                           sorted)
        changed?    (boolean (or (seq @removed-req) (seq @removed-ref) sorted?))]
    {:node             (when changed? (n/list-node new-children))
     :removed-requires @removed-req
     :removed-refers   @removed-ref
     :sorted?          sorted?}))

(defn- empty-require-clause?
  "True when a rewritten (:require ...) list node keeps no libspec at all,
   only the :require keyword. `(:require)` is rejected by clojure.core/ns's
   spec at load time while clj-kondo lints it clean, so such a clause must be
   removed together with its last spec rather than written back empty."
  [node]
  (= 1 (count (remove n/whitespace-or-comment? (n/children node)))))

(defn tidy-ns-source
  "Pure: prune unused requires/refers (per `findings`) and sort the :require
   libspecs of `content`, never touching a namespace in `keepv`. EVERY
   (:require ...) clause of the ns form is visited, not just the first.

   Returns {:new-content str :changed? bool :removed-requires [ns-str]
            :removed-refers {ns-str [var-str]} :sorted? bool}. When there is no
   :require clause or nothing to do, :changed? is false and :new-content is the
   input verbatim (formatting preserved).

   A clause whose every libspec is pruned is removed outright: an empty
   `(:require)` fails clojure.core/ns's spec at load while linting clean."
  [content findings keepv]
  (let [keep-set (into #{} (map str) keepv)
        {:keys [unused-ns unused-refers]} (parse-unused findings)]
    (loop [loc      (z/of-string content {:track-position? true})
           removed  []
           refers   {}
           sorted?  false
           changed? false]
      (if-let [req-z (z/find loc z/next require-list?)]
        (let [clause (tidy-require-clause req-z keep-set unused-ns unused-refers)
              at     (cond
                       (nil? (:node clause))                  req-z
                       (empty-require-clause? (:node clause)) (z/remove req-z)
                       :else                                  (z/replace req-z (:node clause)))]
          (recur (z/next at)
                 (into removed (:removed-requires clause))
                 (merge-with into refers (:removed-refers clause))
                 (or sorted? (:sorted? clause))
                 (or changed? (some? (:node clause)))))
        {:new-content      (if changed? (z/root-string loc) content)
         :changed?         changed?
         :removed-requires removed
         :removed-refers   refers
         :sorted?          sorted?}))))

;; =============================================================================
;; Lint (IO) + plan + write
;; =============================================================================

(defn tidy-target?
  "True when `file` is a Clojure-syntax source tidy operates on (.clj/.cljc/.cljs)."
  [file]
  (boolean (and (string? file)
                (some #(str/ends-with? file %) [".clj" ".cljc" ".cljs"]))))

(defn should-tidy-on-write?
  "Loop-guard + gate decision for tidy-on-write.
   True only when: the flag is on (:enabled?), the write was a real
   .clj/.cljc write (:wrote? + :file-path), AND the requester is NOT
   :carto-tidy — a tidy's own write must never trigger another tidy."
  [{:keys [enabled? requester file-path wrote?]}]
  (boolean (and enabled?
                wrote?
                (not= requester :carto-tidy)
                (string? file-path)
                (or (str/ends-with? file-path ".clj")
                    (str/ends-with? file-path ".cljc")))))

(defn lint-findings
  "Run clj-kondo over `file` with the unused-require linters on.
   Returns {:findings [..]} or {:error str} when clj-kondo is unavailable."
  [file]
  (if-let [run! (bridges/try-resolve 'clj-kondo.core/run!)]
    (try
      (let [{:keys [findings]}
            (run! {:lint   [file]
                   :config {:linters {:unused-namespace    {:level :warning}
                                      :unused-referred-var {:level :warning}}}})]
        {:findings (or findings [])})
      (catch Exception e
        {:error (str "clj-kondo analysis failed: " (ex-message e))}))
    {:error "clj-kondo.core not on classpath"}))

(defn tidy-plan
  "Lint `file` and compute the tidy result WITHOUT writing.
   Params: {:file abs-path :keep [ns-str]}. Returns the `tidy-ns-source` map
   with :file assoc'd, or {:error str}."
  [{:keys [file keep]}]
  (cond
    (str/blank? file)          {:error "tidy: :file is required"}
    (not (tidy-target? file))  {:error (str "tidy: expected .clj/.cljc/.cljs file, got: " file)}
    (not (.exists (io/file file))) {:error (str "tidy: file not found: " file)}
    :else
    (let [{:keys [findings error]} (lint-findings file)]
      (if error
        {:error error}
        (assoc (tidy-ns-source (slurp file) findings keep) :file file)))))

(defn write-tidy!
  "Route `new-content` for `file` through :file/write with requester :carto-tidy
   so carto-propagate re-indexes; the write-wiring seam runs first so a
   handler a reload dropped is registered again. Falls back to a direct spit
   when the event core is unavailable. Returns {:ok? true :mode :indexed|:fallback}."
  [{:keys [file scope new-content]}]
  (if-let [dispatch (write-seam/ensured (bridges/try-resolve 'hive.events/dispatch-sync))]
    (do (dispatch [:file/write {:path      file
                                :content   new-content
                                :scope     scope
                                :requester :carto-tidy}])
        {:ok? true :mode :indexed})
    (do (fg/guarded-write! file new-content)
        {:ok? true :mode :fallback})))

(defn tidy-file!
  "Plan then, when changed, write the tidied `file`. Params: {:file :scope :keep}.
   Returns the plan map plus {:ok? bool :wrote? bool :mode kw} or {:error str}.
   The write carries requester :carto-tidy — the tidy-on-write interceptor's
   loop guard keys on it, so a tidy write never triggers another tidy."
  [{:keys [file scope keep]}]
  (let [plan (tidy-plan {:file file :keep keep})]
    (cond
      (:error plan) plan
      (not (:changed? plan)) (assoc plan :ok? true :wrote? false)
      :else
      (let [{:keys [ok? mode]} (write-tidy! {:file file :scope scope
                                             :new-content (:new-content plan)})]
        (log/debug "tidy: wrote" file "removed" (count (:removed-requires plan)) "require(s)")
        (assoc plan :ok? (boolean ok?) :wrote? true :mode mode)))))