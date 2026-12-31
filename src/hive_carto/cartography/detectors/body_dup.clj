;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.body-dup
  "Body duplicate detector: `defn` forms whose NORMALISED body is the same,
   over several scopes (repositories) at once. Where `cross-dup` joins the
   per-scope struct-dup SHAPE rows from the index, this reads source from disk
   and matches exact token bodies, so a scope need not be scanned.

   A body is normalised by naming the function `_`, dropping its docstring,
   reading `defn-` as `defn`, removing comments and collapsing whitespace; the
   SHA-256 of what is left is the cluster key. So two copies that differ only
   in name, docstring, layout or comments fall in one cluster, and copies
   that differ in any token do not (this is not a near-miss detector).

   Source is read from disk under each scope root, not from the index, so a
   scope need not be scanned. Worktree copies below a root (`.worktrees`,
   `.claude/worktrees`, `*-wt`) and build directories are never read; test
   code is skipped on `:exclude-tests`. Bodies shorter than `:min-loc` lines
   are ignored, which keeps one-line accessors out.

   The answer is a SUMMARY: one row per cluster, naming its size, the scopes
   it spans and at most `:max-members` members as `qn file:line`; bodies are
   never inlined."
  (:require [clojure.string :as str]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.detectors.complexity :as cx]
            [hive-carto.cartography.detectors.core :as core]
            [hive-carto.cartography.scope-path :as scope-path]
            [hive-dsl.result :refer [rescue]]
            [rewrite-clj.zip :as z]))

(def default-min-loc
  "Shortest body, in lines, that can join a cluster."
  5)

(def default-max-members
  "Members listed per cluster row; the rest are only counted."
  10)

(def ^:private skipped-dirs
  #{".git" "target" "node_modules" ".cpcache" ".shadow-cljs" ".clj-kondo"
    ".lsp" ".worktrees" ".claude" "out" ".cljs_node_repl"})

(def ^:private source-exts [".clj" ".cljc" ".cljs"])

;; =============================================================================
;; Promote (pure)
;; =============================================================================

(defn normalise
  "Pure: the body of `defn` source `src` with its name replaced by `_`, its
   docstring dropped, `defn-` read as `defn`, comments removed and whitespace
   collapsed. nil when the source will not parse."
  [src]
  (rescue nil
    (let [head (z/down (z/of-string src))
          head (z/replace head 'defn)
          nm   (z/replace (z/right head) '_)
          doc  (z/right nm)
          loc  (if (and doc (string? (rescue nil (z/sexpr doc))) (z/right doc))
                 (z/remove doc)
                 nm)]
      (-> (z/root-string loc)
          (str/replace #"(?m);.*$" "")
          (str/replace #"\s+" " ")
          str/trim))))

(defn body-key
  "Pure: the hex SHA-256 of `normalised`, first 16 characters."
  [normalised]
  (let [md (java.security.MessageDigest/getInstance "SHA-256")
        bs (.digest md (.getBytes ^String normalised "UTF-8"))]
    (subs (apply str (map #(format "%02x" (bit-and % 0xff)) bs)) 0 16)))

(defn clusters
  "Pure: `defns` ({:qn :file :line :scope :source}) grouped by normalised body.
   Keeps groups of two or more whose body spans at least `min-loc` lines.
   Answers `[{:key :loc :members [defn-without-source ...]}]`, largest
   duplicated line count first."
  [defns min-loc]
  (->> defns
       (keep (fn [{:keys [source] :as d}]
               (let [loc (count (str/split-lines source))]
                 (when (>= loc min-loc)
                   (when-let [n (normalise source)]
                     (assoc (dissoc d :source) :key (body-key n) :loc loc))))))
       (group-by :key)
       (keep (fn [[k ms]]
               (when (> (count ms) 1)
                 {:key k :loc (:loc (first ms))
                  :members (vec (sort-by (juxt :scope :file :line)
                                         (map #(dissoc % :key :loc) ms)))})))
       (sort-by (fn [{:keys [loc members]}] [(- (* loc (count members))) (- (count members))]))
       vec))

(defn cluster->row
  "Pure: one detector row summarising `cluster`: the first member locates it,
   `:count` and `:scopes` size it, `:members` lists at most `max-members` as
   \"qn file:line\" strings and `:more` counts the rest. `:score` is the
   number of duplicated lines, (count - 1) x body lines."
  [{:keys [key loc members]} max-members]
  (let [{:keys [qn file line]} (first members)
        n      (count members)
        scopes (vec (distinct (map :scope members)))
        shown  (take max-members members)]
    (cond-> {:qn         qn
             :file       file
             :line       line
             :cluster    key
             :count      n
             :body-loc   loc
             :scopes     scopes
             :members    (mapv #(str (:qn %) " " (:file %) ":" (:line %)) shown)
             :score      (double (* (dec n) loc))
             :confidence (min 0.95 (+ 0.6 (* 0.1 (dec n)) (if (> (count scopes) 1) 0.1 0.0)))
             :reason     (format "%d defns share one normalised body of %d lines across %d scope(s): %s"
                                 n loc (count scopes) (str/join ", " scopes))}
      (> n max-members) (assoc :more (- n max-members)))))

;; =============================================================================
;; Collect (filesystem)
;; =============================================================================

(defn- scope-root [scope]
  (if (str/starts-with? scope "/")
    (str/replace scope #"/+$" "")
    (rescue nil (some-> (config/scope->project-dir scope) str))))

(defn- skipped-dir? [^java.io.File f]
  (let [n (.getName f)]
    (or (contains? skipped-dirs n) (str/ends-with? n "-wt"))))

(defn- source-files
  "Clojure source files under `root`, build and worktree directories pruned."
  [root]
  (letfn [(walk [^java.io.File d]
            (mapcat (fn [^java.io.File f]
                      (cond
                        (.isDirectory f) (when-not (skipped-dir? f) (walk f))
                        (some #(str/ends-with? (.getName f) %) source-exts) [(.getPath f)]))
                    (or (.listFiles d) [])))]
    (sort (walk (java.io.File. ^String root)))))

(defn- scope-defns
  "Every top-level defn under `scope`'s root, tagged with the scope."
  [scope exclude-tests?]
  (when-let [root (scope-root scope)]
    (into []
          (comp (remove #(and exclude-tests? (scope-path/test-path? root %)))
                (mapcat (fn [file]
                          (map #(assoc % :file file :scope scope)
                               (some-> (rescue nil (slurp file)) cx/file-defns)))))
          (source-files root))))

;; =============================================================================
;; Boundary
;; =============================================================================

(defn- ->long [v default]
  (or (cond (number? v) (long v)
            (string? v) (parse-long (str/trim v)))
      default))

(defn run-fn
  "Cluster identical normalised defn bodies over `:scopes` (or the one
   `:scope`). Params: :min-loc (default 5), :max-members (default 10),
   :exclude-tests (boolean or \"true\"). One summary row per cluster."
  [{:keys [scope scopes min-loc max-members exclude-tests exclude_tests]}]
  (let [scopes   (into [] (comp (filter string?) (map str/trim) (remove str/blank?) (distinct))
                       (if (seq scopes) scopes [scope]))
        tests?   (boolean (some #(contains? #{true "true"} %) [exclude-tests exclude_tests]))
        min-loc  (->long min-loc default-min-loc)
        max-mem  (->long max-members default-max-members)]
    (->> scopes
         (mapcat #(scope-defns % tests?))
         (#(clusters % min-loc))
         (mapv #(cluster->row % max-mem)))))

(core/register!
 :body-dup
 {:name        "body-dup"
  :description (str "Clusters of defns with the same normalised body (name, docstring, "
                    "comments and layout ignored) across several scopes: pass `scopes`. "
                    "Reads source from disk, skips worktree copies, honours "
                    "exclude-tests, min-loc (default 5) and max-members (default 10). "
                    "One summary row per cluster: count, scopes, members as qn file:line.")
  :run-fn      #'run-fn
  :rank-by     :score
  :footprint   {:cross-scope?        true
                :ns-pattern-honored? false
                :form-types          #{"defn" "defn-"}
                :relations           #{}
                :params-keys         #{:scope :scopes :min-loc :max-members
                                       :exclude-tests :exclude_tests}}})
