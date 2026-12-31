;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.history
  "Boundary for `carto history`: the git history of a repo, a set of paths,
   a line range, a qualified form, or one commit, as data.

   It replaces the shell reach `git -C repo log --oneline -8 -- a b c` and
   `git show <sha> --stat`, and it adds the question git cannot be asked by
   name: the commits that touched ONE FORM. A qn resolves through the carto
   index to its file and its current line span, and the span becomes a
   `git log -L` query.

   Params:
     :scope | :directory | :root   project-id or abs path of the repo
     :paths | :files | :file       paths (abs, or relative to the repo)
     :start-line + :end-line       with :file, a line range (git log -L)
     :qn                           a form; its indexed span becomes the range
     :commit                       one commit, with the files it touched
     :rev :limit :since :until :author :grep :pickaxe
     :no-merges                    leave merge commits out (git --no-merges)
     :select                       report only these paths of the answer, e.g.
                                   [\"count\" \"files\"] or [\"commits.*.subject\"]
     :runner                       an injected IGitRunner (tests)"
  (:require [clojure.string :as str]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.handlers.multi.project :as project]
            [hive-carto.git.area.port :as spans-port]
            [hive-carto.git.area.store :as spans-store]
            [hive-carto.git.history :as history]
            [hive-dsl.result :as r]
            [malli.core :as m])
  (:import (java.io File)))

;;; ---------------------------------------------------------------------------
;;; Promote (pure)
;;; ---------------------------------------------------------------------------

(defn- as-vec [x]
  (cond (nil? x)    []
        (string? x) (if (str/blank? x) [] [x])
        :else       (into [] (remove #(str/blank? (str %))) (map str x))))

(defn- no-merges?
  "True when `params` ask to leave merge commits out: :no-merges (wire alias
   :no_merges, or :no-merges?) true or \"true\"."
  [params]
  (boolean (some #(contains? #{true "true"} (get params %)) [:no-merges :no_merges :no-merges?])))

(defn- as-long [x]
  (cond (integer? x) (long x)
        (string? x)  (parse-long (str/trim x))
        :else        nil))

(defn relative-path
  "`path` relative to `root`, or nil when it lies outside `root`. A relative
   `path` is read against `root`. Pure."
  [root path]
  (let [rootp (.normalize (.toAbsolutePath (.toPath (File. ^String root))))
        p     (.toPath (File. ^String path))
        abs   (.normalize (if (.isAbsolute p) p (.resolve rootp p)))]
    (when (.startsWith abs rootp)
      (let [rel (str (.relativize rootp abs))]
        (if (str/blank? rel) "." rel)))))

(m/=> relative-path [:=> [:cat :string :string] [:maybe :string]])

(defn query-of
  "The HistoryQuery `params` ask, given the repo `root` and an already
   resolved line `range` (nil when none). Result. Pure."
  [root params range]
  (let [raw     (concat (as-vec (:paths params)) (as-vec (:files params))
                        (when-not range (as-vec (:file params))))
        rels    (map (fn [p] [p (relative-path root p)]) raw)
        outside (seq (keep (fn [[p rel]] (when-not rel p)) rels))]
    (if outside
      (r/err :history/outside-repo
             {:message (str "paths outside " root ": " (str/join ", " outside))})
      (r/ok (cond-> {}
              (seq rels)              (assoc :paths (mapv second rels))
              range                   (assoc :range range)
              (:commit params)        (assoc :commit (str (:commit params)))
              (:rev params)           (assoc :rev (str (:rev params)))
              (as-long (:limit params)) (assoc :limit (as-long (:limit params)))
              (:since params)         (assoc :since (str (:since params)))
              (:until params)         (assoc :until (str (:until params)))
              (:author params)        (assoc :author (str (:author params)))
              (:grep params)          (assoc :grep (str (:grep params)))
              (:pickaxe params)       (assoc :pickaxe (str (:pickaxe params)))
              (no-merges? params)     (assoc :no-merges? true))))))

(m/=> query-of [:=> [:cat :string :map [:maybe :map]] :map])

(defn select-answer
  "`answer` projected to the `select` paths, in the dot-path grammar `multi`
   uses (\"files\", \"count\", \"commits.*.subject\"): the selected values keyed
   by the path the caller wrote, `:command` kept, `:selected` naming the
   paths and `:select-missed` any that did not resolve. A nil or empty
   `select` returns `answer` unchanged. Pure."
  [answer select]
  (let [row (project/apply-select {:ok? true :result answer :select select})]
    (if-let [paths (:selected row)]
      (cond-> (assoc (:result row) :command (:command answer) :selected paths)
        (:select-missed row) (assoc :select-missed (:select-missed row)))
      answer)))

(defn span-of
  "The {:start :end} span of `qn` among `spans`, or nil. Pure."
  [spans qn]
  (some (fn [s] (when (= qn (:qn s)) (select-keys s [:start :end]))) spans))

;;; ---------------------------------------------------------------------------
;;; Boundary
;;; ---------------------------------------------------------------------------

(defn- resolve-root
  "Absolute repo root for an explicit path or a resolvable scope; nil when
   neither resolves."
  [{:keys [root directory scope]}]
  (or (some-> (or root directory) str not-empty)
      (some-> (config/resolve-scope-or-pwd scope) config/scope->project-dir)))

(defn- absolute [root file]
  (if (.isAbsolute (File. ^String file)) file (str root File/separator file)))

(defn- qn-range
  "Result of the repo-relative line range the indexed form `qn` spans now."
  [root scope qn]
  (if-let [file (get-in (resolve/resolve-qn qn scope) [:location :file])]
    (let [abs   (absolute root file)
          spans (spans-port/spans-of (spans-store/->carto-form-spans) scope abs)
          span  (when (r/ok? spans) (span-of (:ok spans) qn))
          rel   (relative-path root abs)]
      (cond
        (nil? rel)  (r/err :history/outside-repo
                           {:message (str qn " is defined in " abs ", outside " root)})
        (nil? span) (r/err :history/span-unknown
                           {:message (str "carto resolves " qn " to " rel
                                          " but holds no current line span for it;"
                                          " run carto auto on the scope, or pass"
                                          " file + start-line + end-line")})
        :else       (r/ok (assoc span :file rel :qn qn))))
    (r/err :history/qn-unresolved
           {:message (str "carto does not resolve " qn " in scope " scope)})))

(defn- range-of
  "Result of the line range `params` ask for, or of nil when they ask none."
  [root scope params]
  (let [start (as-long (:start-line params))
        end   (as-long (:end-line params))
        file  (first (as-vec (:file params)))]
    (cond
      (:qn params)
      (qn-range root scope (str (:qn params)))

      (and file start)
      (if-let [rel (relative-path root file)]
        (r/ok {:file rel :start start :end (or end start)})
        (r/err :history/outside-repo {:message (str file " is outside " root)}))

      (or start end)
      (r/err :history/bad-range {:message "start-line/end-line need file"})

      :else (r/ok nil))))

(defn handle-history
  "Commits answering `params` (see the namespace docstring). Read-only."
  [{:keys [runner] :as params}]
  (if-let [root (resolve-root params)]
    (let [scope (config/resolve-scope-or-pwd (:scope params))
          res   (r/let-ok [rng (range-of root scope params)
                           q   (query-of root params (some-> rng (dissoc :qn)))]
                  (binding [history/*runner* (or runner history/*runner*)]
                    (r/let-ok [answer (history/history root q)]
                      (r/ok (cond-> (assoc answer :command "history" :root root)
                              (:qn rng) (assoc :qn (:qn rng)))))))]
      (if (r/ok? res)
        (common/text-result (select-answer (:ok res) (:select params)))
        (common/error-result (or (:message res) (str (:error res)))
                             (dissoc res :message))))
    (common/error-result "Cannot resolve :scope (or :directory) to a directory")))
