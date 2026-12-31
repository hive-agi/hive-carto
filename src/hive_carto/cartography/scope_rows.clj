;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scope-rows
  "Which index rows a scope read may answer with, and which project-id a
   single-file write must key a file's rows under.

   A row whose file lies outside the scope's checkout, or inside a linked
   worktree nested under it, belongs to another checkout. A detector that
   enumerates the scope must not report it (CARTO-SCOPE-LEAK,
   an earlier bug report).

   Pure layer: `row-in-scope?`, `keep-scope-rows`, `owner-scope`.
   `scope-bounds` reads roots and worktree dirs through injected fns."
  (:require [clojure.string :as str]
            [hive-carto.cartography.worktree :as wt]
            [malli.core :as m]))

(def ScopeBounds
  "`:roots` are the checkouts the scope may answer from: its own root and,
   for a worktree scope, the parent's root, whose rows the worktree inherits.
   `:foreign` are linked-worktree roots whose rows answer for another scope."
  [:map
   [:roots [:vector :string]]
   [:foreign [:vector :string]]])

(defn row-in-scope?
  "True when `row` may answer a read bounded by `bounds`. A row with no file,
   or a relative one, cannot be placed and is kept: the guard drops only what
   it can prove foreign. Pure."
  [{:keys [roots foreign]} {:keys [file]}]
  (let [f (when (string? file) file)]
    (boolean
     (or (nil? f)
         (not (str/starts-with? f "/"))
         (empty? roots)
         (and (some #(wt/under? % f) roots)
              (not-any? #(wt/under? % f) foreign))))))

(defn keep-scope-rows
  "`rows` held to `bounds`: `{:rows kept :dropped n}`. nil or rootless bounds
   keep every row. Pure."
  [bounds rows]
  (if (or (nil? bounds) (empty? (:roots bounds)))
    {:rows (vec rows) :dropped 0}
    (let [kept (filterv #(row-in-scope? bounds %) rows)]
      {:rows kept :dropped (- (count rows) (count kept))})))

(defn scope-bounds
  "ScopeBounds for `scope-id`, or nil when it resolves to no root.
   `root-fn` is (pid -> abs dir | nil); `worktrees-fn` is (main dir ->
   [linked worktree dir ...]). A worktree scope's own root and its parent's
   root are allowed; every other linked worktree of the parent checkout is
   foreign."
  [scope-id {:keys [root-fn worktrees-fn]}]
  (when (and (string? scope-id) (not (str/blank? scope-id)))
    (let [parent (wt/parent-of scope-id)
          own    (root-fn scope-id)
          main   (if (= parent scope-id) own (root-fn parent))
          roots  (into [] (comp (filter string?) (distinct)) [own main])]
      (when (seq roots)
        {:roots   roots
         :foreign (into []
                        (comp (filter string?) (remove (set roots)) (distinct))
                        (when main (worktrees-fn main)))}))))

(defn owner-scope
  "The project-id a single-file write keys `file`'s rows under. A file inside
   a linked worktree of the SAME project as `project-id` answers that
   worktree's scope id (`worktree-of`: abs path -> WorktreeScope | nil), so a
   worktree file never lands under its parent's key. Any other file keeps
   `project-id`."
  [project-id file worktree-of]
  (or (when (and (string? file) (str/starts-with? file "/") (string? project-id))
        (when-let [{:keys [parent-id scope-id]} (worktree-of file)]
          (when (= parent-id (wt/parent-of project-id))
            scope-id)))
      project-id))

(m/=> row-in-scope? [:=> [:cat ScopeBounds :map] :boolean])
(m/=> keep-scope-rows [:=> [:cat [:maybe ScopeBounds] [:sequential :map]]
                       [:map [:rows [:vector :map]] [:dropped nat-int?]]])
(m/=> scope-bounds [:=> [:cat :any [:map [:root-fn ifn?] [:worktrees-fn ifn?]]]
                    [:maybe ScopeBounds]])
(m/=> owner-scope [:=> [:cat :any :any ifn?] :any])
