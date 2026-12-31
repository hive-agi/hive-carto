;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scope-source
  "Where a carto command's scope comes from when the caller named none.

   The MCP boundary injects the CALLER's working directory into every request
   (`:_caller_cwd`, normalized to `:-caller-cwd`); a caller may also pass
   `working_directory`. The server's own cwd is the project the MCP server was
   started in, which is almost never the project the caller is asking about, so
   it is the last resort, not the default.

   Resolution order, first that answers wins:
     1. :scope / :scopes              -> kept as given          :explicit
     2. :directory                    -> its nearest root       :explicit
     3. :file                         -> its project            :explicit
     4. caller cwd                    -> its nearest root       :caller-cwd
     5. server cwd                    -> its project            :server-cwd

   :paths alone narrows rows but names no project, so it takes its scope from
   step 4 or 5 while still being reported :explicit (the caller did say where
   to look). `resolve-scope` is pure: every filesystem question goes through
   the `ports` map, so the order is testable with plain data."
  (:require [clojure.string :as str]))

(def caller-cwd-keys
  "Param keys that carry the caller's working directory, highest priority
   first: the boundary's injection in its normalized and raw spellings, then
   the caller-supplied `working_directory` in both spellings."
  [:-caller-cwd :_caller_cwd :working-directory :working_directory])

(defn- present
  "`v` trimmed when it is a non-blank string, else nil."
  [v]
  (when (and (string? v) (not (str/blank? v)))
    (str/trim v)))

(defn caller-cwd
  "The caller's working directory carried by `params`, or nil."
  [params]
  (some #(present (get params %)) caller-cwd-keys))

(defn explicit?
  "True when the caller named where to look: a non-blank :scope or :directory
   or :file, a non-empty :scopes, or any :paths."
  [{:keys [scope scopes directory file paths]}]
  (boolean (or (present scope)
               (seq scopes)
               (present directory)
               (present file)
               (and paths (or (string? paths) (seq paths))))))

(defn resolve-scope
  "{:scope s-or-nil :scope-source kw} for `params`.

   `ports` (each a fn, any may be nil):
     :directory-root  dir    -> scope    for an explicit :directory
     :file-scope      params -> scope    for an explicit :file
     :caller-root     dir    -> scope    for the caller's cwd, nil when the
                                         cwd lies under no project
     :server-scope    params -> scope    the server-cwd derivation

   A :scope / :scopes the caller named is not resolved here: the answer is
   {:scope-source :explicit} with no :scope, and the caller's own value stands."
  [{:keys [scope scopes directory file] :as params}
   {:keys [directory-root file-scope caller-root server-scope]}]
  (let [call    (fn [f & args] (when f (apply f args)))
        cwd     (caller-cwd params)
        named   (explicit? params)
        source  (fn [fallback] (if named :explicit fallback))]
    (cond
      (or (present scope) (seq scopes))
      {:scope-source :explicit}

      (present directory)
      {:scope (call directory-root directory) :scope-source :explicit}

      (present file)
      {:scope (call file-scope params) :scope-source :explicit}

      :else
      (if-let [s (when cwd (call caller-root cwd))]
        {:scope s :scope-source (source :caller-cwd)}
        {:scope (call server-scope params) :scope-source (source :server-cwd)}))))

(defn inferred?
  "True when `scope-source` says the scope was inferred from the SERVER's
   working directory and nobody named it. `:derived-from-cwd` is the legacy
   spelling of `:server-cwd`."
  [scope-source]
  (contains? #{:server-cwd :derived-from-cwd "server-cwd" "derived-from-cwd"}
             scope-source))
