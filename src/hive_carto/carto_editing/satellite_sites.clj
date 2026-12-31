;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.satellite-sites
  "WHERE a function's contract is written — the one seam every satellite-aware
   refactor consumes.

   A `(m/=> subj …)` / `(s/fdef subj …)` satellite need not live in its
   subject's file. Each refactor path used to parse the subject's own file and
   nothing else, so a contract in a sibling namespace was left dangling by a
   rename, left behind by a move, and orphaned by a delete. Those paths ask
   HERE instead, and there is exactly one answer for all of them.

   Graph-first, source-authoritative:
     - the indexed `:has-schema` edges name every FILE that declares a contract
       for the qn, including files the subject's own namespace never mentions;
     - each such file is then PARSED, so the returned satellite is what the
       file says right now, not what the last scan recorded, and carries the
       `:written` spelling a rename has to preserve;
     - the subject's own file is always parsed too, so a satellite added since
       the last scan is still found and the resolver still answers when no
       store is registered at all.

   The graph is therefore a DISCOVERY index, never the evidence a rewrite acts
   on — a stale edge costs a wasted parse, never a wrong edit."
  (:require [hive-dsl.result :refer [rescue]]
            [hive-carto.carto-editing.attached-schema :as as]
            [hive-carto.carto-editing.queries :as cq]
            [rewrite-clj.zip :as z]
            [hive-carto.cartography.write-target :as write-target]))

(defn satellite-files
  "Distinct files that may declare a contract for `qn` IN THE CHECKOUT `scope`
   names: every file the indexed `:has-schema` edges point at, plus `file`
   (the subject's own) when given.

   Each file is first moved to that checkout's copy
   (`write-target/qn-write-file`), so under a linked worktree's scope (its
   `<pid>@<branch>` id or path) a parent index row's main-checkout path is
   answered with the worktree's own copy. A file the checkout holds no copy
   of (for example a contract file the worktree's branch deleted) is still
   named by its main path after that step. It is DROPPED, because it is not a
   site in this checkout: a rename must not refuse as :patch/outside-scope over
   it, and a strip must not write the main checkout. Rebasing happens before
   the set is built, so a parent row and the worktree's own copy of one file
   collapse to one entry. A scope that bounds no checkout (a bare project-id)
   drops nothing.

   `:schemas-fn` (default `cq/schemas-of`) is the `:has-schema` lookup port.
   Degrades to just `file` when the index is unavailable — an offline or
   unscanned workspace narrows the search, it does not fail it."
  [{:keys [qn scope file schemas-fn] :or {schemas-fn cq/schemas-of}}]
  (into #{}
        (comp (keep :file)
              (map #(write-target/qn-write-file scope %))
              (remove #(write-target/qn-write-refusal nil scope % "satellite-sites")))
        (cond-> (vec (rescue [] (schemas-fn {:qn qn :scope scope})))
          file (conj {:file file}))))

(defn satellite-sites
  "Every satellite bound to `qn`, wherever it is written, in (file, line, col)
   order. Each is a full linked satellite — `:subject`, `:qualifier`,
   `:written`, `:subject-qn`, `:link`, `:text`, `:head-name`, `:head-alias`,
   `:line`, `:col` — plus the `:file` it was read from.

   `qn` is matched against the RESOLVED subject qn, so a satellite written
   `alias/f` in one file and one written `f` in the fn's own file are both
   returned, each still describing how it is spelled where it lives.

   `read-fn` (default: guarded slurp) is injected for testability. A file that
   cannot be read contributes nothing; callers that must not half-apply
   compare `satellite-files` against the files actually returned.

   Ascending order is deliberate: a rewriting caller re-sorts descending so a
   length-changing edit never shifts a not-yet-applied position."
  ([opts] (satellite-sites opts (fn [p] (rescue nil (slurp p)))))
  ([{:keys [qn] :as opts} read-fn]
   (->> (satellite-files opts)
        (mapcat (fn [f]
                  (when-let [src (read-fn f)]
                    (mapv #(assoc % :file f) (as/attached-schemas src qn)))))
        (sort-by (juxt :file :line :col))
        vec)))

(defn foreign-sites
  "The satellites for `qn` that live OUTSIDE `file` — the ones a refactor that
   only ever parsed the subject's own file could not see, and the exact set a
   caller has to decide about (carry, repoint, strip) rather than silently
   leave behind.

   `file` is judged as the copy in the checkout `scope` names, the same copy
   `satellite-sites` reads, so a caller passing a parent row's main-checkout
   path under a worktree scope does not see the subject's own satellite as
   foreign."
  [{:keys [file scope] :as opts}]
  (let [own (write-target/qn-write-file scope file)]
    (into [] (remove #(= own (:file %))) (satellite-sites opts))))

(defn strip-plan
  "Per-file plan for removing every satellite bound to `qn`: {file new-source}
   for each file whose text actually changes. Files that carry no satellite for
   `qn`, and files that cannot be read, are absent.

   PURE — the caller writes. That split is what lets a delete verify the whole
   plan before touching disk and refuse loudly instead of half-applying: a
   cross-file contract must not be stripped from one sibling while another is
   left holding a satellite whose subject no longer exists.

   `qn` is matched against the resolved subject qn, so the subject's own bare
   satellite and a sibling's `alias/f` satellite are both removed."
  ([opts] (strip-plan opts (fn [p] (rescue nil (slurp p)))))
  ([{:keys [qn] :as opts} read-fn]
   (into {}
         (keep (fn [f]
                 (when-let [src (read-fn f)]
                   (let [out (as/strip-schemas src #{qn})]
                     (when (not= out src) [f out])))))
         (satellite-files opts))))

(defn repoint-text
  "Rewrite one satellite form's SUBJECT to `target-ns`-qualified.

   The rule every refactor applies to a satellite it does not own: a contract
   written in a sibling file is REPOINTED where it lives, never relocated into
   the target — rewriting someone else's file to move their content is the more
   surprising half, and a contract is about a subject, not about a location.
   Fully qualified, so the sibling needs only a plain require of the target ns
   and no alias has to be invented in a file the refactor does not own.

   The subject is the form's second child by definition of a satellite, so the
   rewrite addresses it positionally and can never touch a same-named key
   inside the schema body. Returns `text` unchanged when it does not parse, so
   a caller round-trips the original rather than writing something malformed."
  [text target-ns subject]
  (rescue text
    (-> (z/of-string text)
        z/down
        z/right
        (z/replace (symbol (str target-ns "/" subject)))
        z/root-string)))
