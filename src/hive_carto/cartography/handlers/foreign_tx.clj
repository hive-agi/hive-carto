;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.foreign-tx
  "The BOUNDARY of a foreign-tier transaction: refactor-tx and rename-symbol
   for declarations a language tier owns.

   The shape is snapshot -> plan -> write -> gate -> gate -> commit, with a
   rollback on either gate:

     plan     every file's new content, pure, each op gated by the tier's
              own formatter (`carto-editing.foreign-tx/plan-tx`)
     check    the tier's MODULE gate on the written tree: formatter sweep,
              vet, build, tests (`ILangCheck`); its output is quoted back
     iso      the module re-indexed through the tier and diffed against the
              index taken before the write; an edge nobody owns and nobody
              declared refuses the transaction

   Nothing stays on disk unless both gates pass, and a gate the tier does not
   declare is REPORTED as skipped rather than claimed.

   Every handler answers nil when the request is not the foreign tier's, and
   nil is the fall-through signal the Clojure handler keeps its behaviour on.
   Effects go through `foreign-ops/*workspace*` and the two dynamic seams
   below, read at CALL time."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.foreign-tx :as tx]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.common :refer [text-result error-result]]
            [hive-carto.cartography.handlers.foreign-ops :as fo]
            [hive-carto.cartography.lang.ports :as ports]
            [hive-carto.cartography.lang.schema :as ls]
            [hive-carto.cartography.lang.tier :as lang-tier]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.foreign-op-facts :as facts]
            [hive-carto.carto-editing.operation-events :as ops]
            [hive-carto.carto-editing.foreign-observe :as observe]
            [hive-carto.cartography.lang.backend :as backend]
            [hive-carto.carto-editing.foreign-form :as foreign]
            [hive-carto.carto-editing.rename-sites :as rename-sites]))

;; =============================================================================
;; Seams
;; =============================================================================

(def ^:dynamic *root-of*
  "project-id -> the directory the tier indexes and checks. Holds a fn; a
   test binds a map lookup."
  (fn [pid] (:project-dir (config/resolve-scan-scope pid))))

;; =============================================================================
;; Collect
;; =============================================================================

(defn- locate-all
  "{qn ForeignTarget} for every qn a foreign tier owns, and the qns none does."
  [qns pid]
  (reduce (fn [acc qn]
            (if-let [t (fo/*locate* qn pid)]
              (assoc-in acc [:targets qn] (assoc t :scope pid))
              (update acc :missing conj qn)))
          {:targets {} :missing []}
          qns))

(defn- header-tiers
  "Tiers claiming the files of ops that carry no qn.

   `:edit-imports` addresses a FILE, so it resolves to no target and leaves
   `locate-all` empty. Without this an imports-only transaction looks like a
   request no foreign tier owns, and falls through to the Clojure path in
   silence."
  [ops]
  (into #{}
        (keep (fn [{:keys [op file]}]
                (when (and (= :edit-imports op) (string? file)
                           (lang-tier/any-tier?))
                  (lang-tier/tier-for-path file))))
        ops))

(defn- op-files
  "Every file the ops touch. A declaration op's file comes from its resolved
   target; a file-addressed op carries its own. Mirrors `plan-tx`'s grouping,
   so the snapshot covers exactly the files the plan will rewrite."
  [ops targets]
  (distinct (keep (fn [{:keys [op qn file]}]
                    (if (= :edit-imports op) file (:file (get targets qn))))
                  ops)))

(defn- read-all
  [files]
  (reduce (fn [acc f]
            (let [s (ports/read-source fo/*workspace* f)]
              (if (ls/failure? s) (reduced s) (assoc acc f s))))
          {}
          files))

(defn- abs-file [root rel] (str root "/" rel))

;; =============================================================================
;; The two gates and the rollback
;; =============================================================================

(defn- write-all!
  [files originals]
  (reduce (fn [acc [f content]]
            (let [out (ports/write-source! fo/*workspace* f content
                                           (fg/content-hash (get originals f)))]
              (if (ls/failure? out)
                (reduced (assoc out :file f :written acc))
                (conj acc f))))
          []
          files))

(defn- rollback!
  [originals written]
  (doseq [f written]
    (ports/write-source! fo/*workspace* f (get originals f))))

(defn- check-gate
  "The tier's module gate, or `{:skipped :no-check-entry}` when the tier
   declares none."
  [tier root files opts]
  (let [out (if (satisfies? ports/ILangCheck tier)
              (ports/check-module tier root (vec files) opts)
              {:error "tier has no module check" :reason :entry-absent})]
    (cond
      (= :entry-absent (:reason out)) {:skipped :no-check-entry}
      (ls/failure? out)               out
      :else                           out)))

(defn- iso-gate
  "Re-index through the tier and diff. `{:skipped ...}` when the tier cannot
   index or the before-index was unavailable."
  [tier root before diff-opts]
  (if (or (nil? before) (ls/failure? before))
    {:skipped :no-index-before}
    (let [after (ports/index-module tier root {})]
      (if (ls/failure? after)
        {:skipped :no-index-after :detail (:error after)}
        (assoc (tx/edge-diff before after diff-opts) :after after)))))

(defn- commit!
  "Write, run both gates, roll back on either, reindex on success. Answers the
   report map (never a text-result): the callers project it.

   `:on-verify`, when given, is called with no arguments once every file is
   written and before the first gate runs."
  [{:keys [tier root pid files originals check-opts diff-opts reindex? on-verify]}]
  (let [before  (when (satisfies? ports/ILangIndex tier)
                  (ports/index-module tier root {}))
        written (write-all! files originals)]
    (if (ls/failure? written)
      (do (rollback! originals (:written written))
          {:ok? false :error (str "write failed: " (:error written))
           :reason (:reason written) :file (:file written)
           :rolled-back? (boolean (seq (:written written)))})
      (let [_     (when on-verify (on-verify))
            check (check-gate tier root (keys files) check-opts)]
        (cond
          (ls/failure? check)
          (do (rollback! originals written)
              {:ok? false :rolled-back? true :gate :check
               :error (str "module check could not run: " (:error check))})

          (false? (:ok check))
          (do (rollback! originals written)
              {:ok? false :rolled-back? true :gate :check :check check
               :error (str "module check failed at "
                           (some->> (:runs check) (remove :ok) first :gate)
                           "; nothing was kept")})

          :else
          (let [iso (iso-gate tier root before diff-opts)]
            (if (false? (:ok iso))
              (do (rollback! originals written)
                  {:ok? false :rolled-back? true :gate :iso
                   :check (if (:skipped check) {:skipped (:skipped check)} check)
                   :violations (:violations iso)
                   :error (str "the module graph changed where no op reaches: "
                               (count (:violations iso))
                               " undeclared edge change(s); declare them with"
                               " :allowed-new-edges / :allowed-removed-edges, or narrow the ops")})
              (cond-> {:ok? true
                       :files-changed (vec (keys files))
                       :check (if (:skipped check) {:skipped (:skipped check)} check)
                       :iso   (if (:skipped iso)
                                {:skipped (:skipped iso)}
                                {:added (:added iso) :removed (:removed iso)})}
                (not (false? reindex?)) (assoc :reindex (ports/reindex! fo/*workspace* pid))))))))))

(defn- allowed-set
  [params]
  (into #{}
        (keep (fn [e]
                (let [from (or (:from e) (:caller e)) to (or (:to e) (:callee e))
                      rel  (some-> (:rel e) keyword)]
                  (when (and (string? from) (string? to))
                    (if rel [from to rel] [from to])))))
        (concat (:allowed-new-edges params) (:allowed_new_edges params)
                (:allowed-removed-edges params) (:allowed_removed_edges params))))

(defn- plan-context
  "Correlation-stable operation context of one transaction on scope PID."
  [pid command preview?]
  (ops/operation-context {:scope pid :command command :preview? preview?}))

(defn- announce-plan!
  "Emit the planned fact of a preview. The plan is on the table and nothing
   is written, so a preview closes here."
  [context plan forms]
  (ops/emit! [(ops/planned-fact context (facts/intent-payload plan forms))]))

(defn- observed-commit!
  "`commit!` bracketed by the operation facts of its lifecycle and, on success,
   journaled as an ActionCommit (`foreign-observe/observe-commit!`): started
   once the pre-images are held, a `:verify` stage once the files are written
   and the gates are about to run, then completed, or failed and rolled back.
   A rolled-back or failed transaction appends nothing to the action log.
   Facts go through `ops/emit!`, which never throws, so observing cannot
   change the answer. Answers the `commit!` report, plus `:journaled?` and
   `:commit-id` on success."
  [context plan forms originals commit-args]
  (observe/observe-commit! commit! context plan forms originals commit-args))

;; =============================================================================
;; refactor-tx
;; =============================================================================

(defn run-ops!
  "Plan and commit normalized `ops` over resolved `targets` ({qn ForeignTarget})
   on ONE tier: the shared body of `refactor-tx` and the structural rewrite.
   Answers a text-result. `:command` names the verb in the answer, `:extra`
   is merged into it.

   The transaction is observable: a preview emits the planned operation fact;
   a commit emits started, a verify stage and its terminal facts (see
   `observed-commit!`)."
  [{:keys [pid tier root targets ops params command extra]}]
  (let [{:keys [preview? skip-tests? reindex?]} params
        command   (or command "refactor-tx")
        files     (op-files ops targets)
        originals (read-all files)]
    (if (ls/failure? originals)
      (error-result (:error originals))
      (let [plan (tx/plan-tx ops targets originals tier)]
        (cond
          (ls/failure? plan)
          (error-result (str command " (" (name (ports/language tier)) "): "
                             (when (:qn plan) (str (:qn plan) ": ")) (:error plan))
                        {:reason (:reason plan) :op (:op plan)})

          preview?
          (do
            (announce-plan! (plan-context pid command true) plan nil)
            (text-result (merge {:command   command :ok? true :preview? true
                                 :mode      :foreign-tier :language (ports/language tier)
                                 :scope     pid
                                 :ops       (:ops plan)
                                 :verified? (:verified? plan)
                                 :files-changed (vec (keys (:files plan)))
                                 :new-content (:files plan)}
                                extra)))

          :else
          (let [report (observed-commit!
                        (plan-context pid command false) plan nil originals
                        {:tier tier :root root :pid pid
                         :files (:files plan) :originals originals
                         :check-opts {:skip-tests? (boolean skip-tests?)}
                         :diff-opts {:touched (into #{} (comp (filter #(= :write-form (:op %))) (map :qn)) ops)
                                     :deleted (into #{} (comp (filter #(= :delete-form (:op %))) (map :qn)) ops)
                                     :allowed (allowed-set params)}
                         :reindex? reindex?})]
            (text-result (merge {:command command :mode :foreign-tier
                                 :language (ports/language tier) :scope pid
                                 :preview? false :ops (:ops plan)
                                 :verified? (:verified? plan)}
                                extra
                                report))))))))

(defn refactor-tx
  "Run `:ops` as one transaction on the foreign tier, or nil when no op
   targets a declaration a foreign tier owns.

   Ops spanning a foreign declaration AND a Clojure one are refused: a
   transaction is one language, because its gates are that language's.

   An op may address a FILE rather than a declaration (`:edit-imports`). Such
   an op resolves to no target, so the tier is read from the file instead;
   otherwise an imports-only transaction falls through to the Clojure path
   without saying so.

   A backend that does not declare `:write?` refuses the transaction through
   `backend/tier-refusal` before anything is planned."
  [{:keys [ops scope] :as params}]
  (when (and (sequential? ops) (seq ops) (every? map? ops))
    (let [norm (mapv tx/normalize-op ops)
          pid  (config/resolve-scope-or-pwd scope)
          {:keys [targets missing]} (locate-all (filter string? (map :qn norm)) pid)
          htiers (header-tiers norm)]
      (when (or (seq targets) (seq htiers))
        (if (seq missing)
          (error-result (str "refactor-tx (foreign tier): ops target " (str/join ", " (keys targets))
                             " on a language tier, but " (str/join ", " missing)
                             " resolve to no foreign declaration; a transaction is one language"))
          (let [bad  (tx/validate-ops norm)
                tier (tx/one-tier targets htiers)
                root (*root-of* pid)
                denied (when-not (ls/failure? tier) (backend/tier-refusal :refactor-tx tier))]
            (cond
              bad                  (error-result (str "refactor-tx (foreign tier): " (:error bad)))
              (ls/failure? tier)   (error-result (str "refactor-tx (foreign tier): " (:error tier)))
              denied               (error-result (:error denied) (select-keys denied [:reason :backend :capability]))
              (not (string? root)) (error-result (str "refactor-tx (foreign tier): no project directory for " pid))
              :else (run-ops! {:pid pid :tier tier :root root :targets targets
                               :ops norm :params params :command "refactor-tx"}))))))))

;; =============================================================================
;; rename-symbol
;; =============================================================================

(defn- rename-refusal
  "Promote: Failure `f` as rename-symbol words it. `:reason` is always
   present; what a caller can retry with rides along when there is any."
  ([f] (rename-refusal f nil))
  ([f file]
   (merge (select-keys f [:left-alone :min-confidence])
          {:error  (str "rename-symbol: " (when file (str file ": ")) (:error f))
           :reason (:reason f)})))

(defn- stage-admit
  "Collect: the request is one this tier can rename at all."
  [{:keys [tier root pid new-name] :as ctx}]
  (let [lang (name (ports/language tier))]
    (cond
      (or (not (string? new-name)) (not (re-matches #"[A-Za-z_][A-Za-z0-9_]*" new-name)))
      {:error (str "rename-symbol (" lang "): new-name " (pr-str new-name) " is not an identifier")}

      (not (satisfies? ports/ILangRefs tier))
      {:error (str "rename-symbol: the " lang
                   " tier cannot enumerate references, so a rename cannot be planned")}

      :else
      (or (some-> (backend/tier-refusal :rename-symbol tier)
                  (select-keys [:error :reason :backend :capability]))
          (when-not (string? root)
            {:error (str "rename-symbol: no project directory for " pid)})
          ctx))))

(defn- stage-ids
  "Collect: the declarations the rename carries along, read off the module's
   own index."
  [{:keys [tier root qn force?] :as ctx}]
  (let [before (when (satisfies? ports/ILangIndex tier) (ports/index-module tier root {}))
        rset   (tx/rename-set qn (if (ls/failure? before) {} before) force?)]
    (if (ls/failure? rset)
      (rename-refusal rset)
      (merge ctx (select-keys rset [:ids :follows])))))

(defn- stage-refs
  "Collect: the sites the tier reports, one vector per declaration, each
   `:file` absolute."
  [{:keys [tier root ids] :as ctx}]
  (let [answers  (mapv #(ports/refs-of tier root % {}) ids)
        absolute (fn [site] (update site :file #(abs-file root %)))]
    (if-let [bad (first (filter ls/failure? answers))]
      (rename-refusal bad)
      (assoc ctx :sites (mapv #(mapv absolute (:sites %)) answers)))))

(defn- stage-judge
  "Promote: the sites to splice and the ones left alone. A preview names the
   uncertain ones; a write is held by them until the caller states a
   threshold."
  [{:keys [sites min-confidence preview?] :as ctx}]
  (let [judged (rename-sites/judge sites min-confidence)
        out    (if (or preview? (ls/failure? judged))
                 judged
                 (rename-sites/held judged min-confidence))]
    (if (ls/failure? out) (rename-refusal out) (assoc ctx :judged out))))

(defn- stage-read
  "Collect: the pre-images of every file a site is spliced in."
  [{:keys [judged] :as ctx}]
  (let [by-file   (group-by :file (:splice judged))
        originals (read-all (keys by-file))]
    (if (ls/failure? originals)
      (select-keys originals [:error])
      (assoc ctx :by-file by-file :originals originals))))

(defn- stage-splice
  "Pipeline: every file's new content, or the first splice that missed."
  [{:keys [by-file originals new-name] :as ctx}]
  (let [out (reduce (fn [acc [f sites]]
                      (let [content (tx/splice-sites (get originals f) sites new-name)]
                        (if (ls/failure? content)
                          (reduced (rename-refusal content f))
                          (assoc-in acc [:planned f] content))))
                    {:planned {}}
                    by-file)]
    (if (ls/failure? out) out (merge ctx out))))

(defn- stage-verify
  "Pipeline: the tier's own postcondition over every planned file."
  [{:keys [tier planned originals] :as ctx}]
  (let [verdict (fn [[f content]]
                  (let [v (ports/verify-source* tier content {:input (get originals f)})]
                    (when (ls/failure? v) (assoc v :file f))))]
    (if-let [gate (some verdict planned)]
      (cond-> {:error  (str "rename-symbol (" (name (ports/language tier)) "): "
                            (:file gate) ": " (:error gate))
               :reason (:reason gate)}
        (ports/input-not-formatted? gate) (assoc :input-not-formatted? true))
      ctx)))

(def ^:private rename-stages
  "Pipeline: a rename up to the plan, in order; nothing is written by it."
  [stage-admit stage-ids stage-refs stage-judge stage-read stage-splice stage-verify])

(defn- renamed-ids
  "Promote: {old id, new id} of a planned rename."
  [{:keys [ids new-name]}]
  (into {} (map (juxt identity #(tx/renamed-qn % new-name))) ids))

(defn- rename-answer
  "Promote: what a preview and a write both say about a planned rename. The
   threshold and the sites left alone appear only where the tier graded."
  [{:keys [tier qn new-name follows judged] :as ctx}]
  (let [{:keys [splice left-alone min-confidence]} judged]
    (cond-> {:command "rename-symbol" :mode :foreign-tier :language (ports/language tier)
             :qn qn :new-name new-name :renamed (renamed-ids ctx)
             :follows follows :sites (count splice)}
      min-confidence   (assoc :min-confidence min-confidence)
      (seq left-alone) (assoc :left-alone left-alone))))

(defn- rename-plan
  "Promote: the plan the operation facts describe. A rename has no per-op
   rows, so it names the ids it renames."
  [{:keys [planned ids]}]
  {:files planned :ops (mapv (fn [id] {:op :rename-symbol :qn id}) ids)})

(defn- preview-rename!
  "Boundary: announce the planned rename and answer it; nothing is written."
  [{:keys [pid planned] :as ctx}]
  (announce-plan! (plan-context pid "rename-symbol" true) (rename-plan ctx) nil)
  (merge (rename-answer ctx)
         {:ok? true :preview? true
          :files-changed (vec (keys planned)) :new-content planned}))

(defn- commit-rename!
  "Boundary: write the planned rename through both gates."
  [{:keys [tier root pid planned originals qn new-name skip-tests? reindex?] :as ctx}]
  (merge (rename-answer ctx)
         {:preview? false}
         (observed-commit!
          (plan-context pid "rename-symbol" false) (rename-plan ctx) nil originals
          {:tier tier :root root :pid pid
           :files planned :originals originals
           :check-opts {:skip-tests? (boolean skip-tests?)}
           :diff-opts {:renamed (renamed-ids ctx)}
           :journal-meta {:qn qn :new-name new-name}
           :reindex? reindex?})))

(defn rename-symbol
  "Boundary: rename a foreign declaration where its tier is sure of it, or nil
   when the qn is not foreign.

   The sites come from the tier's own front end (`ILangRefs`), so a use
   through a value, a method value or a qualified import all count. A tier may
   grade them: sites from `:min-confidence` up are spliced (default
   `rename-sites/grades`), the rest are answered under `:left-alone` with
   file, line and grade. While one of those may be a use, a write is refused
   as `:uncertain-sites` until the caller states `:min-confidence`. A tier
   that grades nothing is spliced in full.

   An interface method's rename follows to every implementer; an
   implementer's own rename is refused unless `:force? true`, because it
   would silently stop satisfying the interface."
  [{:keys [qn function scope preview?] :as params}]
  (let [qn  (or qn function)
        pid (config/resolve-scope-or-pwd scope)]
    (when (and (string? qn) (not (str/blank? qn)))
      (when-let [target (fo/*locate* qn pid)]
        (let [ctx (foreign/run-stages
                   (merge (select-keys params [:new-name :min-confidence :preview? :force?
                                               :skip-tests? :reindex?])
                          {:qn qn :pid pid :tier (:tier target) :root (*root-of* pid)})
                   rename-stages)]
          (cond
            (ls/failure? ctx) (error-result (:error ctx) (dissoc ctx :error))
            preview?          (text-result (preview-rename! ctx))
            :else             (text-result (commit-rename! ctx))))))))
