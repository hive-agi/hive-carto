;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.text-tx
  "refactor-tx over TEXT ops: :raw-splice, :find-replace and :coll-insert,
   N of them across N files for about the cost of one
   (CARTO-BATCH-WRITE P3).

   The transaction runs in named stages, each timed into the answer's
   :stages map (ms):

     :plan    every op planned IN MEMORY, in order, over an overlay
              {path source}. A file's first op reads it from disk; every
              later op on that file plans against the bytes the earlier ops
              left. The planners are the commands' own pure ones
              (`find-replace/plan`, `coll-insert/plan`, hive-shape
              `splice-source` with `raw-splice/requested-ranges`), so an op
              in a transaction means exactly what the command means alone.
              The first op that fails to plan ends the transaction with
              NOTHING written.
     :verdict each changed file's FINAL bytes judged once by the tier that
              gates its writes (hive-shape `source-verdict`), with
              {:input base} so a file that was already unclean is told apart.
     :write   every file's lock taken in sorted stripe order
              (`file-guard/with-file-locks`), every file compared against
              the hash it was planned from (a drift refuses, nothing
              written), then every file written atomically under one write
              journal.
     :journal ONE ActionCommit whose snapshot holds every file's pre-image,
              with the journal's post-images, so one action_undo restores
              every file byte-exactly (and refuses a file edited since).
              A failed write or journal rolls every file back; when that
              rollback fails too the answer is :applied? true with
              :files-left-modified, :journaled? false, :undo-available? false.
     :index   ONE post-write pass for all files (`post-write-tx`): every file
              indexed and one KG re-projection, outside the file locks.

   Ops of other kinds are not mixed in: a transaction is text ops only or
   structural ops only, so its undo and its rollback each have one meaning."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.artisan.action-algebra.commit :as commit]
            [hive-carto.carto-editing.file-diff :as file-diff]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-carto.carto-editing.patch-scope :as patch-scope]
            [hive-carto.carto-editing.post-write-tx :as post-write-tx]
            [hive-carto.cartography.admission :as admission]
            [hive-carto.cartography.file-scope :as file-scope]
            [hive-carto.cartography.handlers.coll-insert :as coll-insert]
            [hive-carto.cartography.handlers.common :refer [coerce-int]]
            [hive-carto.cartography.handlers.find-replace :as find-replace]
            [hive-carto.cartography.handlers.raw-splice :as raw-splice]))

(def text-op-kinds
  "The op kinds this transaction runs."
  #{:raw-splice :find-replace :coll-insert})

(defn op-kind
  "The op keyword of an op-spec (kw, \"kw\" or \":kw\"), or nil."
  [{:keys [op]}]
  (cond
    (keyword? op) op
    (string? op)  (keyword (str/replace op #"^:" ""))
    :else         nil))

(defn text-op?
  "True when op-spec SPEC is a text op."
  [spec]
  (contains? text-op-kinds (op-kind spec)))

(def ^:dynamic *journal!*
  "Journal port, (fn [action snapshot files ctx]) -> Result. Holds the Var, so
   hot reload and test bindings reach every call."
  #'commit/record-snapshot-action!)

(def ^:dynamic *write!*
  "File write port, (fn [path content]) -> nil, throwing on failure. Holds
   the Var, so hot reload and test bindings reach every call."
  #'fg/atomic-write!)

;; =============================================================================
;; Stage timing
;; =============================================================================

(defmacro ^:private timed
  "Evaluate BODY, adding its wall time in ms under STAGE in the atom STAGES."
  [stages stage & body]
  `(let [t0# (System/nanoTime)]
     (try ~@body
          (finally
            (swap! ~stages assoc ~stage
                   (/ (Math/round (/ (- (System/nanoTime) t0#) 1e4)) 100.0))))))

;; =============================================================================
;; Paths
;; =============================================================================

(defn- resolve-path
  "Canonical absolute path of an op's :file. Under a scope whose root
   resolves, the path is resolved and CONTAINED there (:patch/outside-scope
   otherwise); without one it must be absolute. -> r/ok path | r/err."
  [file scope]
  (let [root (when-not (str/blank? (str scope))
               (patch-scope/scope->canonical-root scope))]
    (cond
      (str/blank? (str file))
      (r/err :text-tx/file-missing {:message ":file is required for every text op"})

      (and root (r/ok? root))
      (patch-scope/normalize-file-under-root (:ok root) (str file))

      (.isAbsolute (io/file (str file)))
      (r/ok (fg/canonical-path file))

      :else
      (r/err :text-tx/unresolvable-file
             {:file file :message (str file " is relative and no scope root resolves it")}))))

;; =============================================================================
;; Pure planning, one op at a time over the overlay
;; =============================================================================

(defn- splice-source
  []
  (requiring-resolve 'hive-shape.edit.raw-splice/splice-source))

(defmulti plan-op
  "Plan one text op against SOURCE, the bytes earlier ops left in its file.
   -> {:ok {:source new-source ...facts}} | {:error {:reason kw :message s}}."
  (fn [kind _spec _source] kind))

(defmethod plan-op :raw-splice [_ {:keys [new-text] :as spec} source]
  (let [ranges (raw-splice/requested-ranges source spec)]
    (cond
      (not (string? new-text))
      {:error {:reason :raw-splice/new-text :message "Provide string :new-text (empty is allowed)"}}

      (not (or (:line-range ranges) (:byte-range ranges)))
      {:error {:reason :raw-splice/range :message "Provide one line/col range or UTF-8 byte range"}}

      :else
      (let [res ((splice-source) source (merge {:new-text new-text} ranges))]
        (if (:error res)
          {:error {:reason (or (:reason res) :raw-splice/invalid-range) :message (:error res)}}
          {:ok {:source (:source res) :deleted-text (:deleted-text res)}})))))

(defmethod plan-op :find-replace [_ {:keys [find replace expect]} source]
  (let [expect (if (some? expect) (coerce-int expect) 1)]
    (cond
      (not (and (string? find) (pos? (count find))))
      {:error {:reason :find/blank :message "Provide non-empty string :find"}}

      (not (string? replace))
      {:error {:reason :find/replace :message "Provide string :replace (empty deletes the match)"}}

      (not (and (integer? expect) (pos? expect)))
      {:error {:reason :find/expect :message (str ":expect must be a positive integer, got " (pr-str expect))}}

      :else
      (let [p (find-replace/plan source find replace expect)]
        (if-let [e (:error p)]
          {:error e}
          {:ok {:source (get-in p [:ok :new-source])
                :count  (get-in p [:ok :count])
                :lines  (get-in p [:ok :lines])}})))))

(defmethod plan-op :coll-insert [_ {:keys [qn element index coll-path] nm :name :as spec} source]
  (let [nm   (or nm (when qn (subs (str qn) (inc (or (str/last-index-of (str qn) "/") -1)))))
        path (let [p (or coll-path (:path spec))]
               (cond (nil? p) [] (sequential? p) (vec p) :else [p]))]
    (if (or (str/blank? nm) (not (and (string? element) (not (str/blank? element)))))
      {:error {:reason :coll/no-target :message "coll-insert needs :name (or :qn) and :element"}}
      (let [p (try (coll-insert/plan {:source source :name nm :path path :element element :index index})
                   (catch Exception e {:error {:reason :coll/unparseable :message (ex-message e)}}))]
        (if-let [e (:error p)]
          {:error e}
          {:ok {:source (get-in p [:ok :new-source]) :kind (get-in p [:ok :kind])}})))))

(defn- read-base
  "The bytes of PATH on disk, for the overlay's first touch of it."
  [path]
  (let [f (io/file path)]
    (if (.isFile f)
      (r/ok (slurp f))
      (r/err :text-tx/file-not-found {:file path :message (str path " does not exist")}))))

(defn- plan-step
  "Plan op IDX into the overlay. -> (r/ok overlay') | r/err naming the op."
  [{:keys [overlay scope]} idx spec]
  (let [kind (op-kind spec)
        fail (fn [reason message]
               (r/err :text-tx/plan-failed
                      {:failed-op idx :op kind :reason reason :message
                       (str "op #" idx " (" (name kind) "): " message
                            ". Nothing was written.")}))
        path (resolve-path (:file spec) scope)]
    (if (r/err? path)
      (fail (:error path) (or (:message path) (str (:error path))))
      (let [path (:ok path)
            base (if-let [entry (get overlay path)] (r/ok (:current entry)) (read-base path))]
        (if (r/err? base)
          (fail (:error base) (:message base))
          (let [res (plan-op kind spec (:ok base))]
            (if-let [e (:error res)]
              (fail (:reason e) (:message e))
              (r/ok (-> overlay
                        (update path #(or % {:base (:ok base) :ops []}))
                        (update path assoc :current (get-in res [:ok :source]))
                        (update-in [path :ops] conj idx)
                        (vary-meta update ::results (fnil conj [])
                                   (merge {:op-index idx :op kind :file path}
                                          (dissoc (:ok res) :source))))))))))))

(defn plan-ops
  "Plan every op of OP-SPECS in order over an empty overlay. Pure apart from
   reading each file once. -> (r/ok {path {:base :current :ops [idx]}}), its
   per-op facts as ::results metadata, or the first op's planning err."
  [op-specs scope]
  (reduce (fn [acc [idx spec]]
            (let [res (plan-step {:overlay (:ok acc) :scope scope} idx spec)]
              (if (r/err? res) (reduced res) res)))
          (r/ok (with-meta {} {::results []}))
          (map-indexed vector op-specs)))

(defn changed
  "Pure: the overlay entries whose final bytes differ from the disk base."
  [overlay]
  (into (sorted-map) (filter (fn [[_ {:keys [base current]}]] (not= base current))) overlay))

;; =============================================================================
;; Verdict, write, journal
;; =============================================================================

(defn- verdicts
  "The gating tier's verdict over each changed file's final bytes.
   -> nil when all are valid, else the refusal err."
  [files]
  (let [sv (requiring-resolve 'hive-shape.fs.ops/source-verdict)]
    (when-let [bad (seq (keep (fn [[path {:keys [base current]}]]
                                (let [v (sv path current {:input base})]
                                  (when-not (:valid? v) {:file path :diagnostic v})))
                              files))]
      (r/err :text-tx/post-plan-invalid
             {:invalid (vec bad)
              :message (str "the planned bytes of " (:file (first bad))
                            " are rejected by its tier; nothing was written")}))))

(defn- drift
  "Files whose disk hash is no longer the base they were planned from."
  [files]
  (vec (for [[path {:keys [base]}] files
             :let [actual (fg/file-hash path) expected (fg/content-hash base)]
             :when (not= actual expected)]
         {:file path :expected-hash expected :actual-hash actual})))

(defn- write-all!
  "Inside the locks: CAS, then atomic-write every file under one journal.
   -> (r/ok {:snapshot :post-images}) | r/err, every file restored on a
   failed write."
  [files]
  (let [conflicts (drift files)]
    (if (seq conflicts)
      (r/err :patch/conflict
             {:conflicts conflicts
              :message (str "carto edit refused: " (:file (first conflicts))
                            " changed since the edit was planned. Re-read it and plan again."
                            " Nothing was written.")})
      (let [snapshot (into {} (map (fn [[p {:keys [base]}]] [p base])) files)
            journal  (fg/new-journal)]
        (fg/with-guarded-writes journal
          (try
            (admission/check-cancelled!)
            (doseq [[p {:keys [current]}] files]
              (*write!* p current))
            (r/ok {:snapshot snapshot :post-images @journal})
            (catch Throwable t
              (r/err :text-tx/write-failed
                     {:message  (str "write failed: " (or (ex-message t) t))
                      :rollback (patch-apply/rollback-report! snapshot @journal)}))))))))

(defn- journal!
  "ONE ActionCommit holding every file's snapshot. A failure rolls every
   file back. -> (r/ok commit-id) | r/err."
  [{:keys [snapshot post-images]} op-specs scope]
  (let [files  (vec (keys snapshot))
        action {:action/verb :text-tx
                :ops   (mapv (fn [s] (-> (select-keys s [:op :file]) (update :op #(some-> % name)))) op-specs)
                :files files}
        res    (try (*journal!* action snapshot files
                                {:scope scope :defer-reprojection? true :post-images post-images})
                    (catch Exception e (r/err :journal-failed {:message (or (ex-message e) (str e))})))]
    (if (r/ok? res)
      (r/ok (get-in res [:ok :commit-id]))
      (r/err :text-tx/journal-failed
             {:detail   (pr-str res)
              :message  "the transaction could not be journaled"
              :rollback (patch-apply/rollback-report! snapshot post-images)}))))

(defn- locked-write!
  "Lock every file (sorted stripes), write and journal. -> r/ok | r/err."
  [files op-specs scope stages]
  (try
    (fg/with-file-locks (keys files)
      (r/let-ok [written (timed stages :write (write-all! files))
                 cid     (timed stages :journal (journal! written op-specs scope))]
        (r/ok (assoc written :commit-id cid))))
    (catch clojure.lang.ExceptionInfo e
      (if (fg/locked-error? e)
        (r/err :carto/file-locked {:message (ex-message e)})
        (throw e)))))

;; =============================================================================
;; Entry
;; =============================================================================

(defn left-modified
  "Pure: the files a rollback REPORT (`patch-apply/rollback-report!`) left
   holding this transaction's bytes or someone else's: failed restores and
   conflicts, sorted."
  [report]
  (vec (sort (distinct (concat (:failed report) (map :file (:conflicts report)))))))

(defn- rollback-fields
  "Answer fields for an err carrying a :rollback report. A clean rollback is
   :applied? false. Otherwise :applied? true with :files-left-modified, no
   journal entry and no undo: the caller must inspect those files."
  [{:keys [rollback message]}]
  (cond
    (nil? rollback) {:applied? false}

    (:ok? rollback)
    {:applied? false :rollback-ok? true
     :message (str message "; every file was restored")}

    :else
    (let [left (left-modified rollback)]
      {:applied?            true
       :journaled?          false
       :undo-available?     false
       :rollback-ok?        false
       :files-left-modified left
       :message             (str message "; rollback failed, " (count left)
                                 " file(s) left modified with no journal entry: "
                                 (str/join ", " left))
       :next                "inspect the files-left-modified before retrying; action_undo cannot restore them"})))

(defn- refusal
  [stages err]
  (merge {:command "refactor-tx" :mode "text-tx" :ok? false
          :error (:error err) :stages @stages}
         (dissoc err :error :rollback)
         (rollback-fields err)))

(defn run-text-tx!
  "Run OP-SPECS (text ops only) as one transaction under SCOPE. See the ns
   doc. -> an answer map (never throws for a refusal)."
  [op-specs {:keys [scope preview?]}]
  (let [stages  (atom {})
        planned (timed stages :plan (plan-ops op-specs scope))]
    (if (r/err? planned)
      (refusal stages planned)
      (let [overlay (:ok planned)
            results (::results (meta overlay))
            files   (changed overlay)
            base    {:command "refactor-tx" :mode "text-tx" :scope scope
                     :ops-executed (count op-specs)
                     :files-changed (vec (keys files))
                     :results results
                     :hunks (into {} (map (fn [[p {:keys [base current]}]]
                                            [p (file-diff/hunk-count base current)]))
                                  files)}
            invalid (timed stages :verdict (verdicts files))]
        (cond
          invalid (refusal stages invalid)

          preview? (assoc base :ok? true :preview? true :applied? false :stages @stages)

          (empty? files) (assoc base :ok? true :applied? false :noop? true :stages @stages)

          :else
          (let [jscope  (file-scope/write-scope (first (keys files)) scope)
                written (locked-write! files op-specs jscope stages)]
            (if (r/err? written)
              (refusal stages written)
              (let [cid   (:commit-id (:ok written))
                    index (timed stages :index
                                 (post-write-tx/await-commit-pass!
                                  {:files (vec (keys files)) :scope jscope :commit-id cid}))]
                (assoc base :ok? true :applied? true :journaled? true
                       :commit-id (str cid) :journal-scope jscope
                       :index index :stages @stages)))))))))
