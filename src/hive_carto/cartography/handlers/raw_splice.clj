(ns hive-carto.cartography.handlers.raw-splice
  "Thin Carto policy adapter over hive-shape's malformed-source escape hatch."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.artisan.action-algebra.commit :as commit]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-carto.cartography.handlers.common :as common
             :refer [text-result]]
            [hive-carto.cartography.handlers.op-facts :as op-facts]
            [hive-carto.carto-editing.edit-outcome :as outcome]
            [hive-carto.carto-editing.edit-progress :as progress]
            [hive-carto.cartography.admission :as admission]
            [hive-carto.carto-editing.post-write :as post-write]
            [hive-carto.carto-editing.write-stage :as stage]
            [hive-carto.cartography.file-scope :as file-scope]))

(defn- resolve-shape-api []
  (try
    (let [splice-source (requiring-resolve 'hive-shape.edit.raw-splice/splice-source)
          transactional-write! (requiring-resolve 'hive-shape.fs.ops/transactional-write!)
          diagnose-source (requiring-resolve 'hive-shape.parse.diagnostic/diagnose-source)
          ;; The judge that actually gated the write. Three hive-shape vintages
          ;; are handled at this seam so callers can always pass the
          ;; {:input original} opts unconditionally:
          ;;   - a source-verdict that declares an opts arity forwards it to the
          ;;     tier (Go then answers :input-not-formatted for an unclean input);
          ;;   - an older 2-arity source-verdict has opts dropped here, so it
          ;;     still gates by tier but cannot make that distinction;
          ;;   - no source-verdict var at all falls back to the file-name-blind
          ;;     Clojure reader diagnostic.
          sv (try (requiring-resolve 'hive-shape.fs.ops/source-verdict)
                  (catch Throwable _ nil))
          sv-opts? (boolean
                    (some (fn [al] (or (some #{'&} al) (>= (count al) 3)))
                          (:arglists (meta sv))))
          source-verdict (cond
                           (and sv sv-opts?) sv
                           sv (fn [file source & _opts] (sv file source))
                           diagnose-source (fn [_file source & _opts]
                                             (diagnose-source source)))]
      (when (every? some? [splice-source transactional-write! diagnose-source])
        {:splice-source splice-source
         :transactional-write! transactional-write!
         :diagnose-source diagnose-source
         :source-verdict source-verdict}))
    (catch Throwable _ nil)))

(defn- coerce-long [x]
  (cond
    (integer? x) x
    (string? x) (try (Long/parseLong x) (catch NumberFormatException _ x))
    :else x))

(defn- normalize-position [position]
  (some-> position
          (update :line coerce-long)
          (update :col coerce-long)))

(defn- apply-requested?
  "True when the caller asked to MUTATE.

   `apply? true` is this command's explicit form; `preview? false` is how every
   OTHER carto editing command says the same thing. Reading only :apply? turned
   an intended write into a silent no-op preview — the mirror image of the
   write-form footgun where an advertised alias the handler dropped turned an
   intended preview into a write."
  [params]
  (or (common/truthy-param? (:apply? params))
      (common/falsey-param? (:preview? params))))

(def ^:private preview-context-lines
  "Lines of unchanged context shown either side of a spliced region."
  3)

(defn- changed-window
  "The lines of `after` that differ from `before`, plus context.
   -> {:from-line :to-line :text :candidate-lines} | nil when nothing changed.

   A splice repairs a few characters; returning the whole repaired file as the
   preview made the answer proportional to the FILE rather than to the EDIT, and
   a 2k-line source blew the caller's result budget before it could be read."
  [before after]
  (let [a (vec (str/split-lines before))
        b (vec (str/split-lines after))
        n (min (count a) (count b))
        pre (loop [i 0] (if (and (< i n) (= (a i) (b i))) (recur (inc i)) i))
        suf (loop [j 0]
              (if (and (< j (- n pre))
                       (= (a (- (count a) 1 j)) (b (- (count b) 1 j))))
                (recur (inc j))
                j))
        from (max 0 (- pre preview-context-lines))
        to (min (count b) (+ (- (count b) suf) preview-context-lines))]
    (when (< from to)
      {:from-line (inc from)
       :to-line to
       :candidate-lines (count b)
       :text (str/join "\n" (subvec b from to))})))

(defn- line-end-col
  "The 1-based, end-exclusive column just past the last character of `line`
   in `source` (before its \\n or \\r\\n), or nil when `line` names no line."
  [^String source line]
  (let [line (coerce-long line)]
    (when (and (integer? line) (pos? line))
      (loop [start 0 n 1]
        (let [nl (.indexOf source "\n" (int start))]
          (if (= n line)
            (let [end (if (neg? nl) (count source) nl)
                  end (if (and (> end start) (= \return (.charAt source (dec end))))
                        (dec end)
                        end)]
              (inc (- end start)))
            (when-not (neg? nl)
              (recur (inc nl) (inc n)))))))))

(defn requested-ranges
  "The positional range a call asked for. Public: refactor-tx's text ops
   (`handlers.text-tx`) read the same coordinates the same way. A flat line range given without
   columns selects whole lines: a missing :start-col is 1 and a missing
   :end-col is the end of :end-line (its line terminator is kept), so
   `start-line 3 end-line 5` replaces the text of lines 3 through 5."
  [source {:keys [line-range byte-range start-line start-col end-line end-col
                  start-byte end-byte] :as params}]
  (let [flat-line? (some #(contains? params %)
                         [:start-line :start-col :end-line :end-col])
        flat-byte? (some #(contains? params %) [:start-byte :end-byte])]
    {:line-range
     (some-> (or line-range
                 (when flat-line?
                   {:start {:line start-line :col (or start-col 1)}
                    :end {:line end-line
                          :col (or end-col (line-end-col source end-line))}}))
             (update :start normalize-position)
             (update :end normalize-position))
     :byte-range
     (some-> (or byte-range
                 (when flat-byte? {:start start-byte :end end-byte}))
             (update :start coerce-long)
             (update :end coerce-long))}))

(def ^:dynamic *journal!*
  "Journal port, (fn [action snapshot files ctx]) -> Result: records a landed
   raw splice as an ActionCommit. Holds the Var, not its current function
   value, so hot reload and test bindings reach every call."
  #'commit/record-snapshot-action!)

(defn- journal-result
  [action snapshot file scope]
  (try
    (stage/timed-result :journal
      (*journal!* action snapshot [file] {:scope scope :defer-reprojection? true}))
    (catch Exception e
      (r/err :journal-failed {:message (or (ex-message e) (str e))}))))

(defn- input-not-formatted-hint
  "Augment a raw-splice result when the tier judged the CANDIDATE unclean only
   because the INPUT was already unclean.

   Distinct from the :not-formatted a broken edit earns: names the outcome
   `:input-not-formatted?`, offers the format-then-retry, and carries the
   tier's already-computed `:lang/formatted` source when it offered one. A
   verdict from any other reason passes through untouched."
  [result candidate-diagnostic]
  (if (= :input-not-formatted (:lang/reason candidate-diagnostic))
    (cond-> (assoc result
                   :input-not-formatted? true
                   :offer "the input was already unformatted; format it and retry")
      (:lang/formatted candidate-diagnostic)
      (assoc :formatted (:lang/formatted candidate-diagnostic)))
    result))

(defn- judge-candidate
  "The candidate diagnostic of an attempted write: the judge that gated it,
   over the preview's candidate source, the bytes the write landed or was
   refused on.

   Not a second opinion from a parser that does not know this language: the
   old call printed `Invalid symbol: b:.` against a valid Python docstring,
   beside a write that had succeeded -- a diagnostic that made a success look
   like a failure. And not a re-read of the file: it runs after the lock is
   released, when a concurrent writer's bytes may already be there."
  [shape-api file preview original]
  (try
    (stage/timed :verdict
      ((:source-verdict shape-api) file (:source preview) {:input original}))
    (catch Throwable t
      {:error (str (or (ex-message t) t))})))

(defn- failure-answer
  "The answer for a throw anywhere on the apply path, from the call RECEIPT.
   A journaled receipt is authoritative: the write landed whatever failed after
   it, and its index is as far as the post-write pass got (not attempted when
   the throw came first). Without a receipt, a cancellation before the write or
   a lost lock conflict did not land; anything else is unknown, never 'not
   applied'."
  [file receipt t]
  (let [message (str (or (ex-message t) t))]
    (cond
      (:journaled? receipt)
      (merge (dissoc receipt :index-outcome)
             (outcome/project {:file file :scope (:scope receipt)
                               :commit-id (some-> (:commit-id receipt) str)
                               :write {:write :applied}
                               :index (or (:index-outcome receipt)
                                          {:reindex :not-attempted})}))

      receipt
      (assoc receipt :error (or (:error receipt) message))

      (= :carto/cancelled (:tag (ex-data t)))
      {:command "raw-splice" :ok? false :applied? false :file file
       :reason :cancelled-before-write :error message}

      (fg/conflict-error? t)
      {:command "raw-splice" :ok? false :applied? false :file file
       :error message}

      :else
      {:command "raw-splice" :ok? false :applied? nil :write-outcome :unknown
       :file file :error message})))

(declare apply-repair-locked!)

(defn- unjournaled-landed?
  "True when the write RECEIPT says the bytes landed with no journal and no
   restoration: the one non-journaled outcome whose index must still follow
   the file. Its post-write pass runs with no commit id, so no owed marker is
   cleared (there is none to clear)."
  [written]
  (= :applied-unjournaled (:write-outcome written)))

(defn- apply-repair!
  "Apply the splice holding `file`'s carto lock from snapshot through journal,
   and only while the file still holds `original`, the source the preview and
   the range were computed from. Another agent's edit landing first is
   reported as a refusal instead of being spliced over or erased by a
   rollback.

   The lock covers the bytes and the journal, nothing more: the post-write
   pass (the single-file index, then the KG re-projection the journal
   deferred) and the candidate diagnostic run once it is released. The write
   receipt is published the moment the journal holds it and survives every
   later error; indexing is a separate outcome, and an unfinished index never
   invites a retry."
  [{:keys [file] :as params} current ranges preview shape-api original]
  (binding [progress/*receipt* (or progress/*receipt* (atom nil))]
    (try
      (if-let [written (stage/timed :lock
                         (fg/with-file-locks [file]
                           (when (= (fg/content-hash original) (fg/file-hash file))
                             (fg/with-guarded-writes (fg/new-journal)
                               (admission/check-cancelled!)
                               (apply-repair-locked! params current ranges preview shape-api)))))]
        (let [_           (reset! progress/*receipt* written)
              unjournaled (unjournaled-landed? written)
              index       (when (or (:journaled? written) unjournaled)
                            (post-write/await-pass! written))
              candidate   (judge-candidate shape-api file preview original)]
          (text-result
           (input-not-formatted-hint
            (cond-> (assoc written :candidate-diagnostic candidate)
              (and index (not unjournaled))
              (merge (outcome/project {:file file :scope (:scope written)
                                       :commit-id (some-> (:commit-id written) str)
                                       :write {:write :applied} :index index}))
              ;; Landed with no commit: the index still follows the bytes,
              ;; reported beside the refusal, which stays not ok.
              (and index unjournaled)
              (assoc :unjournaled-index index))
            candidate)))
        (let [refusal {:command "raw-splice" :ok? false :applied? false :file file
                       :error (str "carto write refused: " file " changed since the"
                                   " splice was planned. Re-read it and plan again.")}]
          (reset! progress/*receipt* refusal)
          (text-result refusal)))
      (catch Throwable t
        (text-result (failure-answer file @progress/*receipt* t))))))

(defn- apply-repair-locked!
  "Complete the guarded write and journal while the file lock is held and
   return the write receipt as data, published on the call receipt the moment
   the journal holds it. The post-write pass and the candidate diagnostic run
   outside this boundary. A failed journal restores only the snapshotted
   bytes, never a concurrent replacement; when that restoration fails too, the
   receipt reports a landed, unjournaled write that is NOT ok."
  [{:keys [file new-text] :as params} current ranges preview
   {:keys [transactional-write!]}]
  (let [scope (file-scope/write-scope file (:scope params))
        op (merge {:op :raw-splice :file file :new-text new-text} ranges)
        snapshot (stage/timed :snapshot (patch-apply/snapshot-files! [file]))
        applied (stage/timed :write (transactional-write! [op]))]
    (if (:error applied)
      (merge {:command "raw-splice" :ok? false :applied? false
              :file file :diagnostic current}
             (select-keys applied [:error :reason :rollback-ok? :diagnostic]))
      (let [action (merge {:action/verb :raw-splice :file file :new-text new-text}
                          ranges)
            journal (journal-result action snapshot file scope)]
        (if (r/err? journal)
          (let [rollback-ok? (patch-apply/rollback! snapshot)]
            (merge {:command "raw-splice" :journaled? false :file file :scope scope
                    :error (if rollback-ok?
                             "Raw splice could not be journaled; pre-edit snapshot restored"
                             "Raw splice could not be journaled and rollback failed; check the file before retrying")
                    :detail (pr-str journal) :rollback-ok? rollback-ok?}
                   (outcome/project
                    {:file file :scope scope
                     :write {:write (if rollback-ok? :not-applied :applied-unjournaled)}
                     :index {:reindex :not-attempted}})))
          (let [receipt {:command "raw-splice" :applied? true :journaled? true
                         :commit-id (get-in journal [:ok :commit-id])
                         :file file :scope scope :diagnostic current
                         :deleted-text (:deleted-text preview)}]
            (when progress/*receipt* (reset! progress/*receipt* receipt))
            receipt))))))

(defn handle-raw-splice
  "Diagnose or repair source without parsing it first.

   With only :file, returns a structured whole-source parse diagnostic. With a
   line/col or UTF-8 byte range plus :new-text, returns a preview by default.
   Disk mutation requires :apply? true or an explicit :preview? false. Applied
   repairs run through hive-shape's post-write guard, ActionCommit snapshot
   journaling, and a bounded post-write pass: the single-file reindex, then
   the KG re-projection the journal deferred out of the file lock.

   Every diagnostic here comes from whichever judge would GATE the write: the
   tier that claims the file, or the Clojure reader when none does. A preview
   that reported a Clojure reader error for a `.py` file would be telling the
   caller a correct edit is about to be refused.

   The pre-edit source travels to the judge as {:input original}: a tier that
   distinguishes them (Go) then reports :input-not-formatted for a file that
   was already unclean, and this handler surfaces that as a distinct outcome
   with a format-then-retry offer, rather than the :not-formatted a broken
   edit earns.

   A preview reports the CHANGED WINDOW — the differing lines plus context —
   not the whole repaired file. A landed write is ok even when reindex is
   pending or failed; never retry it, sync the file before qn-addressed edits."
  [{:keys [file new-text] :as params}]
  (let [target (when-not (str/blank? file) (io/file file))
        shape-api (resolve-shape-api)]
    (cond
      (nil? shape-api)
      (text-result {:command "raw-splice" :ok? false
                    :capability :hive-shape/raw-splice
                    :error (str "hive-shape raw-splice capability unavailable; "
                                "install a hive-shape version that provides "
                                "edit.raw-splice and parse.diagnostic")})

      (nil? target)
      (text-result {:command "raw-splice" :ok? false
                    :error "Provide :file — absolute path to a source file"})

      (not (.isAbsolute target))
      (text-result {:command "raw-splice" :ok? false :file file
                    :error ":file must be an absolute path"})

      (not (.isFile target))
      (text-result {:command "raw-splice" :ok? false :file file
                    :error "Target file does not exist"})

      :else
      (let [read-result (try {:source (slurp target)}
                             (catch Exception e
                               {:error (or (ex-message e) (str e))}))]
        (if-let [error (:error read-result)]
          (text-result {:command "raw-splice" :ok? false :file file :error error})
          (let [verdict (:source-verdict shape-api)
                source (:source read-result)
                current (verdict file source)
                ranges (requested-ranges source params)
                range? (or (:line-range ranges) (:byte-range ranges))]
            (cond
              ;; A caller that planned against a read of its own (find-replace) names
              ;; that read's hash: a file changed since is refused, never spliced
              ;; at offsets computed from other bytes.
              (and (some? (:planned-hash params))
                   (not= (fg/content-hash source) (:planned-hash params)))
              (text-result {:command "raw-splice" :ok? false :applied? false
                            :file file :reason :source-drifted
                            :error (str "carto write refused: " file " changed since the"
                                        " edit was planned. Re-read it and plan again.")})

              (and (not range?) (nil? new-text))
              (text-result {:command "raw-splice"
                            :ok? true
                            :applied? false
                            :file file
                            :diagnostic current})

              (not range?)
              (text-result {:command "raw-splice" :ok? false :file file
                            :diagnostic current
                            :error "Provide one line/col range or UTF-8 byte range"})

              (not (string? new-text))
              (text-result {:command "raw-splice" :ok? false :file file
                            :diagnostic current
                            :error "Provide string :new-text (empty is allowed)"})

              :else
              (let [preview ((:splice-source shape-api)
                             source (merge {:new-text new-text} ranges))]
                (if (:error preview)
                  (text-result
                   (merge {:command "raw-splice" :ok? false :applied? false
                           :file file :diagnostic current}
                          (select-keys preview [:error :reason])))
                  (if (apply-requested? params)
                    ;; Only the MUTATING branch is bracketed: a diagnostic or a
                    ;; preview changes nothing, and a started fact for it would
                    ;; report an edit that never happened.
                    (op-facts/with-operation-facts
                     {:command "raw-splice"
                      :scope   (file-scope/write-scope file (:scope params))
                      :file    file}
                     (fn []
                       (apply-repair! params current ranges preview shape-api source)))
                    (let [cand (verdict file (:source preview) {:input source})]
                      (text-result
                       (input-not-formatted-hint
                        (common/preview-notice
                         {:command "raw-splice"
                          :ok? true
                          :applied? false
                          :file file
                          :diagnostic current
                          :candidate-diagnostic cand
                          :deleted-text (:deleted-text preview)
                          :preview (changed-window source (:source preview))
                          :next "apply? true (or apply true, or preview? false) to write"})
                        cand)))))))))))))
