;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.write-diff
  "Write-path analysis: structural diffing, conflict detection, KG resolution,
   and propagation event building.

   Extracted from interceptors.clj to isolate the write-path concern (form
   signature extraction, old-vs-new diffing, conflict hash checks, fn-name
   resolution via KG, and event construction) from the interceptor machinery.

   Pure functions except where noted (KG queries in resolve-fn-name-to-location,
   query-callers, query-caller-details)."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.bridges :as bridges]
            [hive-shape.parse.anchor :as anchor]
            [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.worktree :as worktree]
            [hive-dsl.result :refer [rescue]]
            [hive-shape.fs.ops :as file-ops]
            [hive-carto.carto-editing.locate-leaf :as locate]
            [hive-carto.structural :as structural]
            [hive-carto.cartography.scan.tier :as tier]
            [hive-carto.cartography.lang.tier :as lang-tier]
            [hive-carto.cartography.lang.ports :as lang-ports]
            [hive-carto.cartography.worktree.file-mask :as file-mask]
            [malli.core :as m]
            [hive-carto.carto-editing.named-form :as named-form]))

;; =============================================================================
;; Structural Analysis Bridge
;; =============================================================================

(defn extract-form
  "Extract a named form from a file via the hive-carto.structural seam.
   Returns {:form-str str :start-line int :end-line int :type kw :name str}
   or nil."
  [file-path form-name]
  (let [result (structural/extract-form {:file file-path :name form-name})]
    (when-not (:error result) result)))

(defn structural-outline
  "Get structural outline of a file via the hive-carto.structural seam.
   Returns {:ns str :forms [...] :summary {...}} or nil."
  [file-path]
  (let [result (structural/outline {:file file-path})]
    (when-not (:error result) result)))

(defn read-file-content
  "Read file content as string. Returns nil on failure."
  [file-path]
  (rescue nil
    (slurp file-path)))

;; =============================================================================
;; Form Signature Extraction & Diffing
;; =============================================================================

(defn form->sig
  "Extract a comparable signature from a form map (name + type + arities).
   Used for detecting signature changes vs body-only changes."
  [form]
  {:name    (:name form)
   :type    (:type form)
   :arities (vec (:arities form))})

(defn named-form?
  "True if form has a name (i.e. is a def-like form, not a comment/require)."
  [form]
  (some? (:name form)))

(defn forms-by-name
  "Index named forms by name. Returns {name -> form-map}."
  [forms]
  (->> forms
       (filter named-form?)
       (map (fn [f] [(:name f) f]))
       (into {})))

(defn diff-forms
  "Compare old and new form maps to identify changes.
   Returns {:changed-forms [name ...] :sig-changes {name {:old sig :new sig}}}."
  [old-forms-map new-forms-map]
  (let [all-names (distinct (concat (keys old-forms-map) (keys new-forms-map)))]
    (reduce
     (fn [acc form-name]
       (let [old-f (get old-forms-map form-name)
             new-f (get new-forms-map form-name)]
         (cond
           ;; New form added
           (and (nil? old-f) new-f)
           (-> acc
               (update :changed-forms conj form-name)
               (update :sig-changes assoc form-name
                       {:old nil :new (form->sig new-f)}))

           ;; Form removed
           (and old-f (nil? new-f))
           (-> acc
               (update :changed-forms conj form-name)
               (update :sig-changes assoc form-name
                       {:old (form->sig old-f) :new nil}))

           ;; Form body changed
           (and old-f new-f
                (not= (:body-str old-f) (:body-str new-f)))
           (let [old-sig (form->sig old-f)
                 new-sig (form->sig new-f)
                 sig-changed? (not= old-sig new-sig)]
             (cond-> (update acc :changed-forms conj form-name)
               sig-changed?
               (update :sig-changes assoc form-name
                       {:old old-sig :new new-sig})))

           ;; No change
           :else acc)))
     {:changed-forms [] :sig-changes {}}
     all-names)))

(defn qualify-form-names
  "Qualify bare form names with the namespace from the outline.
   Returns vector of qualified names like [\"my.ns/fn-a\" \"my.ns/fn-b\"]."
  [ns-name form-names]
  (if ns-name
    (mapv #(str ns-name "/" %) form-names)
    (vec form-names)))

;; =============================================================================
;; KG Resolution
;; =============================================================================

(defn- foreign-tier-file?
  "True when `file` is on disk and its extension is NOT one the Clojure tier
   owns — i.e. the entry was indexed by the polyglot tier.

   Reads `tier/clojure-tier-exts`, the single definition of that ownership,
   rather than keeping a second list of dialects to drift from it. The
   extension is taken from the BASENAME: a dotted directory (`/a.b/Makefile`)
   would otherwise yield a bogus extension and read as foreign."
  [file]
  (boolean
   (when (and (string? file) (.exists (java.io.File. ^String file)))
     (let [base (subs file (inc (or (str/last-index-of file "/") -1)))
           dot  (str/last-index-of base ".")
           ext  (when dot (subs base (inc dot)))]
       (and ext (not (contains? tier/clojure-tier-exts ext)))))))

(defn- foreign-write-capability
  "What the mounted language tiers can do with `file`.

   Returns {:tier-language kw-or-nil :tier-writable? bool}. Never throws: a
   host with no tier library on the classpath answers
   {:tier-language nil :tier-writable? false}."
  [file]
  (let [t (try (lang-tier/tier-for-path file) (catch Throwable _ nil))]
    {:tier-language  (when t (try (lang-ports/language t) (catch Throwable _ nil)))
     :tier-writable? (boolean (and t (satisfies? lang-ports/ILangEdit t)))}))

(defn in-scope-checkout
  "`file` moved to the checkout `project-id` names, when it names one (a
   linked worktree by scope id or path, or any absolute path) and that
   checkout holds the file; `file` unchanged otherwise. A bare project-id
   never touches the filesystem. Shared by every qn -> file resolution that
   may address a write (write-form here, refactor-tx in patch-apply)."
  [project-id file]
  (if (and (string? file)
           (string? project-id)
           (or (worktree/worktree-scope-id? project-id)
               (str/starts-with? project-id "/")))
    (->> file
         (file-mask/rebase-into-worktree project-id)
         (carto-config/rebase-into-scope-root project-id))
    file))

(defn resolve-fn-name-to-location*
  "Diagnostic resolver. Same lookup pipeline as `resolve-fn-name-to-location`,
   but reports a typed reason on miss so callers can surface specific cause
   instead of an opaque \"not resolved\".

   Resolution order: the indexed `file:` tag (verified on disk; dispatched
   through locate-leaf/locate-leaf on the entry's `form:` tag — edn qns
   resolve to the LEAF value node, marked :leaf? with :target-line/:target-col
   for the inline-patch write path), then the legacy ns-tag -> source-root
   derivation.

   Return shape:
     ok   {:resolved/loc {:file str :line int :col int :form-text str :entry-id str
                          [:leaf? bool :target-line int :target-col int]}}
     miss {:resolved/miss kw :resolved/data map}

   Miss tags (kw):
     :resolved/qn-not-indexed     — KG tag-pair lookup empty (true edges:0 case)
     :resolved/foreign-dialect    — entry IS indexed and its file IS on disk,
                                    but the file belongs to the polyglot tier;
                                    this resolver parses Clojure, so the form
                                    cannot be extracted. A tier limit, not a miss.
     :resolved/no-ns-tag          — entry indexed without ns: tag
     :resolved/file-not-on-disk   — ns: present but no file at any source root
     :resolved/form-extract-failed — file found, but anchor short-name absent
     :resolved/index-stale        — the row's file is on disk, the name lookup
                                    missed, and its `line:` lands on a form
                                    that does not declare it: the row was
                                    indexed from other bytes (another
                                    checkout, or before an edit). Never
                                    answered with that line.

   WORKTREE SCOPES. When `project-id` names a linked worktree (its
   `<pid>@<branch>` id, or a path inside it), every located file is moved to the WORKTREE's copy (`carto-config/rebase-into-worktree`)
   before the form is located in it. A row the worktree did not touch carries
   the main checkout's path, and answering with it sends a write to the
   wrong checkout.

   Each `:resolved/data` map carries a `:hint` string + the inputs needed
   to reproduce the lookup (qn, project-id, candidates tried, etc.)."
  [fn-name project-id]
  (let [tag-pair  ["carto" (str "qn:" fn-name)]
        scoped    (when project-id (bridges/query-memory tag-pair project-id :limit 10))
        visible   (file-mask/mask-scope-rows project-id (vec scoped))
        ;; parent rows a worktree's own copy of their file shadows: the form
        ;; is gone from the worktree, and the unscoped retry below must not
        ;; bring main's copy back under the worktree's name
        shadowed  (remove (set visible) scoped)
        local     (fn [file] (in-scope-checkout project-id file))
        entry     (or (first visible)
                      (when (empty? shadowed)
                        (first (bridges/query-memory tag-pair nil :limit 1))))]
    (cond
      (and (nil? entry) (seq shadowed))
      {:resolved/miss :resolved/worktree-shadowed
       :resolved/data {:qn          fn-name
                       :project-id  project-id
                       :parent-file (bridges/extract-tag "file:" (:tags (first shadowed)))
                       :hint        (str "the worktree changed this form's file, so the parent's "
                                         "index row does not describe the worktree's copy, and no "
                                         "row of its own names the form; whether that copy holds it "
                                         "was not checked. Scan the worktree, or pass :file. The "
                                         "parent checkout's copy is :parent-file")}}

      (nil? entry)
      {:resolved/miss :resolved/qn-not-indexed
       :resolved/data {:qn         fn-name
                       :project-id project-id
                       :hint       "qn not in :carto KG — run `carto scan` for this scope, or check qn typo"}}

      :else
      (let [tags       (:tags entry)
            entry-id   (:id entry)
            file-tag   (local (bridges/extract-tag "file:" tags))
            semantic?  (some #{"source:semantic"} tags)
            semantic-loc
            (when (and semantic? (string? (:content entry)))
              {:file      (when (and file-tag (.exists (java.io.File. ^String file-tag)))
                            file-tag)
               :line      1
               :col       1
               :form-text (:content entry)
               :entry-id  entry-id})
            fast-loc   (when (and file-tag (.exists (java.io.File. ^String file-tag)))
                         (when-let [loc (locate/locate-leaf entry fn-name file-tag)]
                           (assoc loc :entry-id entry-id)))
            ;; The row's `line:` lands on a form that does not declare its
            ;; name: the row describes other bytes than this file holds
            ;; (another checkout's copy, or the file before an edit). Neither
            ;; that line nor an ns->file guess may address a write.
            stale-loc  (when (and (nil? fast-loc) (nil? semantic-loc) file-tag
                                  (.exists (java.io.File. ^String file-tag)))
                         (locate/stale-line-form entry fn-name file-tag))]
        (if (or semantic-loc fast-loc stale-loc)
          (if stale-loc
            {:resolved/miss :resolved/index-stale
             :resolved/data {:qn            fn-name
                             :project-id    project-id
                             :file          file-tag
                             :entry-id      entry-id
                             :indexed-line  (:line stale-loc)
                             :form-at-line  (:form-text stale-loc)
                             :hint          (named-form/stale-hint fn-name file-tag stale-loc)}}
            {:resolved/loc (or semantic-loc fast-loc)})
          (let [ns-tag (bridges/extract-tag "ns:" tags)
                short-name (anchor/->short-name fn-name)
                effective-pid (or (:project-id entry)
                                  (carto-config/resolve-scope-or-pwd nil))]
            (cond
              ;; The entry is indexed AND its file is on disk — the ns->file
              ;; derivation below would build Clojure candidates that cannot
              ;; exist and report :file-not-on-disk about a file we just
              ;; verified. Name the real cause instead.
              (foreign-tier-file? file-tag)
              (let [{:keys [tier-language tier-writable?] :as cap}
                    (foreign-write-capability file-tag)
                    lang-name (or (some-> tier-language name) "foreign")]
                {:resolved/miss :resolved/foreign-dialect
                 :resolved/data
                 (merge {:qn       fn-name
                         :file     file-tag
                         :entry-id entry-id
                         :lang     (or (bridges/extract-tag "lang:" tags)
                                       (some-> tier-language name))
                         :hint     (if tier-writable?
                                     (str "a " lang-name " tier is mounted and CAN edit this file; "
                                          "this call did not resolve the qn as a foreign target. "
                                          "Retry with an explicit :scope owning the file.")
                                     (str "indexed by the polyglot tier, and no mounted tier can edit "
                                          "it. Use `carto definition` for the outline, "
                                          "`carto callers`/`callees` for edges, or `carto read-file` "
                                          "for the source."))}
                        cap)})

              (nil? ns-tag)
              {:resolved/miss :resolved/no-ns-tag
               :resolved/data {:qn       fn-name
                               :entry-id entry-id
                               :tags     (vec tags)
                               :hint     "entry indexed without ns: tag — likely stale or malformed; rescan recommended"}}

              :else
              (let [project-dir (or (when (and (string? project-id)
                                               (let [f# (java.io.File. ^String project-id)]
                                                 (and (.isAbsolute f#) (.isDirectory f#))))
                                      project-id)
                                    (when-let [q# (bridges/try-resolve 'hive-mcp.project.tree/query-project-by-id)]
                                      (:project/path (q# effective-pid)))
                                    (carto-config/scope->project-dir effective-pid))
                    roots       (file-ops/discover-source-roots project-dir)
                    candidates  (file-ops/ns->file-candidates ns-tag roots)
                    actual-file (local
                                 (some (fn [c]
                                         (let [full (str project-dir "/" c)]
                                           (when (.exists (java.io.File. ^String full)) full)))
                                       candidates))]
                (if (nil? actual-file)
                  {:resolved/miss :resolved/file-not-on-disk
                   :resolved/data {:qn          fn-name
                                   :ns-tag      ns-tag
                                   :project-dir project-dir
                                   :roots       (vec roots)
                                   :candidates  (vec candidates)
                                   :hint        (str "ns indexed but file not under "
                                                     (pr-str roots)
                                                     " — extend deps.edn :paths or `:carto "
                                                     ":source-roots`, or check project-dir")}}
                  (if-let [form-data (extract-form actual-file short-name)]
                    {:resolved/loc {:file      actual-file
                                    :line      (:start-line form-data)
                                    :col       1
                                    :form-text (:form-str form-data)
                                    :entry-id  entry-id}}
                    {:resolved/miss :resolved/form-extract-failed
                     :resolved/data {:qn         fn-name
                                     :file       actual-file
                                     :short-name short-name
                                     :hint       "file exists but short-name not found; rescan or check for rename/typo"}}))))))))))

(defn resolve-fn-name-to-location
  "Given a qualified fn-name, resolve via cartography KG to file:line:col.
   Returns {:file path :line N :col N :form-text str :entry-id str} or nil.

   Back-compat thin wrapper over `resolve-fn-name-to-location*` — drops the
   typed-miss reason. New callers that want diagnostic detail should use
   the `*` variant directly."
  [fn-name project-id]
  (:resolved/loc (resolve-fn-name-to-location* fn-name project-id)))

(defn query-callers
  "Query KG for incoming depends-on edges (callers of a node).
   Returns count of callers (int)."
  [entry-id]
  (let [incoming (or (bridges/get-edges-to entry-id) [])]
    (->> incoming
         (filter #(= :depends-on (:kg-edge/relation %)))
         count)))

(defn query-caller-details
  "Query KG for callers of a node-id and return a vector of caller metadata
   maps suitable for the write-impact response: [{:qn :file :line :id}].
   Best-effort — falls back silently on failure. Capped to `limit`."
  [entry-id limit]
  (rescue []
    (let [incoming (or (bridges/get-edges-to entry-id) [])
              caller-ids (->> incoming
                              (filter #(= :depends-on (:kg-edge/relation %)))
                              (map :kg-edge/from)
                              (remove nil?)
                              distinct
                              (take limit))]
          (->> caller-ids
               (keep (fn [cid]
                       (when-let [entry (bridges/get-entry cid)]
                         (let [tags (:tags entry)
                               qn   (bridges/extract-tag "qn:" tags)
                               file (bridges/extract-tag "file:" tags)
                               line (when-let [l (bridges/extract-tag "line:" tags)]
                                      (try (Integer/parseInt l) (catch Exception _ nil)))]
                           (cond-> {:id cid}
                             qn   (assoc :qn qn)
                             file (assoc :file file)
                             line (assoc :line line))))))
               vec))))

;; =============================================================================
;; Conflict Detection
;; =============================================================================

(defn normalize-hash
  "Strip optional \"sha256:\" prefix and lower-case. Nil-safe."
  [h]
  (when (string? h)
    (let [s (str/lower-case (str/trim h))]
      (if (str/starts-with? s "sha256:")
        (subs s 7)
        s))))

(defn build-conflict-info
  "Build a conflict response payload by form-diffing the caller's last-read
   content vs the current disk content."
  [file-path expected-hash actual-hash old-outline]
  (let [new-outline  (when file-path (structural-outline file-path))
        ns-name      (or (:ns new-outline) (:ns old-outline))
        old-by-name  (forms-by-name (:forms old-outline))
        new-by-name  (forms-by-name (when new-outline (:forms new-outline)))
        {:keys [changed-forms]} (diff-forms old-by-name new-by-name)
        qualified    (qualify-form-names ns-name changed-forms)
        hint         (if (seq qualified)
                       (str "Someone changed "
                            (str/join ", " (take 3 qualified))
                            (when (> (count qualified) 3)
                              (str " (+" (- (count qualified) 3) " more)"))
                            " since your last read. Re-read before writing.")
                       "File on disk changed since your last read. Re-read before writing.")]
    {:ok            false
     :conflict?     true
     :expected-hash expected-hash
     :actual-hash   actual-hash
     :disk-diff     (str "expected sha256:" expected-hash
                         " != actual sha256:" actual-hash)
     :changed-forms (vec qualified)
     :hint          hint}))

;; =============================================================================
;; Propagation Event Builder
;; =============================================================================

(defn build-propagation-events
  "Build the list of carto events to dispatch based on form diffs.
   Returns vector of event vectors suitable for :dispatch-n effect.

   Emits :carto/snippet-stale, :carto/edges-dirty and :carto/impact-warning
   whenever forms changed - a body-only edit can change the callee set, so
   edge reconciliation must NOT be gated on signature changes (an earlier bug report; sig-only gating left edge debt that the next
   refactor-tx verify rescan mis-attributed as new edges).
   The optional :deleted-forms payload preserves precise delete coordinates for
   stale-entry retraction."
  ([file-path changed-fns sig-changes project-id]
   (build-propagation-events file-path changed-fns sig-changes project-id nil))
  ([file-path changed-fns sig-changes project-id deleted-forms]
   (let [events (transient [])]
     (when (seq changed-fns)
       (conj! events
              [:carto/snippet-stale
               (cond-> {:file          file-path
                        :changed-forms (vec changed-fns)
                        :project-id    project-id}
                 (seq deleted-forms) (assoc :deleted-forms (vec deleted-forms)))]))

     (when (seq changed-fns)
       (let [old-sigs (into {} (keep (fn [[n {:keys [old]}]] (when old [n old])) sig-changes))
             new-sigs (into {} (keep (fn [[n {:keys [new]}]] (when new [n new])) sig-changes))]
         (conj! events
                [:carto/edges-dirty {:file        file-path
                                     :changed-fns (vec changed-fns)
                                     :old-sigs    old-sigs
                                     :new-sigs    new-sigs
                                     :scope       project-id
                                     :project-id  project-id}])))

     (when (seq changed-fns)
       (let [caller-count (reduce
                           (fn [total qn]
                             (let [entries (bridges/query-memory ["carto" (str "qn:" qn)]
                                                                project-id :limit 1 :include-content? false :output-fields [:id])
                                   eid     (:id (first entries))]
                               (+ total (if eid (query-callers eid) 0))))
                           0
                           changed-fns)]
         (conj! events
                [:carto/impact-warning {:file         file-path
                                        :changed-fns  (vec changed-fns)
                                        :caller-count caller-count
                                        :project-id   project-id}])))

     (persistent! events))))

;; =============================================================================
;; Contracts. The form maps are the outline rows `structural-outline` answers
;; (open: the outline carries complexity metrics too). Name pools keep
;; generated old/new outlines overlapping, so `diff-forms` reaches its
;; added / removed / body-changed / unchanged branches.
;; =============================================================================

(def FormName
  "A form's bare name, as the outline reports it."
  [:string {:gen/elements ["a" "b" "c" "my.ns"]}])

(def Arity
  "One outline arity row."
  [:map [:args [:vector {:gen/max 2} [:string {:gen/elements ["x" "y"]}]]]
   [:line {:optional true} :int]])

(def OutlineForm
  "One `structural-outline` form row (open)."
  [:map
   [:name {:optional true} [:maybe FormName]]
   [:type {:optional true} [:enum :defn :defn- :def :ns :defmacro]]
   [:arities {:optional true} [:vector {:gen/max 2} Arity]]
   [:body-str {:optional true} [:string {:gen/elements ["(defn a [])" "(defn a [x] x)" "(def b 1)"]}]]])

(def FormSig
  "What `form->sig` keeps of a form."
  [:map {:closed true}
   [:name [:maybe FormName]]
   [:type [:maybe :keyword]]
   [:arities [:vector Arity]]])

(def FormsByName
  "Named forms indexed by name."
  [:map-of {:gen/max 4} FormName OutlineForm])

(def SigChange
  "Old and new signature of one changed form; nil on the side it is absent."
  [:map {:closed true} [:old [:maybe FormSig]] [:new [:maybe FormSig]]])

(def FormDiff
  "`diff-forms` result."
  [:map {:closed true}
   [:changed-forms [:vector FormName]]
   [:sig-changes [:map-of FormName SigChange]]])

(def Outline
  "A `structural-outline` answer (open)."
  [:map
   [:ns {:optional true} [:maybe :string]]
   [:forms {:optional true} [:maybe [:sequential OutlineForm]]]])

(def ExtractedForm
  "An `extract-form` answer (open)."
  [:map [:form-str :string] [:start-line :int] [:end-line :int]])

(def FilePath
  "A file path as callers pass it."
  [:string {:gen/elements ["/tmp/carto-write-diff-absent.clj" "src/a.clj"]}])

(def ProjectId
  "A project scope: project-id, worktree scope id or absolute path; nil for none."
  [:maybe [:string {:gen/elements ["hive-carto" "/tmp/carto-scope" "hive-carto@topic"]}]])

(def Location
  "A resolved form location."
  [:map
   [:file [:maybe :string]]
   [:line :int]
   [:col :int]
   [:form-text {:optional true} [:maybe :string]]
   [:entry-id {:optional true} [:maybe :string]]])

(def ResolveAnswer
  "`resolve-fn-name-to-location*`: a location, or a typed miss with data."
  [:or
   [:map [:resolved/loc Location]]
   [:map
    [:resolved/miss [:enum :resolved/worktree-shadowed :resolved/qn-not-indexed
                     :resolved/foreign-dialect :resolved/no-ns-tag
                     :resolved/file-not-on-disk :resolved/form-extract-failed
                     :resolved/index-stale]]
    [:resolved/data [:map [:hint :string]]]]])

(def CallerDetail
  "One caller row of the write-impact response."
  [:map [:id :string] [:qn {:optional true} :string]
   [:file {:optional true} :string] [:line {:optional true} :int]])

(def ConflictInfo
  "`build-conflict-info` payload."
  [:map {:closed true}
   [:ok [:= false]]
   [:conflict? [:= true]]
   [:expected-hash [:maybe :string]]
   [:actual-hash [:maybe :string]]
   [:disk-diff :string]
   [:changed-forms [:vector :string]]
   [:hint :string]])

(def PropagationEvent
  "One carto event vector for :dispatch-n."
  [:tuple [:enum :carto/snippet-stale :carto/edges-dirty :carto/impact-warning] :map])

(m/=> extract-form [:=> [:cat FilePath FormName] [:maybe ExtractedForm]])
(m/=> structural-outline [:=> [:cat FilePath] [:maybe Outline]])
(m/=> read-file-content [:=> [:cat FilePath] [:maybe :string]])
(m/=> form->sig [:=> [:cat OutlineForm] FormSig])
(m/=> named-form? [:=> [:cat OutlineForm] :boolean])
(m/=> forms-by-name [:=> [:cat [:maybe [:sequential OutlineForm]]] [:map-of FormName OutlineForm]])
(m/=> diff-forms [:=> [:cat [:maybe FormsByName] [:maybe FormsByName]] FormDiff])
(m/=> qualify-form-names [:=> [:cat [:maybe :string] [:sequential FormName]] [:vector :string]])
(m/=> in-scope-checkout [:=> [:cat ProjectId [:maybe FilePath]] [:maybe :string]])
(m/=> resolve-fn-name-to-location* [:=> [:cat :string ProjectId] ResolveAnswer])
(m/=> resolve-fn-name-to-location [:=> [:cat :string ProjectId] [:maybe Location]])
(m/=> query-callers [:=> [:cat [:maybe :string]] [:int {:min 0}]])
(m/=> query-caller-details [:=> [:cat [:maybe :string] [:int {:min 0}]] [:vector CallerDetail]])
(m/=> normalize-hash [:=> [:cat :any] [:maybe :string]])
(m/=> build-conflict-info [:=> [:cat [:maybe FilePath] [:maybe :string] [:maybe :string] [:maybe Outline]]
                           ConflictInfo])
(m/=> build-propagation-events
      [:function
       [:=> [:cat [:maybe FilePath] [:maybe [:sequential :string]] [:maybe [:map-of FormName SigChange]] ProjectId]
        [:vector PropagationEvent]]
       [:=> [:cat [:maybe FilePath] [:maybe [:sequential :string]] [:maybe [:map-of FormName SigChange]] ProjectId
             [:maybe [:sequential :any]]]
        [:vector PropagationEvent]]])
