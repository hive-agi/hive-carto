(ns hive-carto.cartography.handlers.form-ops
  "Handlers for read-form, write-form, insert-form, delete-form."
  (:require [clojure.string :as str]
            [clojure.data.json :as json]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.common
 :refer
 [text-result
  error-result
  try-resolve
  coerce-bool
  preview-flag
  result-payload
  merge-payload
  preview-requested?
  dry-run-as-preview]]
            [hive-carto.artisan.carto.apply.interceptors :as carto-interceptors]
            [hive-shape.fs.ops :as file-ops]
            [hive-shape.core :as structural]
            [hive-shape.parse.anchor :as anchor]
            [hive-carto.carto-editing.preview :as preview]
            [clojure.java.io :as io]
            [hive-carto.cartography.handlers.tx-plan :as tx-plan]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-carto.cartography.delete-file :as delete-file]
            [hive-dsl.result :as r]
            [hive-carto.artisan.carto.apply.propagation :as propagation]
            [hive-contracts.registry :as contracts]
            [hive-carto.cartography.handlers.resolve-support :as resolve-support]
            [rewrite-clj.node :as rnode]
            [rewrite-clj.parser :as rparser]
            [hive-shape.parse.address :as form-address]
            [hive-shape.validate :as validate]
            [hive-carto.cartography.handlers.foreign-ops :as foreign-ops]
            [hive-carto.cartography.lang.tier :as lang-tier]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.cartography.handlers.op-facts :as op-facts]
            [hive-carto.artisan.carto.read.edge-helpers :as edge-helpers]
            [hive-shape.fs.port :as fs-port]
            [hive-carto.cartography.form-insert :as form-insert]
            [hive-carto.carto-editing.patch-scope :as patch-scope]
            [hive-carto.carto-editing.ns-docstring :as ns-docstring]
            [hive-carto.carto-editing.coordinate-patch :as coordinate-patch]
            [hive-carto.cartography.handlers.answer-compact :as compact]
            [hive-carto.carto-editing.edit-outcome :as outcome]
            [hive-carto.carto-editing.edit-progress :as progress]
            [hive-carto.carto-editing.reprojection-owed :as owed]
            [hive-carto.carto-editing.write-seam :as write-seam]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.worktree.file-mask :as file-mask]
            [hive-carto.cartography.write-target :as write-target]
            [hive-carto.cartography.write-form-params :as wf-params]
            [hive-carto.cartography.read-heal :as read-heal]
            [hive-carto.cartography.name-guard :as name-guard]
            [hive-shape.nav.dialect :as dialect]))

(declare coerce-mode)

(defn edge-visibility
  "The `:index` marker a form-level read owes an EMPTY edge answer, or nil.

   RESULT is a read-form payload; SCOPE is the scope it was answered from.
   Returns nil whenever any edge was found, so a healthy read is untouched and
   pays no probe.

   BLIND vs ABSENT. `carto_callers` already draws this distinction; a
   form-level read did not, and returned a bare `:callers []` whether the
   scope held no edges or the form genuinely had none. Those read identically
   and the first one is the common case: a scope that was never scanned, or
   scanned for forms but not edges, answers 0 for every form in it while the
   content, line and docstring all come back correct, so the read looks
   healthy. Measured 2026-09-20: every read against `hive-mcp` reported no
   callers for functions with callers named in their own docstrings.

   The EDGE layer is probed, not the form index, because a scope can hold
   every form and no edges at all.

   -> {:indexed? bool :probe :edges} plus a :hint when the scope is blind.
      nil probe result (no store, or a failing one) yields nil: an
      unavailable probe must not claim the scope is empty."
  [result scope]
  (when (and (empty? (:callers result)) (empty? (:callees result)))
    (when-some [edges? (edge-helpers/scope-has-edges? scope)]
      (cond-> {:indexed? edges? :probe :edges}
        (not edges?)
        (assoc :hint (str "scope " (pr-str scope) " has NO indexed relation edges - "
                          "these empty callers/callees mean carto cannot SEE this "
                          "scope, NOT that the form has none. Run "
                          "`carto scan :scope " scope "` first, then repeat."))))))

(defn- with-stale-heal
  "Stale-on-read: when the file an indexed answer cites changed on disk
   since the last scan, kick a background sync of it (read-heal) and mark
   the answer :carto/stale-reconciling. Unchanged answer otherwise."
  [answered scope]
  (if-let [heal (read-heal/maybe-heal! scope (keep identity [(:file answered)]))]
    (assoc answered :carto/stale-reconciling heal)
    answered))

(defn- refused
  "Result refusal carrying a caller-facing `message`:
   {:error :carto/refused :message message}."
  [message]
  (r/err :carto/refused {:message message}))

(defn- promote-map
  "Result of a hive-shape style map: `(refused message)` when `m` is a map whose
   :error is truthy, else (r/ok m). nil promotes to (r/ok nil)."
  [m]
  (if-let [e (and (map? m) (:error m))]
    (refused e)
    (r/ok m)))

(defn- refusal-answer
  "MCP projection of an err Result: a structured error map ({:error {:message
   ..}}) answers `(error-result message error-map)`; a flat refusal ({:error kw
   :message ..}) answers `(error-result message)`."
  [res]
  (let [e (:error res)]
    (if (map? e)
      (error-result (:message e) e)
      (error-result (:message res)))))

(defn- run-ok
  "Boundary of a promoted Result `res`: `(refusal-answer res)` for an err, else
   `(f ok-value)`."
  [res f]
  (if (r/err? res)
    (refusal-answer res)
    (f (:ok res))))

(defn- answer
  "MCP projection of a hive-shape style op result `m`: `(error-result (:error m))`
   when `m` carries a truthy :error, else `(text-result (f m))`."
  [m f]
  (run-ok (promote-map m) (comp text-result f)))

(defn- single-file-read
  "read-form of `qn` parsed straight from `file`, with the single-file `:index`
   marker; consults no KG."
  [file qn]
  (answer (file-ops/read-form-file {:file file :qn qn})
          #(assoc %
                  :command "read-form"
                  :mode    :single-file
                  :index   {:indexed? false
                            :probe    :single-file
                            :hint     (str "single-file mode parses " file
                                           " directly and consults no KG, so "
                                           "callers/callees are not answered "
                                           "here. Omit :file for the indexed read.")})))

(defn- fallback-read-answer
  "read-form answer for `qn` resolved structurally to `fallback`
   {:file :line :col :form-text}: empty edges and the blind `:index` marker."
  [qn scope fallback]
  (text-result {:command   "read-form"
                :qn        qn
                :file      (:file fallback)
                :line      (:line fallback)
                :col       (:col fallback)
                :content   (:form-text fallback)
                :mode      :fallback
                :callers   []
                :callees   []
                :implements []
                :index     {:indexed? false
                            :probe    :fallback
                            :hint     (str "resolved structurally because the carto "
                                           "index did not answer, so these empty "
                                           "callers/callees are BLIND, not absent. "
                                           "Run `carto scan :scope " scope "` for edges.")}}))

(defn- unindexed-read
  "read-form of `qn` after the index answered the miss `result`: the structural
   fallback answer, else the typed miss explanation. A
   :resolved/worktree-shadowed miss never falls back."
  [qn scope result]
  (if-let [fallback (when-not (= :resolved/worktree-shadowed (:reason result))
                      (or (file-ops/fallback-resolve qn scope)
                          (resolve-support/fallback-resolve-any qn)))]
    (fallback-read-answer qn scope fallback)
    (error-result (resolve-support/miss-explanation
                   qn scope
                   {:resolved/miss (:reason result)
                    :resolved/data (:data result)}))))

(defn- indexed-read-answer
  "read-form answer for the indexed `result`: :file rebased into the scope's
   worktree, `:index` when the edges are empty (`edge-visibility`), the
   stale-heal marker, and compacted unless `mode` is :full."
  [result scope mode]
  (let [answered (-> result
                     (update :file #(file-mask/rebase-into-worktree scope %))
                     (assoc :command "read-form"
                            :mode    :indexed))
        idx      (edge-visibility answered (config/resolve-scope-or-pwd scope))]
    (text-result (cond-> answered
                   idx  (assoc :index idx)
                   true (with-stale-heal scope)
                   (not= :full (coerce-mode mode)) compact/compact-read-form))))

(defn handle-semantic-read-form
  "Form-level navigation: qn -> file:line:col + content + callers/callees.

   Zero-file-read: reuses the carto-editing resolver + KG edges, does NOT
   trigger a :file/read event.

   Fallback: when carto index is empty, resolves ns→file directly via
   rewrite-clj structural analysis (no KG edges in result).

   Single-file mode: when :file param is provided, bypasses project-root
   and KG entirely — parses one Clojure-syntax file (.clj / .cljc / .cljs
   / .cljel) directly.

   On a miss the resolver's typed `:reason`/`:data` are handed to
   `miss-explanation`, so a form that is indexed but belongs to a tier this
   verb cannot parse is reported as a tier limit rather than as a typo.

   An EMPTY callers/callees answer carries `:index` (see `edge-visibility`).
   The fallback and single-file paths hold no edges by construction and
   carry an `:index` marker that says so.

   Params: {:qn str :scope str :mode :auto|:full|:minimal :file str}"
  [{:keys [qn function scope mode file]}]
  (let [qn (or qn function)]
    (cond
      (str/blank? qn)
      (error-result "Provide 'qn' — a qualified name like ns/fn-name")

      (not (str/blank? file))
      (single-file-read file qn)

      :else
      (let [result (carto-interceptors/read-form qn scope (coerce-mode mode))]
        (if (:error result)
          (unindexed-read qn scope result)
          (indexed-read-answer result scope mode))))))

(defn- address-request
  [{:keys [address qn function]}]
  (or address
      (some (fn [candidate]
              (when (and (string? candidate)
                         (form-address/parse-structural-id candidate))
                candidate))
            [qn function])))

(defn- load-address-target
  [file requested]
  (cond
    (str/blank? file)
    {:error "Address-based form operations require an explicit 'file'."}

    :else
    (try
      (let [source (slurp file)]
        (if-let [resolved (form-address/resolve-address file source requested)]
          {:source source :resolved resolved}
          {:error (str "Address not found or fingerprint is stale: " requested)}))
      (catch Exception e
        {:error (str "Cannot read address target " file ": " (ex-message e))}))))

(defn- address-result-base
  [command file requested resolved]
  (let [syntax (get-in resolved [:address :syntax])]
    {:command command
     :ok true
     :file file
     :requested-address requested
     :address (form-address/primary-address-string (:address resolved))
     :addresses (form-address/address-strings (:address resolved))
     :line (:line syntax)
     :col (:col syntax)
     :end-line (:end-line syntax)
     :end-col (:end-col syntax)
     :form-kind (get-in resolved [:kind :adt/variant])
     :mode :structural}))

(def ^:dynamic *file-write-dispatch*
  "Seam for the :file/write dispatcher the form-write handlers call. nil
   (the default) resolves `hive.events/dispatch-sync` lazily. Tests bind a
   throwing or handler-less dispatcher here to witness the refusal paths
   without redefining a concretion."
  nil)

(defn- file-write-dispatch
  "The dispatcher for :file/write: the bound seam, else the event core's
   `dispatch-sync` after `write-seam/*ensure-write-wiring*` has run, else nil
   (no event core: guarded fallback write). A throwing ensure is logged and
   the dispatcher is still answered; a nil dispatch result is then refused by
   `dispatched-write-refusal`. The ensure is not called when
   `*file-write-dispatch*` is bound."
  []
  (or *file-write-dispatch*
      (write-seam/ensured (try-resolve 'hive.events/dispatch-sync))))

(defn- handler-threw-refusal
  "Refusal message for an err Result: the :file/write handler threw, and the
   cause (`:message`, else `:error`) is carried."
  [err]
  (str "carto write failed, nothing written: the :file/write handler threw ("
       (or (:message err) (some-> (:error err) str) "unknown cause") ")"))

(def ^:private no-handler-refusal
  (str "carto write failed, nothing written: no :file/write handler is"
       " registered (dispatch-sync answered nil). Load carto-editing events."))

(defn- conflict-refusal
  "Message of a :carto-conflict effect: its :message, else its :hint, else
   the expected and actual hashes."
  [conflict]
  (or (:message conflict)
      (:hint conflict)
      (str "carto write refused: expected sha256:" (:expected-hash conflict)
           " but disk holds sha256:" (:actual-hash conflict))))

(defn- dispatch-ctx-refusal
  "Refusal of an unwrapped dispatch `ctx`: nil means no :file/write handler,
   else the :carto-conflict message, else nil."
  [ctx]
  (if (nil? ctx)
    no-handler-refusal
    (when-let [conflict (get-in ctx [:effects :carto-conflict])]
      (conflict-refusal conflict))))

(defn dispatched-write-refusal
  "The refusal a :file/write dispatch reported, as a message string, or nil
   when nothing refused the write. Reads the :carto-conflict effect that
   `events/perform-write!` and the carto-resolve interceptor set. Accepts the
   dispatch ctx or a Result wrapping it.

   Two more outcomes are refusals, never success:
   - an err Result: the handler threw inside `r/try-effect*` (disk full,
     permission denied). The cause is carried and nothing was written.
   - a nil ctx: `hive.events/dispatch-sync` answers nil when no :file/write
     handler is registered (a warn-only no-op), so nothing was written."
  [ctx]
  (if (r/err? ctx)
    (handler-threw-refusal ctx)
    (dispatch-ctx-refusal (if (r/ok? ctx) (:ok ctx) ctx))))

(defn landed!
  "Boundary of a form verb's landed write: publish the call receipt
   (`edit-progress/*receipt*`) the moment the guarded :file/write landed, as
   raw-splice does once its journal holds the write, and answer the fields
   `edit-outcome/project` gives it. A call-level deadline or a throw after
   this point answers from the receipt: the write landed, it is never
   reported as timed out or failed.

   The write keeps no journal by design (:journaled? false) and re-projects
   through the :file/write chain, asynchronously: the index is :pending, and
   :reprojection-owed? says whether a previous re-projection of FILE failed
   and is still owed (`reprojection-owed`). Without a receipt bound (a direct
   handler call) only the projected fields are answered."
  [command file scope]
  (let [receipt {:command command :applied? true :landed? true
                 :file file :scope scope}]
    (some-> progress/*receipt* (reset! receipt))
    (-> (outcome/project {:write {:write :applied} :index {:reindex :pending}
                          :journaled? false :file file :scope scope})
        (dissoc :ok?)
        (assoc :reprojection-owed? (owed/owed? file)))))

(defn- dispatch-file-write!
  "Boundary: dispatch the :file/write `event` through `dispatch`, a throw
   caught under `category`. -> (r/ok ctx-result) when the write landed, else
   `(refused message)` naming the refusal (`dispatched-write-refusal`)."
  [dispatch category event]
  (let [ctx (r/try-effect* category (dispatch [:file/write event]))]
    (if-let [refusal (dispatched-write-refusal ctx)]
      (refused refusal)
      (r/ok ctx))))

(defn- with-dispatch
  "Boundary: `(f dispatch)` with the :file/write dispatcher, else the
   \"hive.events/dispatch-sync not available\" error-result."
  [f]
  (if-let [dispatch (file-write-dispatch)]
    (f dispatch)
    (error-result "hive.events/dispatch-sync not available")))

(defn- guarded-spit!
  "Replace `file` with `content` holding its carto file lock, provided the
   file still hashes to `pre-hash`, the hash of the content the edit was
   computed from. Returns nil when written, else a refusal message."
  [file pre-hash content]
  (try
    (fg/with-file-locks [file]
      (if (= pre-hash (fg/file-hash (op-facts/hold-pre-image! file)))
        (do (fg/atomic-write! file content) nil)
        (str "carto write refused: " file " changed since the edit was"
             " planned. Re-read it and plan again.")))
    (catch clojure.lang.ExceptionInfo e
      (if (fg/locked-error? e) (ex-message e) (throw e)))))

(defn- locked-file-op
  "Call `f`, a hive-shape read-splice-write of `file`, holding the file's
   carto lock with atomic writes. A lock timeout answers {:error message},
   the shape hive-shape file ops return."
  [file f]
  (try
    (fg/with-file-locks [file]
      (fg/with-guarded-writes (fg/new-journal) (f)))
    (catch clojure.lang.ExceptionInfo e
      (if (fg/locked-error? e) {:error (ex-message e)} (throw e)))))

(defn- write-address-source!
  "Write `new-source`, an address splice computed from content hashing to
   `pre-hash`. The write is refused when the file changed since.
   Returns {:write-mode :indexed|:fallback} or {:error message}."
  [file scope requester pre-hash new-source]
  (if-let [dispatch (file-write-dispatch)]
    (let [res (dispatch-file-write! dispatch :handle-address-write-failed
                                    {:path          file
                                     :content       new-source
                                     :scope         (config/resolve-scope-or-pwd scope)
                                     :requester     requester
                                     :expected-hash pre-hash})]
      (if (r/err? res)
        {:error (:message res)}
        {:write-mode :indexed}))
    (if-let [refusal (guarded-spit! file pre-hash new-source)]
      {:error refusal}
      {:write-mode :fallback})))

(defn- handle-address-read
  [{:keys [file] :as params} requested]
  (let [{:keys [error resolved]} (load-address-target file requested)]
    (if error
      (error-result error)
      (text-result
       (assoc (address-result-base "read-form" file requested resolved)
              :content (:body-str resolved)
              :callers []
              :callees []
              :implements [])))))

(declare handle-semantic-write-form)

(defn- resolve-ns-scoped
  "Resolve a namespace only within the requested project scope. The scope's
   root comes from `config/scope->project-dir`, which answers an absolute
   worktree path verbatim; `file-ops/guess-project-dir` prefixed it with the
   hive root and so found nothing under a worktree scope. The guess stays the
   fallback for a scope that does not resolve."
  [ns-name scope]
  (try (let [dir (or (try (config/scope->project-dir scope) (catch Exception _ nil))
                     (file-ops/guess-project-dir scope))]
         (or (file-ops/resolve-ns-to-file ns-name dir)
             (when-not (= dir (file-ops/guess-project-dir scope))
               (file-ops/resolve-ns-to-file ns-name (file-ops/guess-project-dir scope)))))
       (catch Exception _ nil)))

(def ^:dynamic *ns-form-ports*
  "Boundary for ns-form resolution, source reads and writes. Bind a test port
   map to exercise the handler without replacing concrete implementations.
   Defaults hold Vars so a hot reload reaches the current implementations."
  {:resolve-scoped #'resolve-ns-scoped
   :resolve-any #'resolve-support/ns-file-any
   :read-source #'clojure.core/slurp
   :write-source #'write-address-source!})

(defn- ns-form-file
  "Pure over the ports: the file a `<ns>/ns` reference resolves to, the pinned
   `file` when given, else the scoped or unscoped resolver's answer."
  [ns-name file scope]
  (let [{:keys [resolve-scoped resolve-any]} *ns-form-ports*]
    (cond
      (not (str/blank? file)) file
      (str/blank? scope)      (resolve-any ns-name)
      :else                   (resolve-scoped ns-name scope))))

(defn- ns-form-from-source
  "Pure: the ns-form target of `source`, or the refusal naming what it holds."
  [ns-name file source]
  (let [described (ns-docstring/describe source)]
    (cond
      (nil? described)
      {:error (str "No ns form found in " file)}

      (not= ns-name (:ns-name described))
      {:error (str "ns form in " file " declares "
                   (:ns-name described) ", not " ns-name)}

      :else
      (ns-docstring/target ns-name file source described))))

(defn- ns-form-from-file
  "Boundary: read `file` through the ns-form ports and resolve its ns form."
  [ns-name file]
  (if-let [source (try ((:read-source *ns-form-ports*) file)
                       (catch Exception _ nil))]
    (ns-form-from-source ns-name file source)
    {:error (str "Cannot read " file " for the ns form of " ns-name)}))

(defn- ns-form-target
  "Resolve a `<ns>/ns` qn to the ns form it names. Explicit scope is
   authoritative: never search other scopes after a scoped miss."
  [{:keys [qn function file scope]}]
  (when-let [ns-name (ns-docstring/ns-ref (or qn function))]
    (let [file (ns-form-file ns-name file scope)]
      (cond
        (not (str/blank? file))
        (ns-form-from-file ns-name file)

        (not (str/blank? scope))
        {:error (str "No ns form source for " ns-name " in explicit scope " scope
                     ". If the scope has never been indexed, run `carto auto scope="
                     scope "` and retry.")}))))

(defn- ns-form-read
  "read-form of `<ns>/ns`: the ns form's text, line range and docstring, so a
   docstring can be inspected without reading the whole file. nil when the qn
   is not an ns-form reference (see `ns-form-target`)."
  [params]
  (when-let [{:keys [error file described]} (ns-form-target params)]
    (if error
      (error-result error)
      (text-result {:command    "read-form"
                    :qn         (or (:qn params) (:function params))
                    :file       file
                    :line       (:line described)
                    :col        1
                    :end-line   (:end-line described)
                    :content    (:form-str described)
                    :docstring  (:docstring described)
                    :mode       :ns-form
                    :callers    []
                    :callees    []
                    :implements []
                    :index      {:indexed? false
                                 :probe    :ns-form
                                 :hint     (str "the ns form is read from source, not "
                                                "the carto index, so callers/callees "
                                                "are not answered here.")}}))))

(defn- ns-form-whole-write
  "A whole ns-form rewrite, routed to the positional semantic write."
  [{:keys [allow-ns-spec-loss?] :as params} file planned]
  (handle-semantic-write-form
   (-> params
       (dissoc :qn :function)
       (assoc :file file :target-line (:line planned)
              :allow-ns-spec-loss? allow-ns-spec-loss?))))

(defn- ns-docstring-answer
  "The write-form answer of an ns docstring edit, before its outcome keys."
  [params file planned]
  {:command        "write-form"
   :ok             true
   :qn             (or (:qn params) (:function params))
   :file           file
   :replaced-lines [(:line planned) (:end-line planned)]
   :mode           :ns-docstring})

(defn- ns-docstring-preview
  [params file planned]
  (assoc (ns-docstring-answer params file planned)
         :preview?    true
         :new-content (:new-content planned)))

(defn- ns-docstring-write!
  "Land an ns docstring edit through the guarded :file/write port."
  [{:keys [scope] :as params} file source planned]
  (let [pre-hash (fg/content-hash source)
        _ (op-facts/hold-pre-image! file)
        result ((:write-source *ns-form-ports*) file scope
                "carto/write-form" pre-hash (:new-content planned))]
    (if-let [refusal (:error result)]
      (error-result refusal)
      (text-result (assoc (ns-docstring-answer params file planned)
                          :write-mode (:write-mode result))))))

(defn- ns-form-write
  "write-form of `<ns>/ns`. nil when the qn is not an ns-form reference.
   Docstring edits preserve the surrounding source and use the guarded
   :file/write path shared with structural-address edits."
  [{:keys [new-body preview?] :as params}]
  (when-let [{:keys [error file source]} (ns-form-target params)]
    (if error
      (error-result error)
      (let [planned (ns-docstring/plan-write source new-body)]
        (cond
          (:error planned) (error-result (:error planned))
          (= :form (:mode planned)) (ns-form-whole-write params file planned)
          preview? (text-result (ns-docstring-preview params file planned))
          :else (ns-docstring-write! params file source planned))))))

(defn handle-read-form
  "Read a semantic qn or any hive-shape FormAddress.

   Structural addresses require :file because their stability domain is one
   source snapshot. Existing qn and qn::dispatch calls retain their indexed
   behavior.

   A qn whose file a FOREIGN language tier owns is answered by that tier —
   its declaration, with the extent. `foreign-ops/read-form` answers nil for
   every Clojure qn, so that path is unchanged.

   The qn `<ns>/ns` names a namespace's ns form: it is answered from source
   with the form text, line range and :docstring (see `ns-form-read`). A
   namespace with no reachable source file falls through to the paths above."
  [params]
  (if-let [requested (address-request params)]
    (handle-address-read params requested)
    (or (ns-form-read params)
        (foreign-ops/read-form params)
        (handle-semantic-read-form params))))

(defn- inline-body-remedy
  "What a caller does when an inline patch's :new-body is not one form:
   COUNT forms were read (nil when the body does not parse); QN? says whether
   the call addressed the enclosing form by qn."
  [count qn?]
  (str "Nothing was written. "
       (cond
         (nil? count)
         "Pass one balanced form as :new-body (check its brackets and strings)."

         (zero? count)
         "Pass the one replacement form as :new-body; to remove the form, use delete-form."

         qn?
         (str "To change several forms, pass the WHOLE enclosing form as :new-body "
              "and address it by qn (omit target-line/target-col); to add an element "
              "to a collection literal, use coll-insert.")

         :else
         (str "Pass the WHOLE top-level form as :new-body to change several forms: "
              "give :file + :target-line and omit :target-col (a positional replace, "
              "which also reaches a nameless form); to add an element to a "
              "collection literal, use coll-insert."))))

(defn- inline-body-arity-error
  "The refusal an inline sub-sexp patch earns when SOURCE is not exactly one
   form, naming the remedy that fits (`inline-body-remedy`); nil when it is
   one form. QN? says whether the call addressed its form by qn."
  [source qn?]
  (try
    (let [form-count (->> (:children (rparser/parse-string-all source))
                          (remove #(contains? #{:whitespace :newline :comma :comment}
                                              (rnode/tag %)))
                          count)]
      (when (not= 1 form-count)
        (str "Inline-patch :new-body must contain exactly one Clojure form; got "
             form-count ". " (inline-body-remedy form-count qn?))))
    (catch Exception e
      (str "Inline-patch :new-body must contain exactly one parseable Clojure form: "
           (str/replace (str (ex-message e)) #"[.\s]+$" "") ". "
           (inline-body-remedy nil qn?)))))

(defn- ns-spec-loss-refusal
  "Pure: the refusal a whole-form rewrite from `old-src` to `new-body` earns.

   Input:  old-src  — source of the form being replaced, or nil when unreadable
           new-body — replacement form source
   Output: {:error str :reason :ns-spec-loss :lost {kw [sym]}} when `new-body`
           drops a :require / :import / :refer / alias `old-src` declares, else
           nil — including whenever either side is not readable as an ns form,
           so it is inert on every non-ns write and needs no shape test at the
           call site.

   Direction-sensitive: only losses refuse; additions are invisible."
  [old-src new-body]
  (when-let [lost (and old-src
                       (not (str/blank? new-body))
                       (validate/ns-spec-loss old-src new-body))]
    {:error  (str "write-form refused — the replacement ns form drops "
                  (str/join ", "
                            (for [[k vs] lost]
                              (str (name k) " " (str/join ", " (map str vs)))))
                  ". Retyping a whole ns form loses specs silently. Use "
                  "ns-edit for require/import/refer changes, or pass "
                  ":allow-ns-spec-loss? true to declare the removal.")
     :reason :ns-spec-loss
     :lost   lost}))

(defn- ns-spec-loss-guard
  "Refuse a whole-form rewrite that would drop a :require / :import / :refer /
   alias the addressed ns form currently declares.

   Input:  locator  — extract-form address map: {:file str :line int} or
                      {:file str :name str}
           new-body — replacement form source
           allow?   — truthy disables the guard (caller declared the removal)
   Output: the `ns-spec-loss-refusal` map when specs would be lost, else nil.
           The locator is read only while the guard is armed.

   Address writes resolve their own old source and call `ns-spec-loss-refusal`
   directly; this wrapper serves the qn-resolved paths."
  [locator new-body allow?]
  (when-not allow?
    (ns-spec-loss-refusal (:form-str (structural/extract-form locator))
                          new-body)))

(defn- head-signature
  "Identity key of a top-level list form: its first two tokens joined by a
   space (\"defn emit\", \"m/=> emit\"), plus the dispatch token for defmethod,
   whose identity includes it.

   Input:  node — rewrite-clj node
   Output: str, or nil for a non-list node or a form carrying fewer than two
           tokens (nothing stable to key on)."
  [node]
  (when (= :list (rnode/tag node))
    (let [toks (->> (rnode/children node)
                    (remove #(contains? #{:whitespace :newline :comma :comment}
                                        (rnode/tag %)))
                    (take 3)
                    (mapv rnode/string))]
      (when (>= (count toks) 2)
        (str/join " " (take (if (= "defmethod" (first toks)) 3 2) toks))))))

(defn- top-level-signatures
  "Head signatures of every top-level list form in `content`, with 1-based
   start lines.

   Input:  content — Clojure source string
   Output: [{:signature str :line int} …] in source order; [] when `content`
           does not parse."
  [content]
  (try
    (loop [nodes (:children (rparser/parse-string-all content))
           line  1
           acc   []]
      (if-let [node (first nodes)]
        (let [newlines (dec (count (str/split (rnode/string node) #"\n" -1)))
              sig      (head-signature node)]
          (recur (rest nodes)
                 (+ line newlines)
                 (cond-> acc sig (conj {:signature sig :line line}))))
        acc))
    (catch Exception _ [])))

(defn- duplicate-warning-message
  "Pure: the advisory text of one duplicated spliced signature."
  [{:keys [form-count span sig n lines named]}]
  (str "write-form spliced " form-count
       " top-level forms" span "; `" sig
       "` also occurs at "
       (if (> (count named) 1) "lines " "line ")
       (str/join ", " named)
       " — " (count lines)
       " copies in the file, new-body supplied " n
       ". Delete the stale copy, or drop that"
       " form from new-body."))

(defn- duplicate-warning
  "Pure: the warning map for spliced signature `sig` supplied `n` times, or
   nil when the result holds no more copies than the splice supplied."
  [{:keys [result inside? form-count span]} [sig n]]
  (let [lines (mapv :line (filter #(= sig (:signature %)) result))]
    (when (> (count lines) n)
      (let [shadowed (vec (remove inside? lines))
            named    (if (seq shadowed) shadowed lines)]
        {:warning        :duplicate-spliced-form
         :signature      sig
         :spliced-count  n
         :result-count   (count lines)
         :lines          lines
         :shadowed-lines named
         :message        (duplicate-warning-message
                          {:form-count form-count :span span :sig sig :n n
                           :lines lines :named named})}))))

(defn- splice-line-window
  "Pure: {:inside? pred :span text} of the lines the splice occupies."
  [replaced-lines new-form-str]
  (let [start (first replaced-lines)
        end   (when start
                (+ start (dec (count (str/split-lines new-form-str)))))]
    {:inside? (fn [ln] (boolean (and start (<= start ln end))))
     :span    (if start (str " over lines " start "-" end) "")}))

(defn- duplicate-splice-warnings
  "Soft guard for a MULTI-form write-form splice: a spliced top-level form
   whose head signature also occurs elsewhere in the resulting content — the
   duplicated satellite (a second `(m/=> emit …)`) that neither the splice nor
   `clojure check` reports.

   Input:  splice — {:new-content str :new-form-str str :form-count int
                     :replaced-lines [start end]}
   Output: vector of {:warning :duplicate-spliced-form :signature str
                      :spliced-count int :result-count int :lines [int]
                      :shadowed-lines [int] :message str} sorted by signature,
           else nil.

   nil whenever :form-count is absent or 1, :new-content is absent (an
   apply-mode response carrying no content), or no spliced signature occurs
   more often in the result than :new-body itself supplies. Advisory only —
   it never refuses the write."
  [{:keys [new-content new-form-str replaced-lines form-count]}]
  (when (and (integer? form-count) (> form-count 1)
             (string? new-content) (string? new-form-str))
    (let [spliced  (frequencies (map :signature (top-level-signatures new-form-str)))
          ctx      (merge {:result     (top-level-signatures new-content)
                           :form-count form-count}
                          (splice-line-window replaced-lines new-form-str))
          warnings (keep #(duplicate-warning ctx %) spliced)]
      (when (seq warnings) (vec (sort-by :signature warnings))))))

(defn- with-splice-report
  "Attach a splice's multiplicity — :form-count / :multi-form? — any
   duplicate-signature :warnings, and the replaced sub-sexp echo to a
   write-form response.

   Input:  response — map about to be wrapped as an MCP text-result
           splice   — the splice-form-at map, or the write-form-file result
                      that carries the same keys
   Output: response plus :form-count / :multi-form? when the splice carries
           them, plus :warnings when a spliced head signature is duplicated
           outside the replaced range, plus :replaced — the pre-splice source
           of the node that was overwritten, truncated at 240 chars — when the
           splice carries :old-sub-str.

   :form-count / :multi-form? are inert for an inline sub-sexp splice;
   :replaced is inert for a whole-form splice."
  [response splice]
  (let [warnings (duplicate-splice-warnings splice)
        replaced (when-let [s (:old-sub-str splice)]
                   (if (> (count s) 240) (str (subs s 0 240) " …") s))]
    (cond-> response
      (contains? splice :form-count)  (assoc :form-count  (:form-count splice))
      (contains? splice :multi-form?) (assoc :multi-form? (:multi-form? splice))
      (seq warnings)                  (assoc :warnings warnings)
      replaced                        (assoc :replaced replaced))))

(def ^:private positional-preview-keys
  "Keys a nameless write's preview splice carries that an applied write does
   not answer."
  [:preview? :new-content :old-form-str :new-form-str])

(defn- land-positional!
  "Boundary: write the positional `splice` computed from `source`, answering
   the report map, or {:error ..} when the guarded write refused."
  [file scope source splice]
  (let [base (-> (apply dissoc splice positional-preview-keys)
                 (assoc :command "write-form" :mode :positional))]
    (if (= (:new-content splice) source)
      (assoc base :unchanged? true)
      (let [written (write-address-source! file scope :carto-write-form-positional
                                           (fg/content-hash source)
                                           (:new-content splice))]
        (if (:error written)
          written
          (assoc base :write-mode (:write-mode written)))))))

(defn- positional-outcome
  "The report map of a positional write, or {:error ..}: the splice's own
   refusal, the preview, else the landed write."
  [{:keys [file scope preview?]} source splice]
  (cond
    (:error splice) splice
    preview?        (assoc splice :command "write-form" :mode :positional)
    :else           (land-positional! file scope source splice)))

(defn- write-positional!
  "Nameless write-form at :file + :target-line [+ :target-col].

   The target is `positional-target`: an absolute :file, or a relative one
   resolved in the checkout :scope names, and never a file outside that
   checkout. The splice is computed as a preview by
   `coordinate-patch/write-nameless!`, then the new content goes through the
   guarded :file/write dispatch with the hash of the content it was computed
   from, so carto re-projects the file: the route a qn write takes. A preview
   answers without dispatching; a byte-identical splice writes nothing.

   Params: {:file :scope :new-body :preview? :target-line :target-col
            :allow-ns-spec-loss?}"
  [{:keys [scope] :as params}]
  (let [target (write-target/positional-target (:file params) scope)]
    (if (:error target)
      (error-result (:error target))
      (let [params  (assoc params :file (:file target))
            ports   coordinate-patch/default-ports
            source  ((:read-file ports) (:file params))
            splice  (coordinate-patch/write-nameless!
                     ports
                     (-> (select-keys params [:file :new-body :target-line :target-col
                                              :allow-ns-spec-loss?])
                         (assoc :preview? true)))
            outcome (positional-outcome params source splice)]
        (if (:error outcome)
          (error-result (:error outcome))
          (text-result (with-splice-report outcome splice)))))))

(defn- write-anchor
  "Canonical target address, retaining a defmethod dispatch discriminator."
  [{:keys [qn function]}]
  (let [raw-qn (or qn function)
        anchor (anchor/parse-anchor raw-qn)
        dispatch (some-> anchor anchor/anchor->dispatch)
        base-qn (or (some-> anchor anchor/anchor->qn)
                    (some-> anchor anchor/anchor->short-name)
                    raw-qn)]
    {:qn (if dispatch (str base-qn "::" dispatch) base-qn)
     :base-qn base-qn :dispatch dispatch}))

(defn- inline-coordinate-error
  [{:keys [target-line target-col]}]
  (str "Inline sub-sexp patch needs BOTH 'target-line' AND 'target-col' "
       "(together they address one inner form). You passed "
       (cond (and target-line (not target-col)) "'target-line' alone"
             (and target-col (not target-line)) "'target-col' alone"
             :else "only one coordinate")
       ". Pass the other coordinate for an inner patch. For a WHOLE-FORM "
       "replace, omit target-line/target-col entirely — "
       "qn (+ optional :file) resolves the form (append ::dispatch to qn to "
       "pick a specific defmethod)."))

(defn- inline-patch-error
  "The arity refusal of an inline patch's :new-body; nil when the request is
   not an inline patch, has no body, or its body is one form."
  [{:keys [qn new-body target-line target-col]}]
  (when (and target-line target-col (not (str/blank? new-body)))
    (inline-body-arity-error new-body (not (str/blank? qn)))))

(defn- partial-coordinates?
  "True when exactly one of :target-line and :target-col is given."
  [{:keys [target-line target-col]}]
  (boolean (and (or target-line target-col)
                (not (and target-line target-col)))))

(defn- named-write-verdict
  "The verdict of a write that names its form by qn."
  [{:keys [new-body] :as params} inline-error]
  (cond
    (str/blank? new-body)
    "Provide 'new-body' — the replacement form source string"
    (partial-coordinates? params)
    (inline-coordinate-error params)
    :else inline-error))

(defn- semantic-write-verdict
  "Validate semantic-write arguments without touching the index or filesystem.
   A nil verdict means the collected request is ready for target resolution."
  [{:keys [qn] :as params}]
  (let [inline-error (inline-patch-error params)]
    (if (str/blank? qn)
      (or inline-error ::nameless)
      (named-write-verdict params inline-error))))

(defn- nameless-write-verdict
  [{:keys [file new-body target-line] :as params}]
  (cond
    (and (not (str/blank? file)) target-line (not (str/blank? new-body)))
    (write-positional! params)
    (and (not (str/blank? file)) target-line)
    (error-result "Provide 'new-body' — the replacement form source string")
    :else
    (error-result
     (str "Provide 'qn' — a qualified name like ns/fn-name — "
          "or :file + :target-line to replace a nameless top-level form"))))

(defn- splice-target
  "Build the patch at TARGET; leaf/inline coordinates select a sub-sexp.
   :line-col picks one of several top-level forms sharing :line."
  [{:keys [file line line-col target-line target-col new-body]}]
  (if (and target-line target-col)
    (structural/splice-sexp-at
     {:file file :target-line target-line :target-col target-col
      :new-body new-body})
    (structural/splice-form-at
     (cond-> {:file file :line line :new-body new-body}
       line-col (assoc :col line-col)))))

(defn- patch-verdict
  "The refusal that precedes a target's patch, or the built patch."
  [target params]
  (if-let [refusal (:error target)]
    (error-result refusal)
    (let [patch (assoc (splice-target
                        (merge (select-keys params [:target-line :target-col :new-body])
                               target))
                       :target target)]
      (if (:error patch) (error-result (:error patch)) patch))))

(defn- render-write-preview
  [patch {:keys [qn file preview-variant]} mode]
  (let [base {:command "write-form" :ok true :qn qn :file file :mode mode}
        preview (preview/render patch base
                                (when preview-variant {:variant preview-variant}))]
    (cond-> preview
      (:sub-form? patch)
      (assoc :sub-form? true :target-line (:target-line patch)
             :target-col (:target-col patch)
             :old-sub-str (:old-sub-str patch)
             :new-sub-str (:new-sub-str patch)))))

(defn- preview-write-result
  [patch params mode summaries]
  (text-result
   (-> (render-write-preview patch params mode)
       (assoc :file (get-in patch [:target :file]))
       (merge summaries)
       (with-splice-report patch))))

(defn- cross-repo-refusal
  "The data-safety refusal for a qn the KG resolves to `kg-file` while the
   caller pinned `pinned-file`."
  [qn kg-file pinned-file]
  {:error (str "write-form refused (data-safety): qn " qn
               " resolves in the carto KG to " kg-file
               " but :file was " pinned-file
               ". This qn is ambiguous across repos — omit "
               ":file to accept the KG target, or pass a file "
               "containing the requested form.")})

(defn- location-refusal
  "Refusal of the target's location: a worktree write refusal, else a pinned
   file other than the KG's that does not hold the requested form."
  [{:keys [file qn pid]}
   {:keys [kg-file pinned-file different-file? requested-form]}]
  (or (when-let [e (config/worktree-write-refusal pid file "write-form")]
        {:error e})
      (when (and different-file? (nil? requested-form))
        (cross-repo-refusal qn kg-file pinned-file))))

(defn- form-guard-refusal
  "Refusal of the whole-form guards, in order: an ambiguous form, then a
   lost ns spec."
  [{:keys [file line qn]} {:keys [new-body allow-ns-spec-loss?]}]
  (or (file-ops/ambiguous-form-guard {:file file :qn qn :op "write-form"})
      (ns-spec-loss-guard {:file file :line line} new-body allow-ns-spec-loss?)))

(defn- target-verdict
  "First applicable target refusal; ordering is part of the write contract."
  [target params resolution]
  (or (location-refusal target resolution)
      (when-not (:inline-patch? target)
        (form-guard-refusal target params))))

(defn- aimed
  "TARGET placed on the form of its file that defines the asked name
   (`name-guard/aim`), or carrying the :error that refuses the write. ENTRY-ID
   is the index row it was resolved from, nil for a structural resolution.
   :pre-hash is the hash of the very text judged."
  [{:keys [file qn line target-line target-col inline-patch?] :as target} {:keys [new-body]} entry-id]
  (op-facts/hold-pre-image! file)
  (let [{:keys [refusal] :as aim}
        (name-guard/aim (cond-> {:op "write-form" :file file :qn qn :line line
                                 :entry-id entry-id :new-body new-body}
                          inline-patch? (assoc :position [target-line target-col])))
        placed (merge target {:pre-hash (fg/file-hash file)} (dissoc aim :refusal :col)
                      (when-let [col (:col aim)] {:line-col col}))]
    (assoc placed :error
           (or refusal
               (when (and (:target-line aim) (not (str/blank? new-body)))
                 (inline-body-arity-error (dialect/normalize file new-body) true))))))

(defn- requested-indexed-form
  "Find the target in a caller-pinned file, but only in its own namespace."
  [pinned-file {:keys [base-qn qn]}]
  (let [qn-ns (when (str/includes? base-qn "/")
                (first (str/split base-qn #"/" 2)))
        file-ns (:ns-name (structural/ns-declaration {:file pinned-file}))
        found (when (or (nil? qn-ns) (= qn-ns (some-> file-ns str)))
                (structural/extract-form {:file pinned-file :name qn}))]
    (when (and (map? found) (:start-line found) (not (:error found))) found)))

(defn- leaf-coordinate
  "The caller's coordinate K, else the resolved leaf's K when LEAF?."
  [params resolved leaf? k]
  (or (get params k)
      (when leaf? (get resolved k))))

(defn- dispatch-start-line
  "Start line of the defmethod QN names in FILE; nil for a qn with no
   dispatch or for an inline patch."
  [file qn dispatch inline-patch?]
  (when (and dispatch (not inline-patch?))
    (:start-line (structural/extract-form {:file file :name qn}))))

(defn- indexed-target-location
  [params resolved {:keys [qn dispatch]} requested-form leaf?]
  (let [file (if requested-form (:file params) (:file resolved))
        target-line (leaf-coordinate params resolved leaf? :target-line)
        target-col (leaf-coordinate params resolved leaf? :target-col)
        inline-patch? (and target-line target-col)]
    {:file file
     :line (or (:start-line requested-form)
               (dispatch-start-line file qn dispatch inline-patch?)
               (:line resolved))
     :target-line target-line :target-col target-col
     :inline-patch? inline-patch? :qn qn
     :old-body (if requested-form (:form-str requested-form)
                   (:form-text resolved))}))

(defn- indexed-target
  "Resolve the indexed target, explicit file override and leaf coordinates."
  [params resolved pid]
  (let [{:keys [base-qn qn] :as anchor} (write-anchor params)
        pinned-file (:file params)
        kg-file (:file resolved)
        different-file? (and (not (str/blank? pinned-file))
                             (not= (.getCanonicalPath (java.io.File. ^String pinned-file))
                                   (.getCanonicalPath (java.io.File. ^String kg-file))))
        requested-form (when different-file?
                         (requested-indexed-form pinned-file
                                                 {:base-qn base-qn :qn qn}))
        target (assoc (indexed-target-location params resolved anchor requested-form
                                               (and (:leaf? resolved) (not requested-form)))
                      :pid pid)
        context {:kg-file kg-file :pinned-file pinned-file
                 :different-file? different-file? :requested-form requested-form}]
    (assoc target :error (:error (target-verdict target params context)))))

(defn- fallback-allowed?
  [pid {:keys [file]} diag]
  (not (or (= :resolved/index-stale (:resolved/miss diag))
           (and (not (str/blank? file))
                (nil? (config/worktree-write-refusal pid file "write-form"))))))

(defn- fallback-target
  "Resolve an unindexed target through ns→file, without guessing stale rows."
  [params diag pid]
  (when (fallback-allowed? pid params diag)
    (or (file-ops/fallback-resolve (:qn params) pid)
        (resolve-support/fallback-resolve-any (:qn params)))))

(defn- fallback-patch
  [{:keys [file line]} params pid]
  (let [qn (:qn params)
        inline-patch? (and (:target-line params) (:target-col params))
        line (if (and (:dispatch params) (not inline-patch?))
               (or (:start-line (structural/extract-form {:file file :name qn})) line)
               line)
        target (merge {:file file :line line :inline-patch? inline-patch?
                       :qn qn :pid pid}
                      (select-keys params [:target-line :target-col]))
        refusal (target-verdict target params {})]
    (patch-verdict (if refusal
                     (assoc target :error (:error refusal))
                     (aimed target params nil))
                   params)))

(defn- dispatch-effects
  [ctx]
  (:effects (if (and (map? ctx) (contains? ctx :ok)) (:ok ctx) ctx)))

(defn- dispatch-sig-change
  [effects]
  (when-let [event (some #(when (= :carto/edges-dirty (first %)) (second %))
                         (or (:dispatch-n effects) []))]
    (let [old-sigs (:old-sigs event) new-sigs (:new-sigs event)
          nm (first (:changed-fns event))]
      (when (and nm (or (contains? old-sigs nm) (contains? new-sigs nm)))
        {:old (get old-sigs nm) :new (get new-sigs nm)}))))

(defn- dispatch-impact
  [effects]
  (let [event (some #(when (= :carto/impact-warning (first %)) (second %))
                    (or (:dispatch-n effects) []))]
    {:caller-count (or (:caller-count event) 0)
     :warnings-queued? (some? event)}))

(defn- indexed-write-response
  [patch params bundle ctx]
  (let [{:keys [target]} patch
        effects (dispatch-effects ctx)
        base (merge {:command "write-form" :ok true :qn (:qn params)
                     :file (:file target) :replaced-lines (:replaced-lines patch)
                     :mode :indexed :sig-change (dispatch-sig-change effects)
                     :impact (dispatch-impact effects)}
                    (:summaries bundle)
                    (landed! "write-form" (:file target) (:pid target)))]
    (text-result
     (-> (cond-> base
           (:sub-form? patch)
           (assoc :sub-form? true :target-line (:target-line patch)
                  :target-col (:target-col patch)))
         (with-splice-report patch)))))

(defn- dispatch-indexed-patch!
  "The indexed write boundary: dispatch once, then report refusal or landed patch."
  [patch params bundle]
  (with-dispatch
    (fn [dispatch]
      (let [{:keys [target]} patch]
        (run-ok (dispatch-file-write!
                 dispatch :handle-write-form-failed
                 {:path (:file target) :content (:new-content patch)
                  :fn-name (:qn params) :scope (:pid target)
                  :kg-tx-id (get-in bundle [:kg-plan :kg.tx/id])
                  :requester :carto-write-form :expected-hash (:pre-hash target)})
                (fn [ctx]
                  (tx-plan/emit-verified! bundle :write-form)
                  (indexed-write-response patch params bundle ctx)))))))

(defn- indexed-patch
  "The patch of an indexed write. An edn leaf is placed by its key path in the
   file; every other form must define the asked name (`aimed`)."
  [params resolved pid]
  (let [target (indexed-target params resolved pid)]
    (patch-verdict
     (cond
       (:error target)   target
       (:leaf? resolved) (assoc target :pre-hash (fg/file-hash (op-facts/hold-pre-image! (:file target))))
       :else             (aimed target params (:entry-id resolved)))
     params)))

(defn- replacement-bundle
  [patch params]
  (let [{:keys [target]} patch]
    (tx-plan/bundle :kg.tx/replace-form
                    {:qn (:qn params) :new-body (:new-body params) :scope (:pid target)}
                    (assoc (:resolved target) :file (:file target) :line (:line target)
                           :qn (:qn params) :old-body (:old-body target)))))

(defn- indexed-write-verdict
  [patch params]
  (if-not (:target patch)
    patch
    (let [patch (assoc-in patch [:target :resolved] (:resolved params))
          bundle (replacement-bundle patch params)]
      (tx-plan/emit-planned! bundle)
      (if (:preview? params)
        (preview-write-result patch params :indexed (:summaries bundle))
        (dispatch-indexed-patch! patch params bundle)))))

(defn- fallback-write-response
  [patch params]
  (let [target (:target patch)
        base {:command "write-form" :ok true :qn (:qn params)
              :file (:file target) :replaced-lines (:replaced-lines patch)
              :mode :fallback :sig-change nil
              :impact {:caller-count 0 :warnings-queued? false}}]
    (text-result
     (-> (cond-> base
           (:sub-form? patch)
           (assoc :sub-form? true :target-line (:target-line patch)
                  :target-col (:target-col patch)))
         (with-splice-report patch)))))

(defn- fallback-write-verdict!
  "The ns→file fallback write boundary: guarded spit after patch construction."
  [patch params]
  (cond
    (not (:target patch)) patch
    (:preview? params) (preview-write-result patch params :fallback {})
    :else
    (if-let [refusal (guarded-spit! (get-in patch [:target :file])
                                    (get-in patch [:target :pre-hash])
                                    (:new-content patch))]
      (error-result refusal)
      (fallback-write-response patch params))))

(defn- single-file-refusal
  "Refusal of an explicit-file write: a worktree write refusal, else, unless
   it is an inline patch, a lost ns spec."
  [params pid]
  (let [file (:file params)]
    (or (when-let [e (config/worktree-write-refusal pid file "write-form")]
          {:error e})
        (when-not (and (:target-line params) (:target-col params))
          (ns-spec-loss-guard {:file file :name (:qn params)}
                              (:new-body params)
                              (:allow-ns-spec-loss? params))))))

(defn- single-file-write-request
  "The `file-ops/write-form-file` request of an explicit-file write: every
   request key present, nil when `params` lacks it."
  [params]
  (into {} (map (juxt identity params))
        [:file :qn :new-body :preview? :target-line :target-col
         :allow-ns-spec-loss?]))

(defn- single-file-write-answer
  "Answer of a structural file write `result`: its error, else the
   single-file write-form answer with its splice report."
  [result]
  (if (:error result)
    (error-result (:error result))
    (text-result (-> (assoc result :command "write-form" :mode :single-file)
                     (with-splice-report result)))))

(defn- single-file-write-verdict!
  "The explicit-file boundary; the structural file op holds its file lock."
  [params pid]
  (if-let [refusal (single-file-refusal params pid)]
    (error-result (:error refusal))
    (single-file-write-answer
     (locked-file-op (:file params)
                     #(name-guard/by-name! "write-form" file-ops/write-form-file
                                           (single-file-write-request params))))))

(defn- unresolved-write-verdict
  [params diag pid]
  (if-not (str/blank? (:file params))
    (single-file-write-verdict! params pid)
    (error-result (resolve-support/miss-explanation (:qn params) pid diag))))

(defn- resolved-write-verdict
  [params pid diag]
  (if-let [resolved (:resolved/loc diag)]
    (indexed-write-verdict (indexed-patch params resolved pid)
                           (assoc params :resolved resolved))
    (if-let [fallback (fallback-target params diag pid)]
      (fallback-write-verdict! (fallback-patch fallback params pid) params)
      (unresolved-write-verdict params diag pid))))

(defn- collect-write-request
  [params]
  (let [anchor (write-anchor params)]
    (merge params
           {:qn (:qn anchor) :base-qn (:base-qn anchor) :dispatch (:dispatch anchor)}
           {:pid (config/resolve-scope-or-pwd (:scope params))})))

(defn handle-semantic-write-form
  "Surgically replace a qn's form, or an inner sexp at BOTH target coordinates.

   Resolution: KG, then ns→file, then an explicit :file. A caller-pinned file
   must contain the target in the qn's namespace. Leaf locations supply inline
   coordinates unless explicit ones win. Inline :new-body is exactly one form.

   Previews splice without writing; :preview-variant selects the configured
   renderer. Whole-form writes report multiplicity and duplicate warnings.
   Removing ns requires/imports/refers/aliases is refused on every path unless
   :allow-ns-spec-loss? is true; use ns-edit for a spec-only change.

   Indexed writes dispatch :file/write; fallback writes use guarded-spit!.
   Both hash before splicing and refuse a concurrent change. Positional and
   single-file writes hold the same lock via locked-file-op.

   Params: {:qn str :new-body str :scope str :file str :preview? bool
            :preview-variant kw? :target-line int? :target-col int?
            :allow-ns-spec-loss? bool?}
   Returns {:ok bool :file str :replaced-lines [s e] :sig-change map
            :impact {:caller-count int :warnings-queued? bool}
            :sub-form? bool? :preview? bool? :preview-variant kw?
            :form-count int? :multi-form? bool? :warnings [map]?}"
  [params]
  (let [request (collect-write-request params)
        verdict (semantic-write-verdict request)]
    (cond
      (= ::nameless verdict) (nameless-write-verdict request)
      verdict (error-result verdict)
      :else (resolved-write-verdict
             request (:pid request)
             (carto-interceptors/resolve-form-location* (:qn request) (:pid request))))))

(defn- address-write-plan
  "Promote + pipeline of an address write: Result {:source :splice} for
   `new-body` replacing the form `requested` addresses in `file`, or the first
   refusal: blank new-body, unloadable address, ns-spec loss (unless
   `allow-ns-spec-loss?`), splice error."
  [{:keys [file new-body allow-ns-spec-loss?]} requested]
  (if (str/blank? new-body)
    (refused "Provide 'new-body' — the replacement form source string")
    (r/let-ok [{:keys [source resolved]} (promote-map (load-address-target file requested))
               _      (promote-map (when-not allow-ns-spec-loss?
                                     (ns-spec-loss-refusal (:body-str resolved) new-body)))
               splice (promote-map (form-address/replace-address file source requested new-body))]
      (r/ok {:source source :splice splice}))))

(defn- address-splice-lines
  "Pure: [start end] lines of the form an address `splice` replaced or removed."
  [splice]
  [(get-in splice [:address :syntax :line])
   (get-in splice [:address :syntax :end-line])])

(defn- land-address-splice!
  "Boundary of an address write/delete: answer `base` with :new-content on
   `preview?`, else write the splice through `write-address-source!` (hash of
   `source` as the expected pre-image) and answer `base` with :write-mode."
  [{:keys [file scope preview?]} requester base {:keys [source splice]}]
  (if preview?
    (text-result (assoc base :new-content (:source splice)))
    (answer (write-address-source! file scope requester
                                   (fg/content-hash source) (:source splice))
            #(assoc base :write-mode (:write-mode %)))))

(defn- handle-address-write
  "write-form of the structural address `requested` in :file. The ns-spec loss
   refusal of the qn paths applies here too."
  [{:keys [file preview? new-body] :as params} requested]
  (run-ok (address-write-plan params requested)
          (fn [{:keys [splice] :as plan}]
            (land-address-splice!
             params :carto-write-form-address
             (assoc (address-result-base "write-form" file requested splice)
                    :preview? (boolean preview?)
                    :replaced-lines (address-splice-lines splice)
                    :old-sub-str (:body-str splice)
                    :new-sub-str new-body)
             plan))))

(defn- write-position
  "Normalize :position to :after/:before/:replace, nil absent, ::invalid
   for all unsupported types. Numeric input must never throw. One parser
   for write-form and insert-form: `form-insert/position`."
  [v]
  (let [pos (form-insert/position v)]
    (if (r/err? pos) ::invalid (:ok pos))))

(defn- positional-write-result
  "Re-tag an insert-form result produced for a positional write-form, so the
   caller sees write-form answered with an insert (no :replaced-lines)."
  [result]
  (let [text (:text result)
        m    (when (string? text)
               (try (json/read-str text :key-fn keyword) (catch Exception _ nil)))]
    (if (and (map? m) (not (:error m)))
      (text-result (assoc m :command "write-form" :inserted-via "insert-form"
                          :position-mode :insert))
      result)))

(declare handle-insert-form replace-write-form)

(defn handle-write-form
  "Write a form: a structural address (@path~fingerprint in :qn, with :file)
   is written by address; otherwise the semantic qn path resolves it.

   A qn whose file a FOREIGN language tier owns is written by that tier: its
   splice, gated by its own formatter, then a re-index of the scope.
   `foreign-ops/write-form` answers nil for every Clojure qn, so that path is
   unchanged.

   Every branch is bracketed by the attributed `:carto/operation-*` facts the
   apply-patch! path emits, so an edit that never reaches a patch transaction
   is still attributable to the agent that asked for it. The completed fact
   carries the diff: each write path holds the target's pre-image where it
   hashes the file before splicing (`op-facts/hold-pre-image!`).

   `:position` \"after\" / \"before\" is an INSERT anchored on :qn, routed to
   `handle-insert-form`; the anchor is never replaced. \"replace\" (or no
   :position) is the whole-form replace. Any other value is refused.

   Any `dry-run-keys` spelling is read as `:preview? true`."
  [params]
  (let [params (-> params dry-run-as-preview wf-params/normalize)
        pos    (write-position (:position params))]
    (cond
      (= ::invalid pos)
      (error-result (str "write-form: :position must be \"after\", \"before\" or "
                         "\"replace\"; got " (pr-str (:position params))
                         ". Nothing was written."))

      (wf-params/refusal params)
      (error-result (wf-params/refusal params))

      (#{:after :before} pos)
      (let [anchor (or (:qn params) (:function params))]
        (if (str/blank? anchor)
          (error-result (str "write-form: :position " (name pos)
                             " needs :qn naming the anchor form. Nothing was written."))
          (positional-write-result
           (handle-insert-form (-> params
                                   (dissoc :qn :function :position :after :before)
                                   (assoc pos anchor))))))

      :else
      (replace-write-form params))))

(def ^:dynamic *load-verifier*
  "Live compile verification port; bind to a stub in handler tests."
  #'patch-apply/verify-load!)

(defn- dispatch-write-form
  "write-form by route: a structural address, the `<ns>/ns` form, a foreign
   tier, else the semantic qn path."
  [params]
  (if-let [requested (address-request params)]
    (handle-address-write params requested)
    (or (ns-form-write params)
        (foreign-ops/write-form params)
        (handle-semantic-write-form params))))

(defn- verify-load-target
  "Pure: the file a landed write-form `payload` owes a live load verification,
   or nil when `params` did not opt in (:verify-load?), the call previewed, or
   the payload is not a successful write naming a file."
  [params payload]
  (when (and (coerce-bool (:verify-load? params))
             (not (:preview? params))
             (true? (:ok payload))
             (string? (:file payload)))
    (:file payload)))

(defn- verify-load-qns
  "Pure: the qns a load verification checks: `qn` when it is a semantic qn
   string, else []."
  [qn]
  (if (and (string? qn) (not (str/starts-with? qn "@")))
    [qn]
    []))

(defn- rollback-answer
  "Pure: the :load-verify-failed answer after a rollback attempt.
   `original` is the held pre-image (nil when unavailable); `rollback` is
   `guarded-spit!`'s refusal, nil when it wrote."
  [lv file original rollback]
  (error-result :load-verify-failed
                {:load-verify lv
                 :file file
                 :rolled-back? (and (string? original) (nil? rollback))
                 :rollback-error (or rollback
                                     (when-not (string? original)
                                       "pre-image unavailable"))}))

(defn- rollback-write!
  "Boundary: restore `original` over `file` while it still hashes as
   `post-hash`, reload it when restored, and answer `rollback-answer`."
  [lv file original post-hash]
  (let [rollback (when (string? original)
                   (guarded-spit! file post-hash original))]
    (when (and (string? original) (nil? rollback))
      (*load-verifier* [file]))
    (rollback-answer lv file original rollback)))

(defn- verify-load!
  "Boundary: live-load `file` after a landed write-form `result`, against the
   held pre-image. Answers `result` with :load-verify merged, or on a failed
   load with :rollback-on-load-fail? the `rollback-write!` answer."
  [params result file]
  (let [post-hash (fg/file-hash file)
        original  (get (some-> op-facts/*pre-images* deref) file)
        lv        (*load-verifier*
                   [file]
                   (verify-load-qns (or (:qn params) (:function params)))
                   {:pre-images      (if (string? original) {file original} {})
                    :repair-aliases? (boolean (coerce-bool (:repair-aliases? params)))})]
    (if (and (not (:load-ok? lv))
             (coerce-bool (:rollback-on-load-fail? params)))
      (rollback-write! lv file original post-hash)
      (merge-payload result {:load-verify lv}))))

(defn- replace-write-form
  "The whole-form / inline replace path of `handle-write-form`.

   Successful writes may opt into the same live load verifier as patch edits.
   Only the file reported by the write is loaded; failed writes and previews
   never reload. The verifier receives the held pre-image, so a reload that
   silently skipped the written form is a failure (:line-drift), and
   :repair-aliases? opts into its stale-alias repair. On load failure an
   optional rollback restores the held pre-image only if the file still has
   the hash of our post-write image.

   The qn `<ns>/ns` is the namespace's ns form: a string-literal :new-body
   replaces only its docstring (see `ns-form-write`)."
  [params]
  (op-facts/with-operation-facts
   {:command  "write-form"
    :scope    (config/resolve-scope-or-pwd (:scope params))
    :preview? (:preview? params)
    :file     (:file params)}
   (fn []
     (let [result (dispatch-write-form params)]
       (if-let [file (verify-load-target params (result-payload result))]
         (verify-load! params result file)
         result)))))

(defn- read-insert-source
  "Boundary read of `file` for insert-form: (r/ok source), else the
   \"Cannot read source\" refusal."
  [file]
  (r/map-err (r/try-effect* :carto/refused (fs-port/read-file file))
             #(assoc % :message (str "Cannot read source: " file))))

(defn- insert-plan
  "Promote + pipeline of insert-form's Clojure tier: Result {:source :ins} for
   `new-body` inserted into `file` per the promoted `request`, or the first
   refusal: missing file, blank new-body, unreadable source, then
   `form-insert/plan`'s typed refusal."
  [{:keys [file new-body]} request]
  (cond
    (not (and (string? file) (not (str/blank? file))))
    (refused "Provide 'file' — absolute path to target file")

    (str/blank? new-body)
    (refused "Provide 'new-body' — the form source to insert")

    :else
    (r/let-ok [source (read-insert-source file)
               ins    (form-insert/plan file source new-body request)]
      (r/ok {:source source :ins ins}))))

(defn- insert-anchors
  "Pure: the {:before :after} anchor pair of a promoted insert `request`; the
   side its :direction does not name is nil."
  [{:keys [direction anchor]}]
  {:before (when (= :before direction) anchor)
   :after  (when (= :after direction) anchor)})

(defn- write-insert!
  "Boundary of a planned insert: :file/write `new-content` (expected hash
   `pre-hash`), answering `base` plus the bundle summaries and landed fields;
   without an event core, `guarded-spit!` and a :fallback answer."
  [{:keys [file pid pre-hash new-content bundle base]}]
  (if-let [dispatch (file-write-dispatch)]
    (run-ok (dispatch-file-write! dispatch :handle-insert-form-failed
                                  {:path          file
                                   :content       new-content
                                   :scope         pid
                                   :kg-tx-id      (get-in bundle [:kg-plan :kg.tx/id])
                                   :requester     :carto-insert-form
                                   :expected-hash pre-hash})
            (fn [_]
              (tx-plan/emit-verified! bundle :insert-form)
              (text-result (merge base (:summaries bundle)
                                  (landed! "insert-form" file pid)))))
    (if-let [refusal (guarded-spit! file pre-hash new-content)]
      (error-result refusal)
      (text-result (merge base {:mode :fallback} (:summaries bundle))))))

(defn- land-insert
  "Boundary of insert-form's Clojure tier: plan the KG bundle for the
   planned insertion `ins`, then answer the preview, or write through
   :file/write (the `guarded-spit!` fallback without an event core) only
   while the file still hashes as the `source` the insertion was planned on."
  [{:keys [file new-body scope preview?]} source ins {:keys [after before]}]
  (let [pid         (config/resolve-scope-or-pwd scope)
        new-content (:new-content ins)
        bundle      (tx-plan/bundle
                     :kg.tx/insert-form
                     {:file file :new-body new-body :after after
                      :before before :scope pid}
                     {:mode :single-file
                      :name (tx-plan/form-name-from-body new-body)
                      :ns   (tx-plan/ns-from-source new-content)})
        base        {:ok true :file file :insert-line (:insert-line ins)
                     :new-form-str (:new-form-str ins)
                     :mode :single-file :command "insert-form"}]
    (tx-plan/emit-planned! bundle)
    (if preview?
      (text-result (merge base {:preview? true :new-content new-content}
                          (:summaries bundle)))
      (write-insert! {:file file :pid pid :pre-hash (fg/content-hash source)
                      :new-content new-content :bundle bundle :base base}))))

(defn handle-insert-form
  "Insert a new top-level form, resolving its anchor ONCE with hive-shape.

   Params: :file, :new-body, :after or :before (qualified name, not form text),
   or :qn/:anchor/:function with :position before|after; :preview? and :scope.
   No anchor means EOF only when neither :position nor :target-line was given.
   Contradictory direction keys, missing/ambiguous anchors and unreadable source
   are refusals, never implicit EOF insertion. Any dry-run spelling previews.
   The accepted form's lines select the insertion; file writes go through the
   :file/write event for KG invalidation (or guarded fallback).

   The source is validated BEFORE the anchor is resolved
   (`form-insert/plan`): an unparseable file answers \"Source does not parse;
   refusing to insert\", never \"anchor not found\".

   The addressing params are promoted by `form-insert/insert-request`:
   several anchor keys naming DIFFERENT forms ({:after X :qn Y}) are refused
   as conflicting, never resolved by key precedence.

   Concurrent edits: the source is hashed before planning. The :file/write
   event carries :expected-hash and rejects a changed file; when the event
   core is unavailable the fallback uses guarded-spit! with that same hash.
   A fallback write cannot refresh the KG, so its result reports fallback
   mode and the KG remains stale until the next scan. Foreign-tier files
   delegate to foreign-ops/insert-form after direction promotion, and all
   paths are bracketed by op-facts/with-operation-facts for provenance."
  [raw-params]
  (let [{:keys [file scope preview?] :as params} (dry-run-as-preview raw-params)]
    (op-facts/with-operation-facts
     {:command "insert-form"
      :scope (config/resolve-scope-or-pwd scope)
      :preview? preview?
      :file file}
     (fn []
       (run-ok (form-insert/insert-request params)
               (fn [request]
                 (or (foreign-ops/insert-form (form-insert/directed-params params request))
                     (run-ok (insert-plan params request)
                             (fn [{:keys [source ins]}]
                               (land-insert params source ins
                                            (insert-anchors request)))))))))))


(defn- locked-delete
  "Delete `qn` from `file` under the file's carto lock (`locked-file-op`), only
   when the form that goes is the one defining it (`name-guard/by-name!`),
   answered with :command \"delete-form\" plus :mode when `mode` is non-nil."
  [file {:keys [qn preview? target-line]} mode]
  (answer (locked-file-op
           file
           #(name-guard/by-name! "delete-form" file-ops/delete-form-file
                                 {:file file :qn qn :preview? preview? :target-line target-line}))
          #(cond-> (assoc % :command "delete-form")
             mode (assoc :mode mode))))

(defn- delete-guard
  "Promote: Result of the indexed delete's target refusals for `qn` in
   `file`, in order: the worktree write refusal, then (no `target-line`) the
   ambiguous-form guard. (r/ok nil) when neither refuses."
  [pid qn file target-line]
  (if-let [e (config/worktree-write-refusal pid file "delete-form")]
    (refused e)
    (if (some? target-line)
      (r/ok nil)
      (promote-map (file-ops/ambiguous-form-guard
                    {:file file :qn qn :op "delete-form"})))))

(defn- delete-splice
  "The preview delete of `qn` in `file`: the coordinate-validated candidate at
   `target-line`, else the structural delete by FULL qn (any ::dispatch kept).
   -> {:new-content :deleted-source :deleted-lines :type :name} or {:error msg}."
  [qn file target-line]
  (if (some? target-line)
    (file-ops/delete-form-file
     {:file file :qn qn :target-line target-line :preview? true})
    (structural/delete-form {:file file :name qn})))

(defn- indexed-delete-plan!
  "Result {:pre-hash :del} of the indexed delete of `qn` in `file`, or the first
   refusal (`delete-guard`, the splice's own :error, then a splice that does not
   take out just the form defining `qn`, `name-guard/removal-refusal`). Holds
   the file's pre-image before splicing."
  [pid qn file target-line]
  (let [guard    (delete-guard pid qn file target-line)
        pre-hash (fg/file-hash (op-facts/hold-pre-image! file))
        del      (delete-splice qn file target-line)
        asked    {:op "delete-form" :file file :qn qn}]
    (r/let-ok [_ guard
               _ (promote-map (cond-> del
                                (:error del)
                                (assoc :error (name-guard/not-found-refusal
                                               (assoc asked :error (:error del))))))
               _ (promote-map (when-let [refusal (name-guard/removal-refusal
                                                  (assoc asked
                                                         :deleted (:deleted-source del)
                                                         :new-content (:new-content del)
                                                         :by-line? (some? target-line)))]
                                {:error refusal}))]
      (r/ok {:pre-hash pre-hash :del del}))))

(defn- delete-answer
  "Pure: the delete-form response map for `del` (a `delete-splice` result)."
  [qn file del mode]
  {:command        "delete-form"
   :ok             true
   :qn             qn
   :file           file
   :deleted-source (:deleted-source del)
   :deleted-lines  (:deleted-lines del)
   :type           (:type del)
   :name           (:name del)
   :mode           mode})

(defn- delete-write-event
  "Pure: the :file/write event of an indexed delete, carrying the exact
   deleted coordinate under :deleted-forms."
  [{:keys [qn pid file target-line pre-hash]} del]
  {:path          file
   :content       (:new-content del)
   :fn-name       qn
   :scope         pid
   :requester     :carto-delete-form
   :expected-hash pre-hash
   :deleted-forms [{:qn            qn
                    :target-line   target-line
                    :deleted-lines (:deleted-lines del)}]})

(defn- land-delete!
  "Boundary of an indexed delete: write `del` through :file/write and answer
   the landed delete, or the refusal."
  [{:keys [qn pid file] :as target} del]
  (with-dispatch
    (fn [dispatch]
      (run-ok (dispatch-file-write! dispatch :handle-delete-form-failed
                                    (delete-write-event target del))
              (fn [_]
                (text-result (merge (delete-answer qn file del :indexed)
                                    (landed! "delete-form" file pid))))))))

(defn- indexed-delete
  "delete-form of `qn` at the KG-resolved `file`: preview, or the guarded
   :file/write."
  [{:keys [qn preview? target-line]} pid file]
  (run-ok (indexed-delete-plan! pid qn file target-line)
          (fn [{:keys [pre-hash del]}]
            (if preview?
              (text-result (assoc (delete-answer qn file del :indexed)
                                  :preview? true
                                  :new-content (:new-content del)))
              (land-delete! {:qn qn :pid pid :file file
                             :target-line target-line :pre-hash pre-hash}
                            del)))))

(defn- unresolved-delete-message
  "Pure: the refusal text for a `qn` neither the KG nor ns→file resolved,
   naming the resolver's typed miss and hint from `diag`."
  [qn diag]
  (str "Could not resolve qn: " qn
       (when-let [miss (:resolved/miss diag)]
         (str " — " (name miss)))
       (when-let [hint (get-in diag [:resolved/data :hint])]
         (str " (" hint ")"))
       " — run `carto scan` to index the project,"
       " or pass :file for single-file mode (KG-free)."))

(defn- fallback-delete
  "delete-form of `qn` through ns→file resolution when the KG has no row."
  [{:keys [qn] :as params} pid diag]
  (if-let [fallback (file-ops/fallback-resolve qn pid)]
    (if-let [refusal (config/worktree-write-refusal pid (:file fallback) "delete-form")]
      (error-result refusal)
      (locked-delete (:file fallback) params :fallback))
    (error-result (unresolved-delete-message qn diag))))

(defn handle-semantic-delete-form
  "Delete a top-level form from a file. Surgical removal via rewrite-clj.

   Single-file mode: when :file param is provided, bypasses project-root
   and KG entirely — parses one Clojure-syntax file (.clj / .cljc / .cljs
   / .cljel) directly. KG edge cleanup is skipped (no index to prune).

   KG-backed mode: when :scope is provided and the KG has an entry for
   :qn, resolves file→line from the KG, performs the structural delete,
   and dispatches :file/write so the carto-propagate interceptor fires.
   The stale-snippet event carries the exact deleted coordinate so it can
   retract the matching vector entry and its KG edges without touching a
   same-named sibling.

   Concurrent edits: the KG-backed write carries the pre-delete hash as
   :expected-hash and is refused when the file changed since; the
   single-file and fallback deletes run under the file's carto lock
   (`locked-file-op`).

   Preview mode: when :preview? is truthy, returns the new content and
   deleted-source without touching disk.

   Params: {:qn str, :scope str, :file str, :preview? bool, :target-line int?}

   Returns {:ok bool :qn :file :deleted-source :deleted-lines [s e]
            :type :name :mode :preview? :new-content?}"
  [{:keys [qn function scope file] :as params}]
  (let [qn     (or qn function)
        params (assoc params :qn qn)]
    (cond
      (str/blank? qn)
      (error-result "Provide 'qn' — a qualified name like ns/fn-name")

      (not (str/blank? file))
      (locked-delete file params nil)

      :else
      (let [pid  (config/resolve-scope-or-pwd scope)
            diag (carto-interceptors/resolve-form-location* qn pid)]
        (if-let [resolved (:resolved/loc diag)]
          (indexed-delete params pid (:file resolved))
          (fallback-delete params pid diag))))))

(defn- handle-address-delete
  "delete-form of the structural address `requested` in :file."
  [{:keys [file preview?] :as params} requested]
  (run-ok (r/let-ok [{:keys [source]} (promote-map (load-address-target file requested))
                     splice (promote-map (form-address/delete-address file source requested))]
            (r/ok {:source source :splice splice}))
          (fn [{:keys [splice] :as plan}]
            (land-address-splice!
             params :carto-delete-form-address
             (assoc (address-result-base "delete-form" file requested splice)
                    :preview? (boolean preview?)
                    :deleted-source (:body-str splice)
                    :deleted-lines (address-splice-lines splice))
             plan))))

(defn handle-delete-form
  "Delete a form: a structural address (@path~fingerprint in :qn, with :file)
   is deleted by address; otherwise the semantic qn path resolves it.

   A qn whose file a FOREIGN language tier owns is deleted by that tier.
   `foreign-ops/delete-form` answers nil for every Clojure qn, so that path
   is unchanged.

   Every branch is bracketed by the attributed `:carto/operation-*` facts the
   apply-patch! path emits, so a delete that never reaches a patch transaction
   is still attributable to the agent that asked for it. The completed fact
   carries the diff: the delete path holds the target's pre-image where it
   hashes the file before splicing (`op-facts/hold-pre-image!`).

   Any `dry-run-keys` spelling is read as `:preview? true`."
  [params]
  (let [params (dry-run-as-preview params)]
    (op-facts/with-operation-facts
     {:command  "delete-form"
      :scope    (config/resolve-scope-or-pwd (:scope params))
      :preview? (:preview? params)
      :file     (:file params)}
     (fn []
       (if-let [requested (address-request params)]
         (handle-address-delete params requested)
         (or (foreign-ops/delete-form params)
             (handle-semantic-delete-form params)))))))

(def ^:dynamic *create-file-apply*
  "Patch application port for create-file."
  (fn [patch opts] (patch-apply/apply-patch! patch opts)))

(def ^:dynamic *create-file-index*
  "Immediate single-file indexing port for create-file."
  (fn [event] (propagation/index-file-now! event)))

(defn- create-file-request
  "Promote create-file's params: Result {:path requested-path :content} where
   :path wins over its :file alias, or the missing-path / empty-content refusal."
  [{:keys [path file content]}]
  (let [requested-path (if (str/blank? path) file path)]
    (cond
      (str/blank? requested-path)
      (refused (str "Provide 'path' (or its alias 'file') — "
                    "absolute path to the new file"))

      (str/blank? content)
      (refused "Provide 'content' — full file body (must be non-empty)")

      :else
      (r/ok {:path requested-path :content content}))))

(defn- scoped-create-path
  "Result of the path `requested-path` names under scope `pid`'s canonical root
   (`root-result`, a Result of a File). A rootless scope keeps an ABSOLUTE path
   as named; a relative one needs the root. Any refusal is reported as
   \"Cannot create file in scope ...\"."
  [pid root-result requested-path]
  (let [path-result (cond
                      (r/ok? root-result)
                      (patch-scope/normalize-file-under-root (:ok root-result)
                                                             requested-path)

                      (.isAbsolute (io/file requested-path))
                      (r/ok requested-path)

                      :else root-result)]
    (if-let [failure (:error path-result)]
      (refused (str "Cannot create file in scope " pid ": "
                    (or (:hint path-result) failure)))
      path-result)))

(defn- absent-create-target
  "Promote create-file's target: Result of `requested-path` resolved under
   scope `pid` (`scoped-create-path`), refused when the file already exists
   and the call is not a preview."
  [pid requested-path preview?]
  (r/let-ok [path (scoped-create-path pid (patch-scope/scope->canonical-root pid)
                                      requested-path)]
    (if (and (not preview?) (.exists (io/file path)))
      (refused (str "File already exists: " path
                    ". Use 'write-form' / 'insert-form' / 'ns-edit' to mutate."))
      (r/ok path))))

(defn- create-file-answer
  "Pure: create-file's response from the patch `result`, the immediate
   `index-result` (nil when not indexed) and `base`. A failed index on a
   created file answers :file-created? with the index :error."
  [base result index-result preview?]
  (let [ok?       (contains? result :ok)
        index-ok? (or (not ok?) preview? (:ok? index-result))
        base      (assoc base :ok? (and ok? index-ok?))]
    (if ok?
      (cond-> (merge base (:ok result))
        index-result
        (assoc :index index-result)

        (and index-result (not index-ok?))
        (assoc :file-created? true
               :error (str "File was created, but immediate single-file "
                           "indexing failed; qn operations are not yet "
                           "guaranteed to resolve. " (:error index-result))))
      (merge base (dissoc result :ok)))))

(defn- malformed-create-answer
  "Pure: create-file's refusal for content the canonical reader rejects
   (`diag` from `patch-apply/create-file-diagnostic`). Nothing was written
   and nothing indexed, preview or not."
  [path pid preview? diag]
  (text-result {:command       "create-file"
                :path          path
                :scope         pid
                :preview?      (boolean preview?)
                :ok?           false
                :verified?     false
                :file-created? false
                :diagnostic    diag
                :error         (str "Content does not read as Clojure at "
                                    (:location diag) ": " (:message diag)
                                    " — nothing was written.")}))

(defn- create-file!
  "Boundary: apply :patch/create-file for `content` at `path` through
   `*create-file-apply*`, then (applied, not preview) index it through
   `*create-file-index*`, answering `create-file-answer`."
  [pid path content preview?]
  (let [patch  (patch/carto-patch :patch/create-file {:file path :ns-form content})
        result (*create-file-apply* patch (cond-> {:scope pid}
                                            preview? (assoc :preview? true)))
        index-result (when (and (contains? result :ok) (not preview?))
                       (*create-file-index* {:file path :scope pid}))]
    (text-result
     (create-file-answer {:command  "create-file"
                          :path     path
                          :scope    pid
                          :preview? (boolean preview?)}
                         result index-result preview?))))

(defn handle-create-file
  "Create a new file with the given content via :patch/create-file.

   Routes through patch_apply so carto-propagate KG enrichment, kondo lint
   and snapshot-based rollback all fire on the new file.

   On real (non-preview) success, synchronously performs a single-file index
   before returning, so the next qn operation can resolve the new forms
   without a scan.

   Refuses to clobber existing files — to mutate an existing file use
   `write-form`, `insert-form`, `delete-form`, or `ns-edit`.

   The target is addressed by :path OR :file — either one alone suffices;
   :path wins when both are supplied.

   Params: {:path str (absolute path to new file)
            :file str (alias for :path — used when :path is absent/blank)
            :content str (full file body — must be non-empty)
            :scope str (project-id, default 'hive-mcp')
            :preview? bool (dry-run, returns patch summary without disk write)}

   Returns {:command 'create-file' :ok? bool :path :scope :preview?
            ...patch result}"
  [{:keys [scope preview?] :as params}]
  (run-ok (r/let-ok [{:keys [path content]} (create-file-request params)
                     :let [pid (config/resolve-scope-or-pwd scope)]
                     path (absent-create-target pid path preview?)]
            (r/ok {:pid pid :path path :content content}))
          (fn [{:keys [pid path content]}]
            (if-let [diag (patch-apply/create-file-diagnostic path content)]
              (malformed-create-answer path pid preview? diag)
              (create-file! pid path content preview?)))))

(defn delete-reindex-projection
  "Pure: the `:reindex` block delete-file answers, from the polyglot `leg`.

   The verdict comes from `foreign-ops/reindex-answer`, the one projection
   every other foreign write verb uses: `:reindexed?` is true only when the
   leg indexed AND its report did not fail, and a failed reindex names why
   under `:reindex-error`. Reading `(:indexed? leg)` alone ignored a report
   whose :status was not :ok. The flat keys
   this block always carried stay where callers read them."
  [leg]
  (let [{:keys [reindexed? reindex-error]} (foreign-ops/reindex-answer leg)]
    (cond-> (merge {:reindexed? reindexed?}
                   (when (map? leg) (select-keys leg [:strategy :reason]))
                   (when (map? (:report leg))
                     (select-keys (:report leg)
                                  [:provider :status :files :forms :entries
                                   :edges-committed])))
      reindex-error (assoc :reindex-error reindex-error))))

(defn- delete-file-path
  "FILE made absolute against PROJECT-DIR when it is relative."
  [file project-dir]
  (if (.isAbsolute (io/file file))
    file
    (.getAbsolutePath (io/file project-dir file))))

(defn- delete-file-request
  "The delete-file! request; a preview in any spelling makes it a dry run."
  [{:keys [i-mean-it keep-on-disk] :as params} abs project-id]
  {:file abs :scope project-id
   :i-mean-it (and i-mean-it (not (preview-requested? params)))
   :keep-on-disk keep-on-disk})

(defn- foreign-path?
  "True when a foreign language tier claims ABS."
  [abs]
  (boolean (and (lang-tier/any-tier?)
                (lang-tier/tier-for-path abs))))

(defn- delete-file-reindex!
  "Re-index the foreign tier of PROJECT-ID after a delete; a failure answers
   {:reindexed? false}."
  [project-id]
  (r/rescue-log "carto/delete-file foreign reindex"
                {:reindexed? false}
    (delete-reindex-projection
     (foreign-ops/polyglot-reindex! project-id))))

(defn- delete-file-answer
  [result foreign? reindex]
  (cond-> (assoc result :command "delete-file")
    foreign? (assoc :foreign? true)
    reindex  (assoc :reindex reindex)))

(defn handle-delete-file
  "Whole-FILE delete: remove a source file from disk (git-aware — `git rm -f`
   when tracked, else fs delete) AND reap its carto snippet entries + KG form
   nodes/edges, so a deleted symbol stops resolving (no tombstones).

   Destructive → guarded: default is a dry-run preview (counts what would be
   reaped + the deletion method). Pass :i-mean-it true to apply.

   For a file a foreign language tier claims, an APPLIED delete is followed by
   the same foreign re-index every other foreign write verb runs, and the
   result carries it under `:reindex`. Reaping the file's own rows is not
   enough there: a Go package spans files, so removing one can change what the
   REMAINING declarations of that package bind to and which interfaces they
   satisfy. A dry run re-indexes nothing.

   `scope` accepts a project-id or an absolute path; both resolve through
   `resolve-scan-scope` to the canonical project-id the index is keyed by.

   Params: {:file str (absolute path, required) :scope str :i-mean-it bool
            :keep-on-disk bool (reap index only — file already removed)}

   Returns {:command 'delete-file' :dry-run? :file :scope :method :entries
            :store :kg :disk :reindex?}."
  [{:keys [file scope] :as params}]
  (if (str/blank? file)
    (error-result "Provide 'file' — an absolute path to the source file to delete")
    (let [{:keys [project-id project-dir]} (config/resolve-scan-scope scope)
          abs (delete-file-path file project-dir)
          result (delete-file/delete-file! (delete-file-request params abs project-id))
          foreign? (foreign-path? abs)
          reindex (when (and foreign? (not (:dry-run? result)))
                    (delete-file-reindex! project-id))]
      (text-result (delete-file-answer result foreign? reindex)))))

(defn handle-emit-types
  "Emit registered malli m/=> schemas as a clj-kondo :type-mismatch imports
   config under a project's .clj-kondo/, project-scoped and idempotent.

   Registry-sourced: an ns contributes only once it is loaded in this JVM.

   Params: {:scope str (project-id or dir) :directory str :nses [str]}
   Returns {:command 'verify-emit-types' :ok? bool
            :status :written|:unchanged|:noop :path :ns-count :fn-count :scope}."
  [{:keys [scope directory nses]}]
  (let [pid  (config/resolve-scope-or-pwd (or scope directory))
        root (config/scope->project-dir pid)]
    (if (str/blank? root)
      (error-result "Provide ':scope' — a project-id or dir with a .hive-project.edn")
      (text-result (-> (contracts/emit-types! root :nses nses)
                       (assoc :command "verify-emit-types" :ok? true :scope pid))))))

(defn coerce-mode
  "Coerce :mode to a keyword. Accepts kw or string; defaults to :auto."
  [v]
  (cond
    (keyword? v) v
    (string? v)  (keyword (str/replace v #"^:" ""))
    :else        :auto))
