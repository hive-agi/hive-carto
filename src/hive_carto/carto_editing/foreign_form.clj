;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.foreign-form
  "Collect → Promote → Pipeline for a declaration a FOREIGN language tier owns.

   Collect  `locate`                    a qn, the index, and who owns the file
   Promote  `body-text` `extent`        what the caller meant, where it goes
   Pipeline `plan`                      the stages, short-circuiting on refusal
   Boundary `handlers.foreign-ops`      the only frame that writes

   Nothing here touches the filesystem and nothing here names a language: the
   tier arrives as a value satisfying `lang.ports`, so a second language adds
   no code to this namespace.

   Rationale: an earlier design decision, 20260901225021-723e557e."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [hive-carto.artisan.carto.read.resolve :as cread]
            [hive-carto.cartography.lang.ports :as ports]
            [hive-carto.cartography.lang.schema :as ls]
            [hive-carto.cartography.lang.tier :as tier]
            [malli.core :as m]
            [hive-carto.cartography.lang.bare-name :as bare-name]))

;; =============================================================================
;; Collect
;; =============================================================================

(defn locate
  "Resolve `qn` to a ForeignTarget when a foreign tier owns its file; nil
   otherwise.

   nil is the fall-through signal. A Clojure qn, an unindexed qn and a qn
   whose language has no tier all answer nil, and the caller keeps whatever
   behaviour it had.

   `gate?` runs FIRST and is the reason a Clojure-only classpath pays nothing
   here: with no tier reachable at all there is no point resolving a qn whose
   answer would be discarded, and a qn resolution is an index query."
  ([qn scope] (locate qn scope {}))
  ([qn scope {:keys [resolve-fn sources gate?]
              :or   {resolve-fn cread/resolve-qn
                     sources    tier/default-sources
                     gate?      tier/any-tier?}}]
   (when (gate?)
     (when-let [loc (:location (try (resolve-fn qn scope) (catch Throwable _ nil)))]
       (when-let [t (tier/tier-for-path (:file loc) sources)]
         (cond-> {:qn qn :file (:file loc) :line (:line loc) :tier t}
           (integer? (:end-line loc)) (assoc :end-line (:end-line loc))))))))

(m/=> locate
      [:function
       [:=> [:cat :string [:maybe :string]] [:maybe ls/ForeignTarget]]
       [:=> [:cat :string [:maybe :string] [:map
                                            [:resolve-fn {:optional true} ifn?]
                                            [:sources {:optional true} [:sequential :some]]
                                            [:gate? {:optional true} ifn?]]]
        [:maybe ls/ForeignTarget]]])

;; =============================================================================
;; Promote
;; =============================================================================

(defn body-text
  "The source text `new-body` denotes: a RenderedBody, or a Failure.

   A `new-body` that reads as EDN AND the tier's own validator accepts is form
   data, and is RENDERED — that is what makes a declaration generated rather
   than typed. Anything else is source text, spliced verbatim.

   Asking the TIER rather than sniffing the first character is what keeps
   source text that opens with a brace from being mistaken for a node."
  [tier new-body]
  (let [v (try (edn/read-string new-body) (catch Throwable _ ::source-text))]
    (if-not (and (satisfies? ports/ILangRender tier) (ports/form-data? tier v))
      {:text new-body :rendered? false}
      (let [out (ports/render-node tier v)]
        (if (ls/failure? out)
          out
          {:text out :rendered? true})))))

(m/=> body-text [:=> [:cat :some :string] [:or ls/RenderedBody ls/Failure]])

(defn- extent-opts
  [end-line]
  (cond-> {} (integer? end-line) (assoc :end-line end-line)))

(defn extent
  "The declaration's inclusive extent, plus the authority that answered.

   An `end-line` the INDEX recorded is handed to the tier as authoritative;
   the tier's own scan stays the fallback for an entry indexed before extents
   were projected. `:extent-source` says which answered, so a caller never has
   to guess which of the two it is looking at."
  [tier source line end-line]
  (let [out (ports/declaration-extent tier source line (extent-opts end-line))]
    (if (ls/failure? out)
      out
      (assoc out :extent-source
             (if (and (integer? end-line) (= end-line (:end-line out)))
               :index
               :scan)))))

(m/=> extent
      [:=> [:cat :some :string pos-int? [:maybe pos-int?]]
       [:or ls/ResolvedExtent ls/Failure]])

(defn parse-text
  "The ONE declaration `text` denotes, as this tier's form data.

   nil when the tier does not parse at all, which is a capability fact and not
   a failure. A tier that parses but answers no declaration — a comment, a
   fragment it does not model — is a refusal, because it was asked and could
   not say."
  [tier text]
  (when (satisfies? ports/ILangParse tier)
    (let [out (ports/parse-source tier text)]
      (cond
        (ls/failure? out) out
        (seq (:decls out)) (first (:decls out))
        :else {:error "the tier parsed no declaration out of this text"
               :reason :no-declaration}))))

(defn read-declaration
  "The declaration's own source text, cut at the resolved extent, plus the
   form data the tier can recover from it.

   `:form-data` is present only when the tier PARSES and the parse actually
   answered a declaration. It is never an error: a tier that cannot parse, or
   a declaration it cannot promote, still yields the text, which is what every
   caller before the parse tier existed already relied on. `:parse-error` says
   why the richer answer is missing rather than leaving the caller to guess."
  [tier source line end-line]
  (let [e (extent tier source line end-line)]
    (if (ls/failure? e)
      e
      (let [lines (vec (str/split-lines source))
            text (str/join "\n" (subvec lines
                                        (dec (:start-line e))
                                        (min (count lines) (:end-line e))))
            base {:ok true
                  :text text
                  :start-line (:start-line e)
                  :end-line (:end-line e)
                  :extent-source (:extent-source e)}
            parsed (parse-text tier text)]
        (cond
          (nil? parsed) base
          (ls/failure? parsed) (assoc base :parse-error (:reason parsed))
          :else (assoc base :form-data parsed))))))

(m/=> read-declaration
      [:=> [:cat :some :string pos-int? [:maybe pos-int?]]
       [:or ls/ReadDeclaration ls/Failure]])

;; =============================================================================
;; Pipeline
;; =============================================================================

(defn- not-a-declaration
  "Promote: the refusal of a line that addresses no declaration; `starts` is
   the line to target instead, when one is known."
  ([error] {:error error :reason :not-a-declaration})
  ([error starts] (assoc (not-a-declaration error) :starts-line starts)))

(defn- stated-line
  "Promote: the line `k` states in form data, 1 when it states none."
  [form-data k]
  (let [l (get form-data k)] (if (pos-int? l) l 1)))

(defn- head-end
  "Promote: the last line of a read declaration's head, in the file's lines.

   The head runs from the extent's start through the line the tier STATES the
   declaration or its name is on (`:line`, `:name-line`, relative to the text
   it parsed). A tier that states neither has a head of one line, because
   nothing tells a name line below a doc comment or a mark from a body line."
  [{:keys [start-line form-data]}]
  (+ start-line (dec (max (or (bare-name/decl-line form-data) 1)
                          (stated-line form-data :name-line)))))

(defn- above-declaration
  "Promote: the refusal of a comment or blank run above a declaration."
  [line starts r]
  (not-a-declaration
   (str "line " line " does not start a declaration: `" (get-in r [:form-data :name])
        "` starts on line " starts ", and lines " line "-" (dec starts)
        " are not part of it. Target line " starts
        ", or edit the lines above with raw-splice")
   starts))

(defn- outside-head
  "Promote: the refusal of a line the tier resolved to a declaration whose
   head it is not in, a body line above all."
  [line {:keys [start-line end-line form-data]}]
  (not-a-declaration
   (str "line " line " does not start a declaration: `" (:name form-data)
        "` is lines " start-line "-" end-line ". Target line " start-line
        " to edit all of it, or edit line " line " with find-replace")
   start-line))

(defn- unparsed-line
  "Promote: the refusal of a line whose extent the tier parsed no declaration
   out of."
  [line text {:keys [parse-error]}]
  (not-a-declaration
   (str "line " line " does not start a declaration ("
        (if (keyword? parse-error) (name parse-error) parse-error)
        "): " (str/trim text))))

(defn- judge-start
  "Promote: the ReadDeclaration `r` found at `line`, or why `line` does not
   address it.

   The extent may begin ABOVE `line` (a doc comment, a mark, or the
   declaration containing it); then `line` must lie in the head. It may begin
   ON `line` while the parsed declaration begins further down; then `line` is
   a comment or blank run above it."
  [line text {:keys [start-line form-data] :as r}]
  (let [offset (dec (stated-line form-data :line))]
    (cond
      (ls/failure? r)                         r
      (nil? form-data)                        (unparsed-line line text r)
      (and (= start-line line) (pos? offset)) (above-declaration line (+ line offset) r)
      (<= start-line line (head-end r))       r
      :else                                   (outside-head line r))))

(defn declaration-start
  "Pipeline: proof that `line` of `source` addresses a declaration this tier
   owns: the ReadDeclaration found there, or a Failure.

   A positional address carries no name, so nothing but the tier can say the
   line is a declaration and not a package clause, a blank line or a body
   line. The line must be non-blank, the tier must parse the text its own
   extent cuts there, and the line must lie in that declaration's head
   (`judge-start`). A tier that cannot parse cannot prove it, and is refused
   rather than trusted."
  [tier source line]
  (let [text (get (vec (str/split-lines source)) (dec line))]
    (cond
      (or (nil? text) (str/blank? text))
      (not-a-declaration (str "line " line " is blank or past the end of the file, so it starts no declaration"))

      (not (satisfies? ports/ILangParse tier))
      {:error  "this tier cannot parse, so a line cannot be proven to start a declaration; address it by qn"
       :reason :unverifiable-position}

      :else
      (judge-start line text (read-declaration tier source line nil)))))

(defn- stage-body
  [{:keys [tier op new-body] :as ctx}]
  (if (= :delete op)
    ;; A delete carries no body: the tier removes the declaration at the
    ;; extent, and there is nothing to render or splice.
    (assoc ctx :body {:text "" :rendered? false})
    (let [b (body-text tier new-body)]
      (if (ls/failure? b) b (assoc ctx :body b)))))

(defn- stage-extent
  [{:keys [tier source line end-line] :as ctx}]
  (let [e (extent tier source line end-line)]
    (if (ls/failure? e) e (assoc ctx :extent e))))

(defn- stage-edit
  [{:keys [tier op source line end-line body path] :as ctx}]
  (let [out (ports/edit-declaration tier op source line (:text body)
                                    (cond-> (extent-opts end-line)
                                      ;; The file being edited: a tier that
                                      ;; resolves project config (rustfmt's
                                      ;; edition from Cargo.toml) needs it to
                                      ;; render the edit, not only to judge it.
                                      path (assoc :path path)))]
    (if (ls/failure? out) out (assoc ctx :edit out))))

(defn- stage-gate
  "The tier's own postcondition, run on the OUTPUT, told the pre-edit INPUT.

   Not optional where a tier declares one: a tier's addressing is exact only
   while its precondition holds, so an edit that would break the next edit is
   refused here rather than written. A refusal that blames the input carries
   `:input-not-formatted? true`. A tier that declares no verifier reports
   `:skip`, and the plan says `:verified? false` instead of claiming a gate
   that never ran."
  [{:keys [tier edit source path] :as ctx}]
  (let [g (ports/verify-source* tier (:source edit)
                                (cond-> {:input source}
                                  ;; The file being edited: a tier whose gate
                                  ;; depends on project config (rustfmt's
                                  ;; edition from Cargo.toml) resolves it from
                                  ;; here, not from a snippet default.
                                  path (assoc :path path)))]
    (if (ls/failure? g)
      (cond-> (assoc g :rejected-content (:source edit))
        (ports/input-not-formatted? g) (assoc :input-not-formatted? true))
      (assoc ctx :gate g))))

(def ^:private edit-stages
  "The pipeline, in order. Each stage takes the context and answers an
   enriched context or a Failure."
  [stage-body stage-extent stage-edit stage-gate])

(defn run-stages
  "Pipeline: `ctx` through `stages` in order. A stage answers an enriched
   context or a Failure; the first Failure is the answer."
  [ctx stages]
  (reduce (fn [acc stage]
            (let [out (stage acc)]
              (if (ls/failure? out) (reduced out) out)))
          ctx
          stages))

(defn- project
  [{:keys [body extent edit gate]}]
  (cond-> {:ok true
           :new-content (:source edit)
           :replaced-lines [(:start-line extent) (:end-line extent)]
           :extent-source (:extent-source extent)
           :rendered? (boolean (:rendered? body))
           :verified? (not (true? (:skip gate)))}
    (:deleted-text edit) (assoc :deleted-text (:deleted-text edit))))

(defn plan
  "A candidate edit for operation `op`: an EditPlan, or a Failure.

   Pure. The whole new file content is computed and gated, and nothing is
   written — the caller decides whether the plan ever lands.

   `opts` {:path file} names the file being edited; it is forwarded to the
   EDIT and to the tier's gate, so project-scoped config (a crate's rustfmt
   edition) is both honoured while rendering and measured for THAT file.
   Without it the edit and the gate both measure as for a snippet."
  ([tier op source line end-line new-body]
   (plan tier op source line end-line new-body nil))
  ([tier op source line end-line new-body {:keys [path]}]
   (let [out (run-stages (cond-> {:tier tier :op op :source source
                                  :line line :end-line end-line :new-body new-body}
                           path (assoc :path path))
                         edit-stages)]
     (if (ls/failure? out) out (project out)))))

(defn plan-insert-before
  "A candidate edit that puts a new declaration BEFORE the one at `line`: an
   EditPlan, or a Failure.

   No tier edit anchors before a declaration, so this is a :replace of the
   anchor's own extent (doc comment included) by the new declaration, one
   blank line, and the anchor's original text. The new body is rendered first
   when it is form data, and the tier's formatter gates the whole result like
   any other edit, so a splice the language would reformat is refused."
  ([tier source line end-line new-body]
   (plan-insert-before tier source line end-line new-body nil))
  ([tier source line end-line new-body opts]
   (let [anchor (read-declaration tier source line end-line)
         body   (when-not (ls/failure? anchor) (body-text tier new-body))]
     (cond
       (ls/failure? anchor) anchor
       (ls/failure? body)   body
       :else
       (let [out (plan tier :replace source (:start-line anchor) (:end-line anchor)
                       (str (str/trimr (:text body)) "\n\n" (:text anchor))
                       opts)]
         (if (ls/failure? out)
           out
           (assoc out :rendered? (boolean (:rendered? body)))))))))

(m/=> plan
      [:function
       [:=> [:cat :some ls/EditOp :string pos-int? [:maybe pos-int?] [:maybe :string]]
        [:or ls/EditPlan ls/Failure]]
       [:=> [:cat :some ls/EditOp :string pos-int? [:maybe pos-int?] [:maybe :string]
             [:maybe [:map [:path {:optional true} [:maybe :string]]]]]
        [:or ls/EditPlan ls/Failure]]])
