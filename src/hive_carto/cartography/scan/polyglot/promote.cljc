;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.promote
  "CPPB Promoters for the polyglot scan surface: provider rows -> carto entries
   and carto edge maps.

   Pure. Every provider-specific detail arrives as a row-spec (data); this
   namespace requires no provider and performs no IO. Tags come from
   `scan.tags/entry-tags` — the single carto tag vocabulary.

   Host-free `.cljc`: clojure.core + clojure.string + malli only, no interop
   and no reader conditional. It loads on the JVM, on ClojureScript and on
   ClojureWasm, which reads a `.cljc` under the `:clj` feature — so a
   conditional would not have shielded anything here anyway.

   Every fn below carries an `m/=>` contract at the foot of the file; the
   schemas in `polyglot.schema` are the single source those contracts and the
   synthesized property/mutation facets both read."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-carto.cartography.scan.polyglot.schema :as schema]
            [hive-carto.cartography.scan.tags :as tags]
            [hive-carto.cartography.scan.tier :as tier]))

(def path-sep-re #"[/\\]")

(def ext-re #"\.[^./\\]+$")

(def rel->carto-relation
  "LangEdge :rel -> carto KG :relation.

   Carto's relation vocabulary is three-valued, so several provider relations
   land on one carto relation. That is a WIDENING, not a loss: `:rel` travels
   on the LangEdge and is what a report names, while `:relation` is what the
   KG stores. Every dependency direction — a call, an import, a write, a raise,
   an HTTP hop — is `:depends-on`; structural nesting is `:contains`; a class
   or interface hierarchy is `:implements`.

   Total over `edge-relations`: an unlisted rel would fall through to the
   `:depends-on` default at the call site and be indistinguishable from a
   deliberate one, so every member is stated here."
  {:calls          :depends-on
   :imports        :depends-on
   :usage          :depends-on
   :writes         :depends-on
   :raises         :depends-on
   :throws         :depends-on
   :http-calls     :depends-on
   :listens-on     :depends-on
   :emits          :depends-on
   :handles        :depends-on
   :tests          :depends-on
   :configures     :depends-on
   :data-flows     :depends-on
   :defines        :contains
   :defines-method :contains
   :contains       :contains
   :inherits       :implements
   ;; :inherits and :implements both widen to :implements; the LangEdge `:rel`
   ;; keeps them distinct.
   :implements     :implements
   ;; A method overriding a same-named method of its base.
   :override       :implements
   ;; A decorator/annotation attached to its target.
   :decorates      :contains
   ;; A callable used as a value, resolved to one exact target.
   :call-reference :depends-on})

(def default-confidence
  "Confidence for a provider edge that carries none of its own. Pure data.

   The provider stamps a confidence on resolved CALLS and on nothing else, so
   every other relation needs a stated default rather than one blanket number.
   `:usage` is the outlier and the reason this table exists: it is an
   identifier-NAME match, not a resolved reference, so it will happily pair two
   unrelated definitions that share a member name. Recording it at the same
   0.8 as a resolved call would make the two indistinguishable downstream."
  {:usage 0.4})

(def fallback-confidence
  "Confidence for a relation with neither a provider value nor a `default-confidence`
   entry — the resolved relations, which the provider computes by resolution
   rather than by name."
  0.8)

(defn parse-int
  "Provider integers arrive as strings. -> long | nil. Pure and host-free:
   `parse-long` is clojure.core, so this reads the same on JVM, cljs and cljw."
  [v]
  (cond
    (integer? v) v
    (string? v)  (when (re-matches #"-?\d+" (str/trim v))
                   (parse-long (str/trim v)))
    :else nil))

(defn parse-num
  "Provider decimals arrive as strings. -> double | nil. Pure and host-free:
   `parse-double` is clojure.core, so this reads the same on JVM, cljs and cljw."
  [v]
  (cond
    (number? v) v
    (string? v) (when (re-matches #"-?\d+(\.\d+)?" (str/trim v))
                  (parse-double (str/trim v)))
    :else nil))

(defn truthy?
  "Provider booleans arrive as \"true\"/\"false\". Pure."
  [v]
  (cond
    (boolean? v) v
    (string? v)  (contains? #{"true" "1" "t" "yes"} (str/lower-case (str/trim v)))
    (number? v)  (not (zero? v))
    :else false))

(defn excluded-file?
  "True when `path`'s extension is one of `exts`, the set a row-spec hands to
   another provider. False for no set, a blank path or no extension: refusing
   to guess keeps an unclaimed file indexed. Pure, host-free."
  [exts path]
  (boolean
   (when (seq exts)
     (when-let [p (some-> path str not-empty)]
       (when-let [i (str/last-index-of p ".")]
         (and (pos? i)
              (contains? exts (str/lower-case (subs p (inc i))))))))))

(defn relativize
  "Strip a `root` prefix from `path`. Pure."
  [root path]
  (let [root' (cond
                (str/blank? (str root)) nil
                (str/ends-with? root "/") root
                :else (str root "/"))]
    (if (and root' (str/starts-with? path root'))
      (subs path (count root'))
      path)))

(defn absolutize
  "Resolve `path` against `root` — the inverse of `relativize`. Pure.
   nil when `root` is blank or `path` is blank; a path that already starts at
   the filesystem root is returned unchanged rather than joined twice."
  [root path]
  (let [root' (when-not (str/blank? (str root))
                (if (str/ends-with? root "/")
                  (subs root 0 (dec (count root)))
                  (str root)))]
    (when (and root' (string? path) (seq path))
      (if (str/starts-with? path "/")
        path
        (str root' "/" path)))))

(defn path->module
  "Relative source path -> carto module address, the `ns:` analogue.
   \"src/app/main.py\" -> \"src.app.main\". Pure."
  [rel-path]
  (let [no-ext (str/replace (str rel-path) ext-re "")
        segs   (remove str/blank? (str/split no-ext path-sep-re))]
    (str/join "." segs)))

(defn path->lang
  "Relative source path -> language keyword, derived from the extension itself
   so no extension->language table is duplicated here. \"app/main.py\" -> :py.
   Pure; :unknown when the path carries no extension."
  [rel-path]
  (if-let [m (re-find ext-re (str rel-path))]
    (keyword (str/lower-case (subs m 1)))
    :unknown))

(def fileless-kinds
  "Definition kinds the provider addresses WITHOUT a source file.

   A route and a channel are repo-global endpoints: the engine reports them
   with an empty `file_path` because they are the SURFACE of the system, not
   a line in one file. Carto addresses everything as `<module>/<name>`, so
   they need a module that is not a path — see `fileless-module`.

   They are worth the special case precisely because they are fileless: the
   service surface is the part of a foreign codebase carto can say least
   about from source structure alone."
  #{:route :channel})

(defn fileless-module
  "Reserved module address for a kind that has no file. Pure.
   `:route` -> \"__route__\". Reserved rather than derived from a path so it
   can never collide with a real module: `path->module` strips extensions and
   joins path segments with dots, and no filesystem path yields this shape."
  [kind]
  (str "__" (name kind) "__"))

(defn row->form
  "One provider node row -> LangForm. Pure.

   nil when the row carries no usable name, when its provider label is absent
   from `:label->kind` (File/Folder/Project/Branch rows are not definitions),
   when it has no file and its kind is not one of `fileless-kinds`, when its
   file belongs to the CLOJURE tier, or when its extension is one the spec's
   `:exclude-exts` hands to a native language tier.

   The Clojure-tier refusal is what stops a .cljs file being indexed TWICE. The
   engine speaks 158 languages and tree-sitter ships a Clojure grammar, so it
   analyzes ClojureScript happily — but its copy derives the namespace from the
   PATH (`ui.src.hive_store_ui.subs`, which no Clojure caller can resolve),
   flattens every form-type to `function`, reads `^:private` as part of the
   name, and reports those forms public. Refusing here rather than upstream
   means the guarantee holds whatever the engine was told. `:exclude-exts` is
   the same refusal generalised to any language a native tier owns.

   `:module` is the namespace half of the address, minted HERE and nowhere
   else: the provider's own module column when the spec names one and the row
   carries it, the file path otherwise — which is all a syntax engine can
   offer, and why the same package used to fragment into one namespace per
   file.

   `:file` is relative to `root`; `:abs-file` is the same file resolved against
   it, attached only for a row that names a real file under a non-blank root.

   `:signature`, `:return-type` and `:parent` are read through OPTIONAL
   row-spec keys and attached only when the provider supplied a non-blank
   value: the engine computes them for callable labels only, and a spec
   written before they existed omits the keys entirely.

   `:analysis` is the provider's complexity measurements, collected under ONE
   key rather than spread across the form: they are a bounded concept, they
   arrive together or not at all, and a caller asking whether a provider
   measures complexity should not have to probe ten fields. Absent entirely
   when the provider answered none of them, so a form from a provider that
   does not measure is unchanged rather than carrying an empty map."
  [{:keys [node analysis analysis-flags label->kind default-kind exclude-exts]} root row]
  (let [nm    (some-> (get row (:name node)) str str/trim)
        file  (some-> (get row (:file node)) str str/trim)
        label (some-> (get row (:label node)) str)
        kind  (get label->kind label default-kind)
        text  (fn [k]
                (when-let [col (get node k)]
                  (let [v (some-> (get row col) str str/trim)]
                    (when (seq v) v))))
        ;; A measurement of 0 is a RESULT, so presence is decided by the
        ;; column being non-blank, never by the value being truthy.
        measured (fn [cols k]
                   (when-let [col (get cols k)]
                     (let [v (some-> (get row col) str str/trim)]
                       (when (seq v) v))))
        nums  (into {} (keep (fn [[k _]]
                               (when-let [v (measured analysis k)]
                                 (when-let [n (parse-int v)] [k n]))))
                    analysis)
        flags (into {} (keep (fn [[k _]]
                               (when-let [v (measured analysis-flags k)]
                                 [k (truthy? v)])))
                    analysis-flags)
        stats (merge nums flags)]
    (when (and (seq nm)
               (some? kind)
               (not (tier/clojure-tier-file? file))
               (not (excluded-file? exclude-exts file))
               (or (seq file) (contains? fileless-kinds kind)))
      (let [loc (if (seq file) (relativize root file) (fileless-module kind))
            abs (when (seq file) (absolutize root file))
            mod (or (text :module) (path->module loc))
            doc (some-> (get row (:doc node)) str)]
        (cond-> {:name       nm
                 :qn         (str mod "/" nm)
                 :kind       kind
                 :module     mod
                 :file       loc
                 :line       (parse-int (get row (:line node)))
                 :private?   (not (truthy? (get row (:exported node))))
                 :test?      (truthy? (get row (:test node)))}
          abs                        (assoc :abs-file abs)
          (text :legacy-module)      (assoc :legacy-module (text :legacy-module))
          (get row (:qn node))       (assoc :provider-qn (str (get row (:qn node))))
          (parse-int (get row (:end-line node))) (assoc :end-line (parse-int (get row (:end-line node))))
          (seq doc)                  (assoc :docstring doc)
          (text :signature)          (assoc :signature (text :signature))
          (text :return-type)        (assoc :return-type (text :return-type))
          (text :parent)             (assoc :parent (text :parent))
          (seq stats)                (assoc :analysis stats))))))

(defn rows->outlines
  "Node rows -> [LangOutline], one per file, forms ordered by line then name.
   `lang-fn` maps a relative path to a language keyword. Pure.

   A file's `:module` is read off its forms, where `row->form` minted it,
   rather than derived here a second time: one mint site, so the outline's
   key and the forms' qns cannot disagree."
  [spec root lang-fn rows]
  (let [by-file (group-by :file (keep #(row->form spec root %) rows))]
    (->> by-file
         (map (fn [[file forms]]
                {:file   file
                 :module (or (some :module forms) (path->module file))
                 :lang   (lang-fn file)
                 :forms  (vec (sort-by (juxt #(or (:line %) 0) :name) forms))}))
         (sort-by :file)
         vec)))

(def notable-analysis
  "The floor at which a measurement is worth SAYING.

  Every function has a complexity and most have zero loops, so rendering the
  numbers unconditionally would add a line to all of them and tell a reader
  nothing. Embedded content is the search surface: a fact repeated on every
  entry discriminates between none of them, and 15k identical `loops 0` lines
  is noise paid for on every query.

  These are floors for ATTENTION, not correctness thresholds. A caller wanting
  exact numbers for one form asks the engine, which still holds them."
  {:complexity            20
   :cognitive             25
   :transitive-loop-depth 3
   :loop-depth            3
   :linear-scan-in-loop   1
   :alloc-in-loop         1
   :max-access-depth      5})

(def notable-flags
  "Boolean signals worth saying when true. `recursive` alone is not: plenty of
  correct code recurses. Recursion INSIDE a loop, and recursion with no
  guarded base case, are the ones that describe a hazard."
  [:recursion-in-loop :unguarded-recursion])

(defn analysis-line
  "The `hot-path:` line for `analysis`, or nil when nothing clears its floor.
  Pure."
  [analysis]
  (when (seq analysis)
    (let [nums  (for [[k floor] notable-analysis
                      :let [v (get analysis k)]
                      :when (and (number? v) (>= v floor))]
                  (str (name k) " " v))
          flags (for [k notable-flags :when (true? (get analysis k))]
                  (name k))
          parts (concat (sort nums) (sort flags))]
      (when (seq parts)
        (str "hot-path: " (str/join ", " parts))))))

(defn form->content
  "Compact, embeddable rendering of a LangForm. Pure.

   The signature line is what makes the entry discriminable: a name and a path
   describe thousands of forms alike, while `(fn (req: Request) -> Response)`
   is the text a semantic query actually matches on.

   The `hot-path:` line is the same argument applied to the provider's
   complexity measurements: it appears only when a measurement clears
   `notable-analysis`, so it discriminates the few forms worth looking at
   instead of decorating every one."
  [{:keys [kind qn file line end-line docstring signature return-type parent analysis]}]
  (let [loc  (cond-> (str file)
               (integer? line) (str ":" line)
               (and (integer? line) (integer? end-line) (> end-line line)) (str "-" end-line))
        head (str "(" (name kind) " " qn ")")
        sig  (cond-> (str signature)
               (and (seq signature) (seq return-type)) (str " -> " return-type))
        hot  (analysis-line analysis)]
    (cond-> (str head "\n  ;; " loc)
      (seq parent)    (str "\n  ;; in " parent)
      (seq sig)       (str "\n  " sig)
      (seq hot)       (str "\n  ;; " hot)
      (seq docstring) (str "\n  ;; " (subs docstring 0 (min 200 (count docstring)))))))

(defn form-file-tag
  "The path a LangForm's `file:` tag carries: `:abs-file` when the form has
   one, the scan-relative `:file` otherwise. Pure.

   THE SINGLE DEFINITION. `form->entry` mints the stored tag from it and
   `outlines->reap-spec` selects rows by it."
  [form]
  (or (:abs-file form) (:file form)))

(defn form->entry
  "EntryInput -> one carto snippet entry. Pure.

   The single place a polyglot form becomes a carto entry; tags come from
   `scan.tags/entry-tags`, never from a second tag vocabulary.

   The `file:` tag comes from `form-file-tag` and must be ABSOLUTE:
   `read.resolve/snippet->location` accepts nothing else. `:end-line` travels
   the way `:line` does."
  [{:keys [module lang form]}]
  {:type     "snippet"
   :content  (form->content form)
   :tags     (tags/entry-tags {:ns-name   module
                               :qualified (:qn form)
                               :form-type (name (:kind form))
                               :vis       (if (:private? form) "private" "public")
                               :lang      lang
                               :file      (form-file-tag form)
                               :line      (:line form)
                               :end-line  (:end-line form)})
   :duration "long"})

(defn outline->entries
  "LangOutline -> {carto-qn -> carto entry}. Pure.

   Two forms sharing one carto address collapse to the last one, matching
   `scan.collect/forms->entries`."
  [{:keys [module lang forms]}]
  (reduce
   (fn [acc form]
     (assoc acc (:qn form) (form->entry {:module module :lang lang :form form})))
   {}
   forms))

(defn outlines->entries
  "[LangOutline] -> {carto-qn -> carto entry}. Pure."
  [outlines]
  (reduce (fn [acc o] (merge acc (outline->entries o))) {} outlines))

(defn outlines->reap-spec
  "[LangOutline] -> {module {:qns #{qn…} :files #{file-tag…}}}, the keep-spec
   `reconcile.entries/retract-stale-by-ns!` sweeps a scanned scope against.
   Pure.

   Keyed by `:module`, the value `form->entry` minted the stored `ns:` tag
   from, and scoped by the files THIS scan outlined.

   A file whose module is no longer the path-derived one ALSO names that
   legacy module, with nothing to keep: every row still filed under the
   address the file used to have is swept, scoped to that file. Without this
   a change of address leaves the old rows in place for ever and the graph
   holds every declaration twice. The native Go tier also records its former
   package-relative module; both legacy sweeps remain file-scoped.

   Rationale: an earlier design decision."
  [outlines]
  (reduce
   (fn [acc {:keys [file module forms]}]
     (let [legacy-modules (disj (into #{(path->module file)} (keep :legacy-module forms)) module)
           acc (reduce (fn [a legacy]
                         (-> a
                             (update-in [legacy :qns] #(or % #{}))
                             (update-in [legacy :files] (fnil into #{}) (map form-file-tag forms))))
                       acc (if (seq forms) legacy-modules #{}))]
       (reduce (fn [a form]
                 (-> a
                     (update-in [module :qns] (fnil conj #{}) (:qn form))
                     (update-in [module :files] (fnil conj #{}) (form-file-tag form))))
               acc
               forms)))
   {}
   outlines))

(defn provider-qn->qn
  "Lookup from provider address to carto address, built from outlines. Pure."
  [outlines]
  (into {}
        (for [o outlines
              f (:forms o)
              :when (:provider-qn f)]
          [(:provider-qn f) (:qn f)])))

(defn provider-qn->file
  "Provider address -> absolute SOURCE file for edge occurrence coordinates.
   Read node rows by their provider ID, not by carto qn: a package can span
   multiple files and names can collide across receiver types. Only indexed
   endpoints in `pqn->qn` qualify; absent files are never invented. Pure."
  [{:keys [node]} root rows pqn->qn]
  (into {}
        (keep (fn [row]
                (let [id (some-> (get row (:qn node)) str str/trim)
                      file (some-> (get row (:file node)) str str/trim)]
                  (when (and (seq id) (contains? pqn->qn id) (seq file))
                    (when-let [absolute (absolutize root file)]
                      [id absolute])))))
        rows))

(defn alias-qns
  "Provider addresses that are NOT definitions but ARE edge endpoints, mapped
   onto the definition that stands for them. Pure.

   The engine models a source file as its own node and hangs every file-level
   relation off it — `imports`, `defines`, `listens-on` all leave from the
   file, not from anything inside it. That address has to resolve or those
   relations are dropped whole; measured on a 3.8k-file TypeScript repo it is
   35,693 imports and 79,329 defines, every one of them silently discarded.

   The join is on the FILE PATH, not on the address. The provider's file
   address looks like its module address with a suffix, and on that repo the
   resemblance held for 4,472 of 4,680 files and broke for 202 — close enough
   to look like a rule and wrong often enough to lose a fiftieth of the graph.
   The path is exact.

   Only `:module` forms are aliased onto: the module IS the file, so the edge
   lands on the form that already stands for it rather than on a second one."
  [{:keys [node alias-labels]} root rows outlines]
  (let [aliases (set alias-labels)]
    (if (empty? aliases)
      {}
      (let [by-file (into {}
                          (for [o outlines
                                f (:forms o)
                                :when (= :module (:kind f))]
                            [(:file f) (:qn f)]))]
        (into {}
              (for [row  rows
                    :when (contains? aliases (some-> (get row (:label node)) str))
                    :let [pq (some-> (get row (:qn node)) str str/trim)
                          fp (some-> (get row (:file node)) str str/trim)
                          cq (when (seq fp) (get by-file (relativize root fp)))]
                    :when (and (seq pq) cq)]
                [pq cq]))))))

(defn row->edge
  "One provider edge row -> LangEdge, endpoints resolved through `pqn->qn`.
   Pure; nil when either endpoint is unknown or the edge is a self-loop.
   `pqn->file` resolves the caller's provider ID to its own source file;
   an occurrence line must never be paired with the callee's definition file."
  ([spec pqn->qn row]
   (row->edge spec pqn->qn {} row))
  ([{:keys [edge]} pqn->qn pqn->file row]
   (let [source-id (some-> (get row (:from edge)) str)
         from      (get pqn->qn source-id)
         to        (get pqn->qn (some-> (get row (:to edge)) str))]
     (when (and from to (not= from to))
       (cond-> {:from from :to to :rel (:rel row)}
         (get pqn->file source-id) (assoc :file (get pqn->file source-id))
         (parse-int (get row (:line edge))) (assoc :line (parse-int (get row (:line edge))))
         (parse-num (get row (:confidence edge))) (assoc :confidence (parse-num (get row (:confidence edge)))))))))

(defn rows->edges
  "Edge rows -> [LangEdge]. Pure. `pqn->file` binds each source provider ID
   to its definition file, never to the edge's target definition."
  ([spec pqn->qn rows]
   (rows->edges spec pqn->qn {} rows))
  ([spec pqn->qn pqn->file rows]
   (into [] (keep #(row->edge spec pqn->qn pqn->file %)) rows)))

(defn lang-edge->carto-edge
  "One LangEdge + {carto-qn -> entry-id} + provider -> one scan.edge/EdgeMap.
   Pure; nil when either endpoint was not indexed, or when resolution collapses
   the edge onto itself. Provenance names the provider (`:cbm-static`),
   mirroring the `:cljel-static` tier — derived through `scan.tier`, which is
   the same definition `reconcile.edges` sweeps by.

   Confidence is the provider's own when it stamped one, else the relation's
   stated default — never one blanket number, because the relations differ in
   how they were derived. The optional file is the occurrence's SOURCE file."
  [provider qn->id {:keys [from to rel file line confidence]}]
  (let [fid (get qn->id from)
        tid (get qn->id to)]
    (when (and fid tid (not= fid tid))
      (cond-> {:from        fid
               :to          tid
               :relation    (get rel->carto-relation rel :depends-on)
               :source-type (tier/provider-source-type provider)
               :confidence  (or confidence
                                (get default-confidence rel)
                                fallback-confidence)}
        (some? file) (assoc :file file)
        (integer? line) (assoc :line line)))))

(defn outline-hashes
  "[LangOutline] -> {path -> sha}. Pure apart from the two injected fns.

   `path-fn` maps a provider path to the key this baseline is tracked under,
   and is the load-bearing argument: providers report paths RELATIVE to the
   scanned project, while `baseline.polyglot`'s staleness walk reports
   ABSOLUTE ones. Track relative keys and the two sets never intersect — every
   file reads as `:added` on every pass, the scope never reaches `:warm-fresh`,
   and `auto` pays a full engine run forever. The one-fn arity keys by the
   provider path unchanged, for callers that already absolutized.

   Only files the provider returned an outline for are included: the tracked
   set must equal the set the engine actually handles, or the walk calibrates
   from extensions the engine never indexed. A file whose hash cannot be read
   is dropped rather than tracked with a nil sha — an untracked file re-reads
   as `:added` next pass, which is recoverable; a nil sha would compare
   unequal forever."
  ([hash-fn outlines]
   (outline-hashes identity hash-fn outlines))
  ([path-fn hash-fn outlines]
   (if (or (nil? hash-fn) (nil? path-fn))
     {}
     (reduce (fn [acc {:keys [file]}]
               (if-not (string? file)
                 acc
                 (let [path (path-fn file)
                       sha  (and (string? path) (hash-fn path))]
                   (if sha (assoc acc path sha) acc))))
             {}
             outlines))))

(defn barren-hashes
  "{path -> sha} for the files a staleness walk offers that the provider
   returned NO outline for. Pure apart from `hash-fn`.

   `walked` is the walk's answer, `tracked` the paths already hashed from
   outlines. The engine's inclusion policy is finer than any extension: it
   indexes some `.sh` and skips others, indexes `.dev/*.md` and skips
   `docs/*.md`. Every such file is walked, never outlined, and so reads as
   `:added` on every pass — the scope can never reach `:warm-fresh` and `auto`
   pays a full engine run forever.

   Recording the sha of a barren file states what was measured: this content
   was offered to the engine and produced nothing. Change the content and the
   sha moves, so the file re-reads as `:modified` and the engine sees it again
   — a policy change is picked up, while a static barren file stays quiet.

   Files whose hash cannot be read are dropped, for `outline-hashes`' reason:
   an untracked file re-reads as `:added`, which is recoverable; a nil sha
   would compare unequal forever."
  [hash-fn walked tracked]
  (if (or (nil? hash-fn) (empty? walked))
    {}
    (let [tracked (set tracked)]
      (reduce (fn [acc path]
                (if (or (not (string? path)) (contains? tracked path))
                  acc
                  (let [sha (hash-fn path)]
                    (if sha (assoc acc path sha) acc))))
              {}
              walked))))

(defn lang-edges->carto-edges
  "[LangEdge] + {carto-qn -> entry-id} -> [scan.edge/EdgeMap]. Pure.
   `keep` over `lang-edge->carto-edge`, so an edge carto never indexed is
   dropped rather than written dangling."
  [provider qn->id edges]
  (into [] (keep #(lang-edge->carto-edge provider qn->id %)) edges))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(m/=> parse-int [:=> [:cat :any] [:maybe :int]])

(m/=> parse-num [:=> [:cat :any] [:maybe number?]])

(m/=> truthy? [:=> [:cat :any] :boolean])

(m/=> excluded-file? [:=> [:cat [:maybe [:set :string]] :any] :boolean])

(m/=> relativize [:=> [:cat [:maybe :string] :string] :string])

(m/=> absolutize [:=> [:cat [:maybe :string] [:maybe :string]] [:maybe :string]])

(m/=> path->module [:=> [:cat :string] :string])

(m/=> path->lang [:=> [:cat :string] :keyword])

(m/=> row->form
      [:=> [:cat schema/RowSpec :string schema/NodeRow] [:maybe schema/LangForm]])

(m/=> rows->outlines
      [:=> [:cat schema/RowSpec :string ifn? [:sequential schema/NodeRow]]
       [:sequential schema/LangOutline]])

(m/=> form->content [:=> [:cat schema/LangForm] :string])

(m/=> form->entry [:=> [:cat schema/EntryInput] schema/CartoEntry])

(m/=> outline->entries
      [:=> [:cat schema/LangOutline] [:map-of :string schema/CartoEntry]])

(m/=> outlines->entries
      [:=> [:cat [:sequential schema/LangOutline]] [:map-of :string schema/CartoEntry]])

(m/=> form-file-tag [:=> [:cat schema/LangForm] :string])

(m/=> outlines->reap-spec
      [:=> [:cat [:sequential schema/LangOutline]] schema/ReapSpec])

(m/=> provider-qn->qn
      [:=> [:cat [:sequential schema/LangOutline]] [:map-of :string :string]])

(m/=> fileless-module [:=> [:cat :keyword] :string])

(m/=> alias-qns
      [:=> [:cat schema/RowSpec :string [:sequential schema/NodeRow]
            [:sequential schema/LangOutline]]
       [:map-of :string :string]])

(m/=> row->edge
      [:=> [:cat schema/RowSpec [:map-of :string :string] schema/EdgeRow]
       [:maybe schema/LangEdge]])

(m/=> rows->edges
      [:=> [:cat schema/RowSpec [:map-of :string :string] [:sequential schema/EdgeRow]]
       [:sequential schema/LangEdge]])

(m/=> outline-hashes
      [:function
       [:=> [:cat [:maybe ifn?] [:sequential schema/LangOutline]]
        [:map-of :string :string]]
       [:=> [:cat [:maybe ifn?] [:maybe ifn?] [:sequential schema/LangOutline]]
        [:map-of :string :string]]])

(m/=> barren-hashes
      [:=> [:cat [:maybe ifn?] [:maybe coll?] [:maybe coll?]]
       [:map-of :string :string]])

(m/=> lang-edges->carto-edges
      [:=> [:cat :keyword [:map-of :string :string] [:sequential schema/LangEdge]]
       [:sequential schema/CartoEdge]])

(m/=> lang-edge->carto-edge
      [:=> [:cat :keyword [:map-of :string :string] schema/LangEdge]
       [:maybe schema/CartoEdge]])
