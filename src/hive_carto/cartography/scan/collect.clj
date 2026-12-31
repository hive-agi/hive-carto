;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.collect
  "L5 pure per-file form collectors for codebase cartography (stratified design).

   The Promote stage of CPPB: turn a structural outline into carto snippet
   entry-maps keyed by qualified name. Pure — outline IO is injected via the
   `IOutlineProvider` port (scan.ports L1, DIP), so this ns carries no
   requiring-resolve, no LSP/structural coupling, and is trivially testable
   with a stub provider.

   Depends only downward: scan.ports (L1) for the injected port + scan.digest
   (L0 pure floor) for `form->signature`. The concrete provider
   (`scan.adapters/StructuralOutlineProvider`, wrapping `structural.core/outline`)
   is supplied by the composition root; the scan facade re-exports
   `collect-file-entries` at its frozen private FQN via a shim."
  (:require [clojure.string :as str]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-shape.fs.source-exts :as sx]
            [hive-spi.log.ports :as log]))

(defn form-name-failure
  "Validate an outline form's name. Returns an explicit failure value, or nil
   for a usable name. Keeping the failure out of the qn map prevents malformed
   names from poisoning downstream resolve-qn-raw lookups without losing the
   evidence that collection was incomplete."
  [form file-path ns-name]
  (let [form-name (:name form)
        reason (cond
                 (nil? form-name) :missing-name
                 (not (string? form-name)) :non-string-name
                 (str/blank? form-name) :blank-name
                 (str/includes? form-name "^") :metadata-in-name
                 (str/includes? form-name " ") :whitespace-in-name)]
    (when reason
      {:error :malformed-form-name
       :reason reason
       :file file-path
       :ns ns-name
       :name form-name
       :line (:line form)})))

(defn collection-failures
  "Explicit malformed-name failures carried by an entries map. Valid entries
   remain plain qn->snippet maps; failure data lives in metadata so existing
   entry consumers cannot mistake a failure for an indexed snippet."
  [entries]
  (vec (::form-name-failures (meta entries))))

(defn forms->entries
  "Fold a seq of outline `forms` into {qualified-name -> snippet entry-map}
   under `ns-name`, tagging each form's source `file-path` + line.

   Each form is an outline node {:name :type :private? :line :docstring ...}.
   A malformed `:name` produces a `form-name-failure` value, retrievable with
   `collection-failures`, instead of being silently skipped. Callers must fold
   those failures into scan diagnostics. `pmeta/extract-form-name` already
   unwraps `:meta` zipper nodes; this guard catches new def-shapes that slip
   past the unwrap before a leaked `ns/^:private foo` qn reaches the store.

   Emits `file:<path>` and `line:<n>` tags per form so detectors and
   carto-search project source locations from tags without per-row file IO.

   Qualified names come from `digest/form->qn`: re-frame-style keyword
   registrations index head-qualified (`<ns>/<head>:<kw-name>`) so
   registration kinds sharing a keyword do not collapse into one entry.

   Exposed as the reusable pure core (the warm parser-pool worker builds the
   same entry shape from an already-computed outline). No IO."
  [forms file-path ns-name]
  (reduce
   (fn [acc form]
     (if-let [failure (form-name-failure form file-path ns-name)]
       (do (log/warn "collect-file-entries: rejecting malformed form name" failure)
           (vary-meta acc update ::form-name-failures (fnil conj []) failure))
       (let [qualified  (digest/form->qn ns-name form)
             short-name (last (str/split qualified #"\/"))
             form-type  (name (or (:type form) :def))
             vis        (if (:private? form) "private" "public")
             sig        (digest/form->signature form)
             content    (cond-> sig
                          (:docstring form)
                          (str "\n  ;; " (subs (:docstring form)
                                               0 (min 100 (count (:docstring form))))))
             line       (:line form)
             tags       (cond-> ["carto"
                                 (str "ns:" ns-name)
                                 (str "form:" form-type)
                                 (str "vis:" vis)
                                 (str "qn:" qualified)
                                 (str "name:" short-name)]
                          (string? file-path)  (conj (str "file:" file-path))
                          (integer? line)      (conj (str "line:" line)))]
         (assoc acc qualified {:type "snippet" :content content
                               :tags tags :duration "long"}))))
   {}
   forms))

(defn var-defs->entries
  "Project clojure-lsp/clj-kondo var definitions for one source file into
   Carto snippet entries."
  [var-defs file-path ns-name]
  (reduce
   (fn [acc {:keys [ns name row arglists private? macro? defined-by]}]
     (let [form-name     (some-> name clojure.core/name)
           effective-ns (str (or ns ns-name))]
       (if (or (str/blank? effective-ns) (str/blank? form-name))
         acc
         (let [qualified    (str effective-ns "/" form-name)
               arglists     (into [] (comp (map str) (remove str/blank?))
                                  (or arglists []))
               form-type    (cond macro? "defmacro" (seq arglists) "defn" :else "def")
               signature    (if (seq arglists)
                              (str "(" form-type " " form-name " "
                                   (if (= 1 (count arglists))
                                     (first arglists)
                                     (str "(" (str/join " " arglists) ")"))
                                   ")")
                              (str "(" form-type " " form-name ")"))
               vis           (if private? "private" "public")
               defined-by    (some-> defined-by str)
               core-definer? (contains? #{"clojure.core/def"
                                          "clojure.core/defn"
                                          "clojure.core/defn-"
                                          "clojure.core/defmacro"
                                          "clojure.core/declare"}
                                        defined-by)
               ;; The registry's answer, not a cond retyped here. The cond
               ;; this replaced knew three extensions, so a .cljd/.cljel/.bb
               ;; entry collected on THIS path carried no lang tag while the
               ;; same file's parser-pool entries carried one: one file,
               ;; two disagreeing provenance stories.
               lang          (some-> file-path sx/dialect-of-path name)
               tags          (cond-> ["carto"
                                      "analysis:lsp"
                                      (str "ns:" effective-ns)
                                      (str "form:" form-type)
                                      (str "vis:" vis)
                                      (str "qn:" qualified)
                                      (str "name:" form-name)]
                               lang                 (conj (str "lang:" lang))
                               (string? file-path)  (conj (str "file:" file-path))
                               (integer? row)       (conj (str "line:" row))
                               defined-by           (conj (str "defined-by:" defined-by))
                               (and defined-by
                                    (not core-definer?))
                               (conj "macro-generated"))]
           (assoc acc qualified
                  {:type "snippet"
                   :content signature
                   :tags tags
                   :duration "long"})))))
   {}
   (or var-defs [])))

(def ^:private protocol-definers
  "The defprotocol macros whose clj-kondo var-definitions name a protocol's
   methods: Clojure's, and ClojureScript's (a .cljs file, and the cljs half of
   a .cljc, which kondo analyses once per language)."
  '#{clojure.core/defprotocol cljs.core/defprotocol})

(defn- protocol-method-def?
  "True for a var-definition row of a protocol METHOD: made by a defprotocol
   and carrying arglists. The protocol header itself has none."
  [vd]
  (boolean (and (contains? protocol-definers (:defined-by vd))
                (seq (:arglists vd)))))

(defn- var-key
  "[ns name] identity of a var-definition row, as strings: one provider spells
   a ns as a symbol and another as a string, and both name the same var."
  [vd]
  [(str (:ns vd)) (str (:name vd))])

(defn promote-protocol-method-defs
  "Pure ordered union of `lsp-defs` and missing protocol-method `kondo-defs`.
   Keeps LSP rows unchanged and first. Appends only rows defined by
   clojure.core/defprotocol or cljs.core/defprotocol with nonempty arglists;
   ignores headers, already-defined [ns name] pairs (compared as strings),
   and later occurrences of the same method across .cljc languages.
   an earlier design decision."
  [lsp-defs kondo-defs]
  (first
   (reduce (fn [[defs known :as acc] vd]
             (let [k (var-key vd)]
               (if (and (protocol-method-def? vd)
                        (not (contains? known k)))
                 [(conj defs vd) (conj known k)]
                 acc)))
           [(vec lsp-defs) (into #{} (map var-key) lsp-defs)]
           kondo-defs)))

(defn fill-protocol-method-arglists
  "Pure: `lsp-defs` with every row that has EMPTY :arglists given the
   arglists of the kondo protocol-method row naming the same [ns name]
   (compared as strings). clojure-lsp answers a defprotocol method with
   :arglists [], so without this a full scan renders it \"(def m)\" while
   degraded and incremental scans render the same var, under the same entry
   id, as \"(defn m [this])\": the content flips and the snippet re-embeds on
   every alternation. Rows that already
   carry arglists, and rows no kondo method names, are returned unchanged and
   in order; the first kondo method row for a key wins."
  [lsp-defs kondo-defs]
  (let [method-arglists (reduce (fn [m vd]
                                  (let [k (var-key vd)]
                                    (if (and (protocol-method-def? vd)
                                             (not (contains? m k)))
                                      (assoc m k (:arglists vd))
                                      m)))
                                {}
                                kondo-defs)]
    (mapv (fn [vd]
            (let [arglists (get method-arglists (var-key vd))]
              (if (and arglists (empty? (:arglists vd)))
                (assoc vd :arglists arglists)
                vd)))
          lsp-defs)))

(defn merge-var-def-entries
  "Merge clojure-lsp semantic definitions with structural outline entries.
   Structural entries overwrite semantic entries for duplicate qualified names.
   Structural collection-failure metadata survives the semantic merge."
  [structural-entries var-defs file-path ns-name]
  (let [structural-entries (or structural-entries {})]
    (with-meta (merge (var-defs->entries var-defs file-path ns-name)
                      structural-entries)
      (meta structural-entries))))

(defn collect-file-entries
  "Scan one file through the injected outline provider.

   Three-arity returns structural entries. Four-arity also merges semantic var
   definitions; structural entries overwrite duplicate qualified names."
  ([outline-provider file-path ns-name]
   (collect-file-entries outline-provider file-path ns-name nil))
  ([outline-provider file-path ns-name var-defs]
   (merge-var-def-entries
    (if-let [outline (ports/-outline outline-provider file-path)]
      (forms->entries (:forms outline) file-path ns-name)
      {})
    var-defs
    file-path
    ns-name)))

(defn- encloses?
  "True when protocol HEADER's form span (:row..:end-row) holds METHOD's :row.
   False when either side lacks the position, so an unpositioned row never
   claims a method."
  [header method]
  (let [{:keys [row end-row]} header
        mrow (:row method)]
    (boolean (and (number? row) (number? end-row) (number? mrow)
                  (<= row mrow end-row)))))

(defn- method-owners
  "The protocol headers that own METHOD among CANDIDATES, the headers of its
   own ns and file. A single candidate owns it. With several, only the header
   whose form span encloses the method does: pairing every method with every
   protocol of a file is a cross join that invents :contains edges. Without
   positions there is no owner, and no edge."
  [candidates method]
  (if (next candidates)
    (filter #(encloses? % method) candidates)
    candidates))

(defn collect-protocol-method-edges
  "Pure protocol-to-method containment edges from semantic var definitions.
   Only a defprotocol-defined method with arglists and an indexed protocol
   header in the same source file can establish containment. Never infer a
   parent from a coincidentally named var in another file. A file holding
   several protocols pairs each method only with the header whose form span
   encloses it (see `method-owners`)."
  [var-defs name->id]
  (let [headers (->> var-defs
                     (filter #(and (contains? protocol-definers (:defined-by %))
                                   (not (seq (:arglists %)))))
                     (group-by (juxt (comp str :ns) :file)))]
    (->> var-defs
         (filter protocol-method-def?)
         (mapcat (fn [method]
                   (for [header (method-owners
                                 (get headers [(str (:ns method)) (:file method)])
                                 method)
                         :let [parent (get name->id (str (:ns header) "/" (:name header)))
                               child  (get name->id (str (:ns method) "/" (:name method)))]
                         :when (and parent child (not= parent child))]
                     {:from parent :to child :relation :contains
                      :source-type :protocol-structural :confidence 1.0})))
         distinct
         vec)))

(defn collect-proto-edges
  "Collect KG :implements edge data from protocol implementations. Returns a
   vec of edge maps; empty when the source yields no graph. Pure — the
   protocol-implementation graph is fetched via the injected IProtoGraphSource.

   Each edge carries provenance: :source-type :automated, :confidence 1.0
   (protocol impls are explicit in the source — highest static certainty)."
  [proto-source var-defs name->id]
  (if-let [proto-graph (ports/-proto-graph proto-source var-defs)]
    (reduce
     (fn [edges impl]
       (let [impl-key  (str (:impl-ns impl) "/" (:impl-name impl))
             proto-key (str (:protocol-ns impl) "/" (:protocol-name impl))
             impl-id   (get name->id impl-key)
             proto-id  (get name->id proto-key)]
         (if (and impl-id proto-id)
           (conj edges {:from impl-id :to proto-id :relation :implements
                        :source-type :automated :confidence 1.0})
           edges)))
     []
     (:impls proto-graph))
    []))
