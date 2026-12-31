;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.proto-source
  "Protocol-implementation graph derived from SOURCE, because the analyzer
   cannot supply it.

   The problem
   -----------
   `hive-knowledge.lsp-inference.graph/extract-protocol-impls` pairs every
   defrecord with every protocol in the project, excluding only same-namespace
   pairs. On hive-carto that is 482 impls x 245 protocols = 117012 edges, 99.1%
   of the full cross join — so `carto implements <any record>` answers with
   every protocol in the repo, confidently and wrongly.

   It is not a bug that can be fixed in place: clojure-lsp's var-defs carry
   `:ns :name :file :row :end-row :defined-by` and NO protocol association at
   all (`:protocol-ns` is present on exactly 0 of 9615 var-defs). There is
   nothing to pair on, and the cross join is what filled that gap.

   The source has it
   -----------------
   `defrecord`/`deftype`'s own grammar states the answer:

       (defrecord Name [fields] Proto1 (m1 [this] …) Proto2 (m2 [this] …))

   after the name and the field vector, every SYMBOL at the top of the body is
   a protocol or interface being implemented; the lists between them are its
   methods. `reify` is the same shape without the name and fields. Reading the
   symbols back out is exact — no heuristic, no name matching.

   Resolution
   ----------
   A named protocol may be alias-qualified (`p/IFoo`), fully qualified, or bare
   (`IFoo`, via :refer or same-ns). Aliases resolve through the file's own ns
   form; a bare name resolves against the project's protocol index, and ONLY
   when that name is unambiguous. An ambiguous bare name yields no edge —
   under-reporting is recoverable, and it is the failure mode that does not
   put a false claim in the graph.

   Java interfaces and host classes appearing in the same position are dropped
   for the same reason: they are not in the protocol index, so nothing is
   asserted about them."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [hive-shape.parse.forms :as forms]))

;; =============================================================================
;; Protocol index
;; =============================================================================

(defn protocol-index
  "{protocol-name-str #{owning-ns-str …}} over the project's defprotocol
   var-defs. A name owned by more than one namespace is ambiguous, and bare
   references to it stay unresolved."
  [var-defs]
  (reduce (fn [idx vd]
            (if (= 'clojure.core/defprotocol (:defined-by vd))
              (update idx (str (:name vd)) (fnil conj #{}) (str (:ns vd)))
              idx))
          {}
          var-defs))

(def ^:private impl-defined-by
  "The def forms whose body names the protocols it implements."
  #{'clojure.core/defrecord 'clojure.core/deftype})

;; =============================================================================
;; Source reading
;; =============================================================================

(defn- file-of
  "Absolute path from a var-def's :file, which clojure-lsp gives as a file: URI."
  [vd]
  (when-let [f (:file vd)]
    (let [s (str f)]
      (if (str/starts-with? s "file:") (str/replace-first s "file://" "") s))))

(defn- source-of
  "Slurp `path`, or nil. A file that moved or vanished between analysis and
   this read is a miss, never an exception."
  [path]
  (when path (rescue nil (when (.exists (io/file path)) (slurp path)))))

(defn resolve-protocol
  "Resolve a protocol symbol as written to [ns-str name-str], or nil.

   `aliases` is the file's alias map, `index` the project protocol index,
   `self-ns` the namespace the form lives in. nil for a host interface, an
   unknown name, or a bare name owned by more than one namespace."
  [written aliases index self-ns]
  (let [slash (str/index-of written "/")]
    (if slash
      ;; qualified: alias or full ns
      (let [alias-part (subs written 0 slash)
            name-part  (subs written (inc slash))
            ns-part    (get aliases alias-part alias-part)]
        (when (contains? (get index name-part) ns-part)
          [ns-part name-part]))
      ;; bare: same ns first, else the index when unambiguous
      (let [owners (get index written)]
        (cond
          (contains? owners self-ns)  [self-ns written]
          (= 1 (count owners))        [(first owners) written]
          :else                       nil)))))

;; =============================================================================
;; Graph
;; =============================================================================

(defn proto-graph
  "The {:protocols :impls :edges} graph `IProtoGraphSource` contracts for,
   derived from source rather than invented.

   The SHAPE work — reading which symbols a defrecord names, and what the
   file's aliases mean — belongs to hive-shape and is borrowed from it
   (`forms/impl-protocol-symbols`, `forms/ns-alias-map`). What stays here is
   the part that needs the project's protocol INDEX: deciding which of those
   symbols is a protocol this project defines, and assembling the graph.

   `:impls` entries carry :protocol-ns :protocol-name :impl-ns :impl-name
   :impl-kind — the shape `scan.collect/collect-proto-edges` consumes.

   A symbol that resolves to nothing yields no edge. It never falls back to
   pairing every impl with every protocol — an empty answer is recoverable,
   a fabricated one is not.

   Reads are ISOLATED per file and per impl: hive-shape's reader rejects a few
   legal-but-strict forms (e.g. the multi-slash symbol `a/b/c`, which
   clojure.core reads but clojure.tools.reader does not), and a single such form
   must never abort the whole scan's edge phase — it drops that one impl (or, if
   the ns form itself will not read, that file's aliases), never the scope."
  [var-defs]
  (let [index     (protocol-index var-defs)
        protocols (->> var-defs
                       (filter #(= 'clojure.core/defprotocol (:defined-by %)))
                       (mapv (fn [vd] {:ns (:ns vd) :name (:name vd)})))
        impl-defs (filter #(impl-defined-by (:defined-by %)) var-defs)
        ;; One slurp per FILE, not per record — a namespace of twenty records
        ;; would otherwise read the same file twenty times.
        by-file   (group-by file-of impl-defs)
        impls     (->> by-file
                       (mapcat
                        (fn [[path vds]]
                          (when-let [src (source-of path)]
                            (let [aliases (rescue {} (forms/ns-alias-map src))]
                              (mapcat
                               (fn [vd]
                                 (rescue nil
                                   (let [self-ns (str (:ns vd))
                                         form    (:form-str (forms/extract-form-at-line src (:row vd)))]
                                     (keep (fn [written]
                                             (when-let [[pns pname]
                                                        (resolve-protocol written aliases index self-ns)]
                                               {:protocol-ns   (symbol pns)
                                                :protocol-name (symbol pname)
                                                :impl-ns       (symbol self-ns)
                                                :impl-name     (symbol (str (:name vd)))
                                                :impl-kind     (if (= 'clojure.core/deftype (:defined-by vd))
                                                                 :deftype :defrecord)}))
                                           (forms/impl-protocol-symbols (or form ""))))))
                               vds)))))
                       distinct
                       vec)]
    {:protocols protocols
     :impls     impls
     :edges     (mapv (fn [{:keys [impl-ns impl-name protocol-ns protocol-name]}]
                        {:from-key    (str "ns:" impl-ns "/" impl-name)
                         :to-key      (str "ns:" protocol-ns "/" protocol-name)
                         :relation    :implements
                         :confidence  1.0
                         :source-type :automated
                         :created-by  "hive-carto"})
                      impls)}))
