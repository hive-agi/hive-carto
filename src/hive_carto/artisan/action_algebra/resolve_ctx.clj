;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.resolve-ctx
  "Action Algebra — ctx resolver: build the `plan`/`law` context from the
   live carto store.

   `core/plan` and `law/check` read territory facts from a `ctx` map
   (`:effect-set`, `:tier`, `:callers`, `:file-of`, `:source`,
   `:related-memories`, `:pure-core-tier`). This ns resolves those facts so a
   caller supplies only intent + proposed code; the substrate supplies the
   facts.

   Resolved from carto:
     :effect-set  qn -> #{:state :io :clock :network}  (direct callees tagged
                  by `purity-taint/effect-of-callee`)
     :callers     qn -> #{caller-qn}                   (carto-callers)
     :file-of     qn -> file-string                    (carto-definition)
     :source      qn -> current-body-string            (structural/extract-form
                  on the resolved file — the carto snippet :content is not the
                  body)
     :lowered     qn -> CartoPatch                      (rename-symbol +
                  inline-form: pre-built by the carto rename/inline composite;
                  the pre-state of every touched form is harvested into
                  :source/:file-of so the snapshot inverse is byte-exact)
     :proposed    qn -> new-body-string                (extract-effect: when no
                  boundary body is supplied, the pure source body AND the
                  hoisted boundary form are COMPUTED from source-as-data via
                  derive/extract-effect-bodies — the homoiconic lowering, mem
                  north-star 20260520202011-4178524b — and placed under qn +
                  boundary-ns. nil derivation -> falls back to caller-supplied)
   Caller-supplied:
     :proposed    qn -> new-body-string

     :tier        key -> int (LOWER = inner)            (action-algebra.tier:
                  ns-level depends-on graph condensed via Tarjan SCC, longest-
                  path-to-sink depth). Keyed by ns-string for every ns in
                  scope, PLUS aliases the laws read: `qn` (its owning ns),
                  `:to-file` PATH (the move destination's ns) and `:boundary-ns`
                  — so effect-flows-inward (Law1) and deps-flow-inward (Law2)
                  arm with no per-verb key juggling.
     :requires    qn -> #{required-ns-string}            (owning-ns of the
                  form's direct callees: the deps Law2 checks flow inward)

   Facts with no carto source are OMITTED, never fabricated — the law gate
   treats absent facts as \"cannot prove a violation\" (law.clj contract). The
   omitted set is surfaced under `:ctx/missing` so absence is visible, not
   silent.

   Not yet resolvable (surfaced in :ctx/missing):
     :related-memories — cross-store memory search, deferred."
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [hive-carto.artisan.action-algebra.derive :as derive]
            [hive-carto.artisan.action-algebra.tier :as tier]
            [hive-carto.artisan.carto.recipes :as composites]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.artisan.carto.apply.propagation.common :as pcommon]
            [hive-carto.artisan.carto.read :as cq]
            [hive-carto.cartography.detectors.purity-taint :as pt]
            [hive-carto.cartography.write-target :as write-target]
            [hive-shape.core :as sc]
            [hive-shape.fs.ops :as file-ops]
            [hive-carto.carto-editing.attached-schema :as as]
            [hive-carto.structural :as structural]
            [malli.core :as m]
            [hive-carto.artisan.action-algebra.ctx-schema :as ctxs]))

(def ^:const default-pure-core-tier 0)

(defn- definition-row
  "Definition row for `qn` ({:file :content ...}) from `definition-fn`
   (`cq/carto-definition` shape, the default), or nil. Its :file is the copy
   in the checkout `scope` names (`write-target/qn-write-file`): a linked
   worktree's own copy when the index answered the parent's row."
  ([qn scope] (definition-row qn scope cq/carto-definition))
  ([qn scope definition-fn]
   (some-> (first (rescue [] (definition-fn {:qn qn :scope scope})))
           (update :file #(write-target/qn-write-file scope %)))))

(defn- short-name
  "The fn/var portion of a qn (\"ns/name\" -> \"name\")."
  [qn]
  (if-let [i (str/last-index-of qn "/")] (subs qn (inc i)) qn))

(defn- form-source
  "Current form text for `qn`, read from `file` via structural/extract-form.
   nil when file or extraction is unavailable. The carto snippet :content is
   metadata, not the body — the body lives on disk."
  [qn file]
  (when (and file (string? qn))
    (rescue nil
      (let [res (sc/extract-form {:file file :name (short-name qn)})]
        (when-not (:error res) (:form-str res))))))

(defn- schema-satellites
  "Attached function-schema satellites (m/=> / s/fdef) of `qn` in `file`, each
   as {:head-alias :head-name :subject :text :line :require} — the co-move
   payload for a relocating action, so a moved form carries its contract. []
   when the file has none or can't be read."
  [qn file]
  (or (when (and file (string? qn))
        (rescue nil
          (let [text (slurp file)
                nm   (short-name qn)]
            (mapv #(assoc % :require (as/schema-require %))
                  (as/attached-schemas text nm)))))
      []))

(defn- contract-target
  "Resolved install-contract target for `qn` in `file`.

   {:status :ready | :missing-file | :already-declared
    :file    owning file of the subject
    :require libspec the file still needs, or nil when already satisfied
    :existing satellites already attached (:already-declared only)}

   A subject that already declares a contract is REFUSED, never overwritten:
   a declared contract outranks anything the algebra could install over it."
  [qn file]
  (if-not (and (string? file) (seq file))
    {:status :missing-file}
    (let [existing (schema-satellites qn file)]
      (if (seq existing)
        {:status :already-declared :file file :existing existing}
        (let [src  (rescue nil (slurp file))
              reqs (if src (as/ns-requires src) [])]
          {:status  :ready
           :file    file
           :require (when-not (some #(= "malli.core" (:ns %)) reqs)
                      {:ns "malli.core"})})))))

(defn- callers-set
  "Set of caller qns for `qn` via carto-callers. Empty set on miss."
  [qn scope]
  (into #{} (keep :qn) (rescue [] (cq/carto-callers {:qn qn :scope scope}))))

(def ^:private unresolved ::unresolved)

(defn- callee-rows
  "Read direct callees once, retaining whether Carto answered. Empty is a
   resolved fact; a failed read is not silently confused with purity."
  [qn scope]
  (let [rows (rescue unresolved (cq/carto-callees {:qn qn :scope scope}))]
    (if (or (= unresolved rows) (and (map? rows) (:error rows)))
      {:resolved? false :rows []}
      {:resolved? true :rows (or rows [])})))

(defn- effects-from
  "Effect tags from an already-resolved direct-callee sequence."
  [rows]
  (into #{} (keep (comp pt/effect-of-callee :qn)) rows))

(defn- required-nses-from
  "Exact namespaces a form's direct calls require at its new home. Core
   namespaces are implicit, so they are not transferred as fake libspecs."
  [qn rows]
  (let [own (tier/ns-of qn)]
    (into #{} (comp (keep :qn)
                    (keep tier/ns-of)
                    (remove #(or (= own %) (= "clojure.core" %))))
          rows)))

(defn- patch-qns
  "Every qn a patch's ops address (replace-form/delete-form). insert-form
   ops carry :file not :qn and are skipped by `keep :qn`."
  [p]
  (into [] (keep :qn) (rescue [] (patch/flatten-patch p))))

(defn- harvest-pre-state
  "Current file + body for each qn, for the byte-exact inverse. Skips qns
   that don't resolve. Returns {:source {qn body} :file-of {qn file}}."
  [qns scope]
  (reduce (fn [acc qn]
            (let [file (:file (definition-row qn scope))
                  body (form-source qn file)]
              (cond-> acc
                file (assoc-in [:file-of qn] file)
                body (assoc-in [:source qn] body))))
          {:source {} :file-of {}}
          qns))

(defn- recipe->lowering
  "Wrap a carto recipe result into a lowering: {:patch p :source {..}
   :file-of {..}} or nil. `res` is a CartoPatch or {:error ..}; nil when the
   recipe refused, errored, or produced no ops. Harvesting the pre-state of
   every touched form is what lets the patch-level (snapshot) inverse undo the
   action byte-exact."
  [res scope]
  (when (and (map? res) (not (:error res)) (seq (rescue [] (patch/flatten-patch res))))
    (assoc (harvest-pre-state (patch-qns res) scope) :patch res)))

(defn- rename-lowering
  "Build the rename CartoPatch via the carto rename composite + pre-state.
   nil when the recipe yields no patch (blank inputs, unresolved qn, no-op)."
  [qn new-name scope]
  (when (and (string? qn) (string? new-name) (seq new-name))
    (recipe->lowering (rescue nil (composites/rename-symbol
                                   {:qn qn :new-name new-name :scope scope}))
                      scope)))

(defn- inline-lowering
  "Build the inline-form CartoPatch via the carto inline composite + pre-state
   (AAMCP-F2b). nil when the recipe refuses or yields no patch — `core` then
   surfaces :needs-source rather than committing a half-lowered inline."
  [qn scope]
  (when (string? qn)
    (recipe->lowering (rescue nil (composites/inline-form {:qn qn :scope scope}))
                      scope)))

(defn- boundary-file
  "Resolve a boundary namespace to its existing source file — the insert-form
   target for the hoisted form. nil when the ns has no file on disk."
  [boundary-ns scope]
  (rescue nil
    (file-ops/resolve-ns-to-file boundary-ns (structural/guess-project-dir scope))))

(defn- read-ns-name
  "ns-name of `file` from its real (ns ..) form, or nil. `file` may be
   absolute or project-relative (retried under the scope's project dir)."
  [file scope]
  (letfn [(decl [f] (rescue nil
                      (let [d (sc/ns-declaration {:file f})]
                        (when (and (map? d) (not (:error d)) (:ns-name d))
                          (:ns-name d)))))
          (project-dir [] (rescue nil (structural/guess-project-dir scope)))]
    (or (decl file)
        (when-let [dir (project-dir)]
          (decl (str dir "/" file))))))

(defn- nonblank-string? [x]
  (and (string? x) (seq (str/trim x))))

(defn- project-dir
  [scope]
  (rescue nil (structural/guess-project-dir scope)))

(defn- file-candidates
  "Possible on-disk paths for a requested file, preferring the scoped project
   for relative paths so the compiled patch does not depend on JVM cwd."
  [file scope]
  (when (nonblank-string? file)
    (let [f   (io/file file)
          dir (project-dir scope)]
      (vec (distinct
            (cond-> []
              (and dir (not (.isAbsolute f))) (conj (str (io/file dir file)))
              true                              (conj file)))))))

(defn- existing-file
  "Canonical existing path for `file`, or nil."
  [file scope]
  (some (fn [candidate]
          (let [f (io/file candidate)]
            (when (.isFile f)
              (rescue nil (.getCanonicalPath f)))))
        (file-candidates file scope)))

(defn- target-state
  "Resolve destination status at the effect boundary. Missing files are
   surfaced, not silently handed to insert-form: generic create-file has no
   compare-and-swap guard, so this Action refuses that unsafe operation."
  [to-file source-file scope]
  (if-not (nonblank-string? to-file)
    {:status :invalid :file (or to-file "")}
    (let [target-file  (existing-file to-file scope)
          source-file' (existing-file source-file scope)
          file         (or target-file to-file)
          ns-name      (or (when target-file (read-ns-name target-file scope))
                           (pcommon/derive-ns-from-file-path file))]
      (cond
        (and target-file source-file' (= target-file source-file'))
        {:status :same-file :file target-file :ns ns-name}

        target-file
        (cond-> {:status (if ns-name :existing :invalid)
                 :file target-file}
          ns-name (assoc :ns ns-name))

        :else
        (cond-> {:status :missing :file file}
          ns-name (assoc :ns ns-name))))))

(defn- file-text
  [file]
  (if (nonblank-string? file)
    (rescue unresolved (slurp file))
    unresolved))

(defn- require-compatible?
  "Can target libspec satisfy every alias/refer use declared by source spec?"
  [source target]
  (and (or (nil? (:as source)) (= (:as source) (:as target)))
       (every? (set (or (:refer target) [])) (or (:refer source) []))))

(defn- stable-specs
  [specs]
  (vec (sort-by :ns specs)))

(defn- move-requirements
  "Build exact transfer requirements for one move. A missing source libspec is
   an unresolved fact, never widened to a bare require: aliases/refer clauses
   are part of the moved form's executable contract."
  [source-file target required-nses schema-requires]
  (let [src-text      (file-text source-file)
        src-index     (if (= unresolved src-text)
                        {}
                        (into {} (map (juxt :ns identity) (as/ns-requires src-text))))
        schema-specs  (vec (keep :require schema-requires))
        all-nses      (set/union (or required-nses #{})
                                 (into #{} (map :ns) schema-specs))
        missing-src   (into #{} (remove #(contains? src-index %)) required-nses)
        direct-specs  (keep src-index (sort required-nses))
        schema-specs' (mapv (fn [spec] (or (get src-index (:ns spec)) spec))
                            schema-specs)
        source-specs  (stable-specs (vals (into {} (map (juxt :ns identity)
                                                       (concat direct-specs schema-specs')))))
        target-text   (when (= :existing (:status target)) (file-text (:file target)))
        target-index  (if (or (nil? target-text) (= unresolved target-text))
                        {}
                        (into {} (map (juxt :ns identity) (as/ns-requires target-text))))
        target-specs  (stable-specs (keep target-index (map :ns source-specs)))
        conflicts     (vec (keep (fn [source]
                                   (when-let [target-spec (get target-index (:ns source))]
                                     (when-not (require-compatible? source target-spec)
                                       {:ns (:ns source) :source source :target target-spec})))
                                 source-specs))
        present-specs (vec (filter #(and (get target-index (:ns %))
                                         (require-compatible? % (get target-index (:ns %))))
                                   source-specs))
        add-specs     (vec (remove #(contains? target-index (:ns %)) source-specs))
        reason        (cond
                        (= unresolved src-text)    :source-ns
                        (seq missing-src)          :source-libspec
                        (= unresolved target-text) :target-ns)]
    (cond-> {:status              (if (or (= unresolved src-text)
                                          (seq missing-src)
                                          (and (= :existing (:status target))
                                               (= unresolved target-text)))
                                    :unresolved
                                    :resolved)
             :all                 all-nses
             :source-specs        source-specs
             :target-specs        target-specs
             :present-specs       present-specs
             :add-specs           add-specs
             :conflicts           conflicts
             :missing-source-nses missing-src}
      reason (assoc :unresolved-reason reason))))

(defn resolve-ctx
  "Resolve the `plan`/`law` ctx for one action target.

   `req` keys: :qn (required), :proposed (new body string, optional),
   :scope (project-id), :verb (informational), :pure-core-tier (default 0),
   :new-name (rename), :to-file (move-form destination path),
   :boundary-ns + :boundary-body (extract-effect).

   `:verb` drives recipe lowering. For `:action/rename-symbol` the rename
   CartoPatch is pre-built here (the carto composite reads KG edges — an
   effect that belongs at this boundary, not in pure `core`). For
   `:action/extract-effect-to-boundary` the boundary ns is resolved to its
   file (into :file-of) and :boundary-body is placed in :proposed under the
   boundary-ns key, so `core` builds the insert-form op purely. For
   `:action/install-contract` the subject's owning file, its existing
   satellites and the libspec that file still needs are resolved into
   `:contract/target`.

   FILES. Every resolved file is the copy in the checkout `:scope` names: a
   `<pid>@<branch>` worktree id or a path inside a linked worktree answers
   the worktree's own copy, never the main checkout's file a parent index
   row carries. `:definition-fn` (default `cq/carto-definition`) is the
   definition lookup port.

   Returns the ctx map (without :action — `core/plan` injects that). Carries
   `:ctx/resolved` (facts found) and `:ctx/missing` (facts absent — degraded
   to 'cannot prove', not fabricated)."
  [{:keys [qn proposed scope verb new-name to-file boundary-ns boundary-body boundary-fn pure-core-tier
           definition-fn]
    :or   {definition-fn cq/carto-definition}}]
  (let [def-row       (definition-row qn scope definition-fn)
        file          (:file def-row)
        source        (form-source qn file)
        schemas       (when (#{:action/move-form :action/install-contract} verb)
                        (schema-satellites qn file))
        callers       (callers-set qn scope)
        callees       (callee-rows qn scope)
        effects       (effects-from (:rows callees))
        requires      (when (#{:action/move-form :action/extract-effect-to-boundary} verb)
                        (required-nses-from qn (:rows callees)))
        target        (when (= verb :action/move-form)
                        (target-state to-file file scope))
        move-reqs     (when (= verb :action/move-form)
                        (move-requirements file target requires schemas))
        contract-tgt  (when (= verb :action/install-contract)
                        (contract-target qn file))
        ;; Homoiconic lowering for extract-effect: when the caller did NOT hand
        ;; a boundary body, COMPUTE the pure source body + the hoisted boundary
        ;; form from the source-as-data (mechanical statement-position subset,
        ;; derive/extract-effect-bodies). nil when the form is outside the
        ;; subset -> the supplied-:proposed path stays, compile honestly errs
        ;; :needs-source. :effects gates intent; selection is syntactic.
        derived  (when (and (= verb :action/extract-effect-to-boundary)
                            (not boundary-body) source (seq effects)
                            (string? boundary-ns) (seq boundary-ns))
                   (derive/extract-effect-bodies {:source source :effects effects :boundary-fn boundary-fn}))
        eff-prop      (or proposed (:pure-body derived))
        eff-bbody     (or boundary-body (:boundary-body derived))
        recipe        (case verb
                        :action/rename-symbol (rename-lowering qn new-name scope)
                        :action/inline-form   (inline-lowering qn scope)
                        nil)
        to-ns         (:ns target)
        bnd-file      (when (and (= verb :action/extract-effect-to-boundary)
                                 (string? boundary-ns) (seq boundary-ns) eff-bbody)
                        (boundary-file boundary-ns scope))
        ;; Stratum tiers (lower = inner). The full ns->tier map lets Law2 look
        ;; up every required ns; the qn + :to-file aliases let Law1 read the
        ;; source/destination tier by the keys it already uses (qn for
        ;; extract-effect, the PATH for move-form). boundary-ns is itself an ns
        ;; key, so it needs no alias.
        ;; install-contract arms no tier law (laws-for: behaviour-preserved
        ;; only), and a cold ns-tiers is a whole-scope enumerate + edge batch
        ;; (~15 s on hive-mcp) — the dominant cost of a mallify preview. So it
        ;; is not computed for that verb, and not listed as a missing fact.
        ns-tier  (if (= verb :action/install-contract) {} (tier/ns-tiers scope))
        own-ns   (tier/ns-of qn)
        law-tier (cond-> ns-tier
                   (get ns-tier own-ns)            (assoc qn (get ns-tier own-ns))
                   (and to-ns (get ns-tier to-ns)) (assoc to-file (get ns-tier to-ns)))
        prop-map      (cond-> {}
                        (and (not (#{:action/move-form :action/install-contract} verb)) eff-prop)
                        (assoc qn eff-prop)
                        (and (= verb :action/move-form) source)
                        (assoc qn source)
                        (and boundary-ns eff-bbody)
                        (assoc boundary-ns eff-bbody))
        src-map       (cond-> (:source recipe {})
                        source (assoc qn source))
        file-map      (cond-> (:file-of recipe {})
                        file     (assoc qn file)
                        bnd-file (assoc boundary-ns bnd-file))
        present       (cond-> #{}
                        (:resolved? callees) (conj :effect-set)
                        (seq file-map)       (conj :file-of)
                        (seq src-map)        (conj :source)
                        (seq callers)         (conj :callers)
                        (seq prop-map)        (conj :proposed)
                        recipe                (conj :lowered)
                        target                (conj :move/target)
                        to-ns                 (conj :move/to-ns)
                        (seq law-tier)        (conj :tier)
                        (and (#{:action/move-form :action/extract-effect-to-boundary} verb)
                             (:resolved? callees))
                        (conj :requires)
                        move-reqs             (conj :move/requirements)
                        (= :ready (:status contract-tgt)) (conj :contract/target))
        candidates (cond-> #{:effect-set :file-of :source :callers :proposed :tier}
                     (= verb :action/move-form)
                     (conj :move/target :move/to-ns :requires :move/requirements)
                     (= verb :action/extract-effect-to-boundary)
                     (conj :requires)
                     (= verb :action/install-contract)
                     (disj :proposed :tier))
        candidates (cond-> candidates
                     (= verb :action/install-contract)
                     (conj :contract/target))
        missing  (into #{:related-memories}
                       (remove present)
                       candidates)]
    (cond-> {:pure-core-tier (or pure-core-tier default-pure-core-tier)
             :ctx/resolved   present
             :ctx/missing    missing}
      (:resolved? callees) (assoc :effect-set {qn effects})
      (seq file-map) (assoc :file-of file-map)
      (seq src-map)  (assoc :source src-map)
      (seq callers)  (assoc :callers {qn callers})
      (seq prop-map) (assoc :proposed prop-map)
      recipe         (assoc :lowered {qn (:patch recipe)})
      target          (assoc :move/target target)
      to-ns          (assoc :move/to-ns to-ns)
      (seq law-tier) (assoc :tier law-tier)
      (and (#{:action/move-form :action/extract-effect-to-boundary} verb)
           (:resolved? callees))
      (assoc :requires {qn requires})
      move-reqs      (assoc :move/requirements move-reqs)
      contract-tgt   (assoc :contract/target contract-tgt)
      (seq schemas)  (assoc :schemas {qn schemas}))))

(def ResolveReq
  "The `req` map `resolve-ctx` reads. Generates against a scope no index
   holds, so a generated request exercises the degrade-to-missing path
   without touching a real store."
  [:map
   [:qn [:string {:gen/elements ["covg.none/f" "covg.none/g"]}]]
   [:scope {:optional true} [:maybe [:string {:gen/elements ["covg-no-such-scope"]}]]]
   [:verb {:optional true} [:maybe [:enum :action/make-pure :action/rename-symbol
                                    :action/extract-effect-to-boundary]]]
   [:proposed {:optional true} [:maybe [:string {:gen/elements ["(defn f [] 1)"]}]]]
   [:new-name {:optional true} [:maybe [:string {:gen/elements ["h"]}]]]
   [:boundary-ns {:optional true} [:maybe [:string {:gen/elements ["covg.none.io"]}]]]
   [:boundary-body {:optional true} [:maybe [:string {:gen/elements ["(defn io! [] nil)"]}]]]
   [:pure-core-tier {:optional true} [:maybe [:int {:min 0 :max 3}]]]])

(m/=> resolve-ctx [:=> [:cat ResolveReq] ctxs/ctx-schema])
