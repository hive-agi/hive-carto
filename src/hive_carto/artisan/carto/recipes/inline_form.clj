;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.recipes.inline-form
  "Recipe: inline-form — produces a CartoPatch that inlines a function's
   body at every call site, deletes the source defn, optionally prunes the
   now-unused source ns + requires across callers.

   Supports:
     - single-arity (the original AAMCP-F2b path)
     - multi-arity (AAMCP-F2b-v2b)
     - variadic (AAMCP-F2b-v2b)
     - cross-namespace symbol qualification + require injection (AAMCP-F2b-v2a)
     - LOUD failure on alias/refer/same-named-def collisions

   Pure — reads via queries/bridges, produces patch data only."
  (:require [clojure.string :as str]
            [rewrite-clj.zip :as z]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.artisan.carto.read :as queries]
            [hive-shape.fs.ops :as file-ops]
            [hive-carto.artisan.carto.plan.alias :as plan-alias]
            [hive-carto.artisan.carto.plan.ns-refs :as ns-refs]
            [hive-carto.artisan.carto.plan.resolve-qns :as resolve-qns]
            [hive-dsl.result :refer [rescue]]
            [hive-carto.artisan.carto.recipes.inline-form.classify :as classify]
            [hive-carto.artisan.carto.recipes.inline-form.rewrite :as rewrite]))

;; name/docstring/attr-map

(def parse-inlinable-defn
  "Validate `form-text` is an inlinable defn and extract its shape. Returns
   one of:

   - SINGLE fixed-arity (regression shape, preserved verbatim):
       {:short-name str :params [str] :body-text str}

   - MULTI-arity OR variadic (new shape):
       {:short-name str :arities [{:params [str] :body-text str :variadic? bool
                                   [:rest str]} ...]}

   - REFUSAL:
       {:error kw :reason str}  ;; LOUD reverse-report (honesty axiom).

   Refuses non-defn, destructured params, `:pre`/`:post` maps, empty bodies,
   self-recursion, and (post-extension) more than one variadic arity.

   Delegating alias: the implementation lives in
   `hive-carto.artisan.carto.recipes.inline-form.classify`."
  #'classify/parse-inlinable-defn)

(def inline-call-sites
  "Rewrite every call `(short-name args...)` in `caller-text` to its
   let-bound inline. Two signatures:

   - 4-arg (back-compat single fixed arity):
       (inline-call-sites caller-text short-name params body-text)

   - 3-arg (multi-arity / variadic):
       (inline-call-sites caller-text short-name arities)

   Returns `{:new-text str :rewrote n}` or `{:error kw :reason str}`.

   Delegating alias: the implementation lives in
   `hive-carto.artisan.carto.recipes.inline-form.rewrite`."
  #'rewrite/inline-call-sites)

;; ---------------------------------------------------------------------------
;; Cross-ns inline support (AAMCP-F2b-v2a)
;; ---------------------------------------------------------------------------

(defn- always-in-scope?
  "True when bare sym `s` always resolves identically in every namespace —
   a clojure.core var or a Clojure special form. Cross-ns inline never
   needs to qualify or require these."
  [s]
  (let [sym (rescue nil (symbol s))]
    (boolean
     (when sym
       (or (special-symbol? sym)
           (some? (ns-resolve (find-ns 'clojure.core) sym)))))))

(defn- java-class-name?
  "Heuristic: a bare token starting with an uppercase letter is a Java
   class reference (`Integer`, `Date`), not a var. Java classes are
   visible in every namespace via the default :import list."
  [s]
  (and (string? s)
       (pos? (count s))
       (Character/isUpperCase (.charAt s 0))))

(defn- tgt-fq->alias-map
  "Reverse a target ns-decl's alias index: fq-ns -> alias. Used to prefer
   an existing target alias over injecting a new require with a derived
   alias when source-ns already has a home in the target file."
  [tgt-alias-map]
  (into {}
        (keep (fn [[a {:keys [ns]}]] (when (and a ns) [ns a])))
        tgt-alias-map))

(defn- rewrite-body-cross-ns
  "Rewrite `body-text` so every free name resolves correctly when inlined
   into `target-ns`, accumulating the requires the target file must gain.
   PURE.

   Decision table (per token):

     bare sym in `param-set`                  -> keep (let-bound at callsite)
     bare sym in clojure.core / special-form  -> keep
     bare sym matching a Java class           -> keep
     bare sym in `source-defs`                -> qualify cross-ns:
       * `target-defs` has same short name    -> :collision-bare-def (LOUD)
       * target already aliases source-ns     -> rewrite as alias/sym
       * else inject require + rewrite under derived alias
     bare sym :refer'd in source              -> qualify with refer's fq-ns
       (collision rules mirror the same-ns case)
     qualified `alias/sym` (alias in source)  ->
       * target alias rebound to different fq -> :collision-alias-rebound (LOUD)
       * target alias same fq                 -> keep
       * target lacks alias                   -> inject require + keep verbatim
     qualified `full.ns/sym` (fq, with dots)  -> keep

   Returns:
     {:new-body str :requires #{{:ns fq :as alias}}}     on success
     {:error :cross-ns/collision :detail {:collisions [...]}}  any collision
     {:error :cross-ns/unreadable :detail {...}}         on parse failure"
  [body-text param-set source-ns source-defs source-ns-decl
   target-ns target-defs target-ns-decl]
  (let [param-set     (or param-set #{})
        src-alias-map (ns-refs/ns-decl->alias-map source-ns-decl)
        src-refer-map (ns-refs/ns-decl->refer-map source-ns-decl)
        tgt-alias-map (ns-refs/ns-decl->alias-map target-ns-decl)
        tgt-fq->alias (tgt-fq->alias-map tgt-alias-map)
        noise-ns      #{"clojure.core" "clj" "cljs"}
        reqs          (atom #{})
        collisions    (atom [])]
    (letfn [(handle-bare [tok]
              (let [s (name tok)]
                (cond
                  (contains? param-set s)        tok
                  (always-in-scope? s)           tok
                  (java-class-name? s)           tok

                  (contains? source-defs s)
                  (cond
                    (contains? target-defs s)
                    (do (swap! collisions conj
                               {:kind      :collision-bare-def
                                :name      s
                                :source-ns source-ns
                                :target-ns target-ns})
                        tok)

                    (contains? tgt-fq->alias source-ns)
                    (symbol (get tgt-fq->alias source-ns) s)

                    :else
                    (let [a (ns-refs/derive-alias source-ns)]
                      (swap! reqs conj {:ns source-ns :as a})
                      (symbol a s)))

                  (contains? src-refer-map s)
                  (let [fq (src-refer-map s)]
                    (cond
                      (contains? noise-ns fq) tok

                      (contains? target-defs s)
                      (do (swap! collisions conj
                                 {:kind      :collision-refer-def
                                  :name      s
                                  :fq-ns     fq
                                  :target-ns target-ns})
                          tok)

                      (contains? tgt-fq->alias fq)
                      (symbol (get tgt-fq->alias fq) s)

                      :else
                      (let [a (ns-refs/derive-alias fq)]
                        (swap! reqs conj {:ns fq :as a})
                        (symbol a s))))

                  :else tok)))

            (handle-qualified [tok]
              (let [prefix (namespace tok)
                    nm     (name tok)]
                (cond
                  (contains? noise-ns prefix) tok

                  (contains? src-alias-map prefix)
                  (let [src-fq   (:ns (src-alias-map prefix))
                        tgt-bind (get tgt-alias-map prefix)
                        tgt-fq   (:ns tgt-bind)]
                    (cond
                      (nil? tgt-bind)
                      (do (swap! reqs conj {:ns src-fq :as prefix})
                          tok)

                      (= src-fq tgt-fq) tok

                      :else
                      (do (swap! collisions conj
                                 {:kind      :collision-alias-rebound
                                  :alias     prefix
                                  :source-fq src-fq
                                  :target-fq tgt-fq
                                  :name      nm})
                          tok)))

                  :else tok)))

            (decide [tok]
              (cond
                (not (symbol? tok)) tok
                (namespace tok)     (handle-qualified tok)
                :else               (handle-bare tok)))]
      (rescue {:error :cross-ns/unreadable :detail {:body-text body-text}}
        (let [final-zloc
              (loop [zloc (z/of-string body-text)]
                (if (z/end? zloc)
                  zloc
                  (let [tok (rescue ::skip (z/sexpr zloc))]
                    (if (or (= tok ::skip) (not (symbol? tok)))
                      (recur (z/next zloc))
                      (let [replaced (decide tok)]
                        (if (= replaced tok)
                          (recur (z/next zloc))
                          (recur (z/next (z/replace zloc replaced)))))))))]
          (if (seq @collisions)
            {:error  :cross-ns/collision
             :detail {:collisions (vec @collisions)}}
            {:new-body (z/root-string final-zloc)
             :requires @reqs}))))))

(defn- rewrite-arities-cross-ns
  "Lift `rewrite-body-cross-ns` over the arities-vec. Each arity's body is
   rewritten against its own `:params` (plus `:rest` if variadic).
   Requires accumulate across arities. Bails LOUD on the first collision.

   Returns {:arities [...rewritten...] :requires #{...}} | {:error ...}."
  [arities source-ns source-defs source-ns-decl
   target-ns target-defs target-ns-decl]
  (loop [remaining arities
         done      []
         all-reqs  #{}]
    (if (empty? remaining)
      {:arities done :requires all-reqs}
      (let [a         (first remaining)
            param-set (cond-> (set (:params a))
                        (:variadic? a) (conj (:rest a)))
            r         (rewrite-body-cross-ns
                       (:body-text a) param-set
                       source-ns source-defs source-ns-decl
                       target-ns target-defs target-ns-decl)]
        (if (:error r)
          r
          (recur (rest remaining)
                 (conj done (assoc a :body-text (:new-body r)))
                 (into all-reqs (:requires r))))))))

(defn inline-form
  "Build a CartoPatch that inlines `qn` at every call site, then deletes its
   definition. PURE — reads KG edges, produces patch DATA, no disk writes.

   Behaviour-preserving for the guarded subset (see `parse-inlinable-defn`):
   each argument is `let`-bound so it is evaluated exactly once, in order.

   AAMCP-F2b-v2a: cross-ns callers are supported. When a caller lives in a
   different namespace from `qn`, every arity's body is rewritten so each
   free symbol resolves under the caller's ns — same-ns refs qualified via
   the source ns, source aliases re-bound via existing target aliases or
   injected as :patch/add-require ops. Genuine collisions (target-ns def
   with the same short name as a free ref, or a target alias bound to a
   different fq-ns) fail LOUD rather than silently producing a wrong patch.

   Returns `{:error ...}` for anything that cannot be proved safe.

   Strategy:
   1. Resolve + validate the defn; extract params + body text per arity.
   2. Snapshot source ns-decl + same-ns defs (cross-ns rewrite anchors).
   3. Discover callers (carto-callers, unioned over the qn's entry-ids).
   4. Per caller: same-ns uses arities verbatim; cross-ns rewrites every
      arity body + accumulates requires (LOUD-fail on collision).
   5. Replace call sites with the let-bound inline (arity-dispatched).
   6. Emit :patch/add-require per (target-file, require) pair.
   7. Append a delete-form for the definition. Compose."
  [{:keys [qn scope] :or {scope "hive-mcp"}}]
  (cond
    (str/blank? qn)
    {:error "qn is required (qualified name, e.g. \"my.ns/helper\")"}

    :else
    (let [[ns-name short-nm] (file-ops/parse-qn qn)]
      (if-not (and ns-name short-nm)
        {:error (str "qn must be qualified (ns/name): " qn)}

        (let [resolution (resolve-qns/resolve-qn qn scope)]
          (if (:error resolution)
            resolution

            (let [parsed (parse-inlinable-defn (:form-text resolution))]
              (if (:error parsed)
                {:error (str "cannot inline " qn ": " (name (:error parsed)))}

                (let [{:keys [short-name params body-text arities]} parsed
                      arities        (or arities
                                         [{:params     params
                                           :body-text  body-text
                                           :variadic?  false}])
                      source-file    (:file resolution)
                      source-ns-decl (ns-refs/parse-source-ns-decl source-file)
                      source-defs    (plan-alias/same-ns-def-names source-file)
                      caller-qns     (->> (queries/carto-callers {:qn qn :scope scope})
                                          (map :qn)
                                          distinct
                                          (remove #(= % qn)))
                      file-cache (atom {})
                      cache-of   (fn [file]
                                   (or (get @file-cache file)
                                       (let [entry {:ns-decl (ns-refs/parse-source-ns-decl file)
                                                    :defs    (plan-alias/same-ns-def-names file)}]
                                         (swap! file-cache assoc file entry)
                                         entry)))
                      result
                      (reduce
                       (fn [acc cqn]
                         (let [r (resolve-qns/resolve-qn cqn scope)]
                           (if (or (nil? r) (:error r) (not (:form-text r)))
                             acc
                             (let [caller-ns   (first (file-ops/parse-qn cqn))
                                   caller-file (:file r)
                                   cross?      (and caller-ns
                                                    (not= ns-name caller-ns))
                                   prep        (if-not cross?
                                                 {:arities arities :requires #{}}
                                                 (let [{:keys [ns-decl defs]} (cache-of caller-file)]
                                                   (rewrite-arities-cross-ns
                                                    arities
                                                    ns-name source-defs source-ns-decl
                                                    caller-ns defs ns-decl)))]
                               (cond
                                 (:error prep)
                                 (reduced
                                  {:error (str "cross-ns inline at " cqn
                                               " (" caller-ns " <- " ns-name "): "
                                               (pr-str (:detail prep)))})

                                 :else
                                 (let [res (inline-call-sites (:form-text r) short-name
                                                              (:arities prep))]
                                   (cond
                                     (:error res)
                                     (reduced {:error (str "inline at " cqn ": "
                                                           (name (:error res)))})

                                     (pos? (:rewrote res))
                                     (-> acc
                                         (update :replace-patches conj
                                                 (patch/carto-patch :patch/replace-form
                                                                    {:qn cqn :new-body (:new-text res)}))
                                         (update-in [:requires-by-file caller-file]
                                                    (fnil into #{}) (:requires prep)))

                                     :else acc)))))))
                       {:replace-patches []
                        :requires-by-file {}}
                       caller-qns)]
                  (if (and (map? result) (:error result))
                    result
                    (let [{:keys [replace-patches requires-by-file]} result
                          require-patches
                          (vec
                           (for [[file reqs] requires-by-file
                                 :let [taken (plan-alias/existing-aliases-in-file file)]
                                 req reqs
                                 :let [as (plan-alias/pick-non-colliding-alias (:as req) taken)]]
                             (patch/carto-patch :patch/add-require
                                                {:file file
                                                 :ns   (:ns req)
                                                 :as   as})))]
                      (apply patch/concat-patch
                             (concat replace-patches
                                     require-patches
                                     [(patch/carto-patch :patch/delete-form {:qn qn})])))))))))))))
