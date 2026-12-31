;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipes.concurrency-scan
  "Scanner for the `raw-concurrency-to-hive-weave` recipe: find raw
   `future` / `pmap` / core.async `go` / `go-loop` sites and suggest the
   bounded hive-weave primitive that replaces each one.

   Hit shape matches the other code-defined recipes
   (`hive-shape.rewrite.try-catch/scan-file-for-try-catch`):

     [{:file str :line int :col int
       :old-body-str str
       :enclosing-fn str-or-nil
       :classification {:kind kw :confidence double :details map}
       :suggestion     {:new-body str-or-nil :confidence double
                        :kind kw :reason str}}]

   A nil `:new-body` marks a REVIEW-ONLY hit — the apply pipeline never
   rewrites it. Only the mechanical drop-ins (`pmap`, `go`, `go-loop`)
   carry a rewrite; every `future` kind is review-only, because the right
   replacement depends on whether the result is awaited, fanned out over a
   collection, or detached.

   `scan-source` is pure (string in, hits out). `scan-file` is the thin IO
   wrapper `recipes.core/run-recipe` dispatches to."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [rewrite-clj.zip :as z]
            [hive-shape.parse :as sparse]))

;; =============================================================================
;; Constants
;; =============================================================================

(def target-heads
  "Head symbol names (alias-stripped) that mark a raw-concurrency site."
  #{"future" "pmap"})

(def default-pmap-opts
  "Opts literal spliced into a generated `bounded-pmap` call. Mirrors
   `hive-weave.parallel/bounded-pmap`'s own defaults, stated explicitly so
   the rewritten call reads as a deliberate bound."
  "{:concurrency 4 :timeout-ms 10000}")

(def ^:private seq-heads
  "Sequence ops whose body spawning a `future` per item makes thread count
   grow with the collection."
  #{"map" "mapv" "for" "doseq" "keep" "repeatedly" "run!" "into" "filterv"
    "pmap" "reduce" "mapcat"})

(def ^:private facade-prefix
  "hive-weave's own namespaces are the legitimate base of the facade."
  "hive-weave.")

;; =============================================================================
;; Pure — zip helpers
;; =============================================================================

(defn head-name
  "Bare name of a list zloc's head symbol, alias stripped: `async/go` ->
   \"go\". nil when zloc is not a list headed by a symbol."
  [zloc]
  (when (and zloc (= :list (z/tag zloc)))
    (when-let [d (z/down zloc)]
      (let [s (r/rescue nil (z/sexpr d))]
        (when (symbol? s) (name s))))))

(defn- zloc-chain
  "zloc plus every ancestor, innermost first."
  [zloc]
  (->> (iterate z/up zloc) (take-while some?) vec))

(defn- ancestor-heads
  "Head names of each list ancestor of zloc, innermost first."
  [zloc]
  (->> (zloc-chain zloc) next (keep head-name) vec))

(defn- deref-wrapped?
  "True when zloc sits directly inside a reader `@` form."
  [zloc]
  (boolean (some-> zloc z/up z/tag (= :deref))))

(defn pmap-value-ref?
  "True when zloc is a bare `pmap` symbol used as a VALUE rather than
   called — `(if parallel pmap mapv)`. Not mechanically rewritable:
   bounded-pmap takes an opts map as its first argument."
  [zloc]
  (boolean
   (and zloc
        (= :token (z/tag zloc))
        (let [s (r/rescue nil (z/sexpr zloc))]
          (and (symbol? s) (= "pmap" (name s))))
        (not (identical? (z/node zloc)
                         (some-> zloc z/up z/down z/node))))))

(defn enclosing-fn-name
  "Name of the top-level `def*` form containing zloc, or nil."
  [zloc]
  (r/rescue nil
    (when-let [top (last (filter #(= :list (z/tag %)) (zloc-chain zloc)))]
      (let [d    (z/down top)
            head (when d (z/sexpr d))]
        (when (and (symbol? head) (str/starts-with? (name head) "def"))
          (some-> d z/right z/sexpr str))))))

;; =============================================================================
;; Pure — file-level gates
;; =============================================================================

(defn source-ns
  "The namespace `source-str` declares, as a string; nil when absent."
  [source-str]
  (sparse/source-ns source-str))

(defn facade-source?
  "True for hive-weave's own namespaces — never rewrite the facade into
   itself."
  [source-str]
  (boolean (some-> (source-ns source-str) (str/starts-with? facade-prefix))))

;; =============================================================================
;; Pure — classification
;; =============================================================================

(defn classify
  "Classify a raw-concurrency site from its head name plus context flags.
   Returns {:kind :confidence :details}, or nil for an unrecognised head.

   ctx: {:head str :deref-wrapped? bool :ancestors [str]}
   `head` is the list's head symbol name, or the pseudo-head
   \"pmap-value\" for a `pmap` passed around as a value."
  [{:keys [head deref-wrapped? ancestors]}]
  (case head
    "pmap"       {:kind :pmap :confidence 0.9 :details {}}
    "pmap-value" {:kind       :pmap-as-value
                  :confidence 0.6
                  :details    {:why "pmap handed around as a value — the unbounded pool is selected at runtime"}}
    "future"     (let [seq-op (first (filter seq-heads ancestors))]
                   (cond
                     deref-wrapped?
                     {:kind       :future-deref-inline
                      :confidence 0.7
                      :details    {:why "result is @-deref'd on the spot — an unbounded, untimed block"}}

                     seq-op
                     {:kind       :future-in-seq
                      :confidence 0.6
                      :details    {:why    "one future per item — thread count grows with the collection"
                                   :seq-op seq-op}}

                     :else
                     {:kind       :future-detached
                      :confidence 0.55
                      :details    {:why "detached future — no pool bound, no timeout, failure surfaces only on deref"}}))
    nil))

;; =============================================================================
;; Pure — suggestion
;; =============================================================================

(defn- replace-head
  "Source text of `zloc` with its head token swapped for `replacement`,
   body text preserved verbatim (comments and layout included). `insert`
   is spliced in right after the new head when non-nil."
  [zloc replacement insert]
  (r/rescue nil
    (let [s    (z/string zloc)
          head (z/string (z/down zloc))
          tail (subs s (inc (count head)))]
      (str "(" replacement (when insert (str " " insert)) tail))))

(defn suggest
  "Rewrite suggestion for a classified site.
   Returns {:new-body str-or-nil :confidence double :kind kw :reason str}.
   A nil :new-body is REVIEW-ONLY — the pipeline will not rewrite it."
  [{:keys [kind confidence]} zloc]
  (case kind
    :pmap
    {:new-body   (replace-head zloc "weave/bounded-pmap" default-pmap-opts)
     :confidence confidence
     :kind       kind
     :reason     "pmap's pool is unbounded and its chunking is invisible; bounded-pmap takes an explicit :concurrency and per-item :timeout-ms"}

    :pmap-as-value
    {:new-body   nil
     :confidence confidence
     :kind       kind
     :reason     "review: bounded-pmap's first argument is an opts map, so it cannot be swapped in positionally — bind (partial weave/bounded-pmap opts) instead"}

    :future-deref-inline
    {:new-body   nil
     :confidence confidence
     :kind       kind
     :reason     "review: wrap in (weave/safe-future {:timeout-ms N} …) and take the Result, or use (weave/with-pool-await pool {:timeout-ms N :fallback F} …) — a bare @ on a future blocks forever"}

    :future-in-seq
    {:new-body   nil
     :confidence confidence
     :kind       kind
     :reason     "review: collapse the whole sequence op into (weave/bounded-pmap opts f coll) or (weave/fan-out opts f coll) so concurrency is capped by opts, not by the collection's size"}

    :future-detached
    {:new-body   nil
     :confidence confidence
     :kind       kind
     :reason     "review: (weave/safe-future {:timeout-ms N} …) for a timed Result, (weave/bound-future …) when only binding conveyance is needed, or submit to a named pool via weave/submit!"}

    nil))

;; =============================================================================
;; Pure — scan
;; =============================================================================

(defn- hit-for
  "Build one hit map for a matched zloc, or nil when the site classifies
   to nothing."
  [file zloc]
  (let [head (or (head-name zloc)
                 (when (pmap-value-ref? zloc) "pmap-value"))]
    (when-let [cls (classify {:head           head
                              :deref-wrapped? (deref-wrapped? zloc)
                              :ancestors      (ancestor-heads zloc)})]
      (let [[line col] (z/position zloc)]
        (cond-> {:line           line
                 :col            col
                 :old-body-str   (z/string zloc)
                 :enclosing-fn   (enclosing-fn-name zloc)
                 :classification cls
                 :suggestion     (suggest cls zloc)}
          file (assoc :file file))))))

(defn scan-source
  "Pure: walk `source-str`, return a vec of hit maps for every raw
   `future` / `pmap` site, plus every `pmap` handed around as a value.

   Returns [] for hive-weave's own namespaces and for unparseable source.
   `:file` threads a path onto each hit. No IO."
  [source-str & {:keys [file]}]
  (if (facade-source? source-str)
    []
    (or (r/rescue
         []
         (let [hits (atom [])
               root (z/of-string* source-str {:track-position? true})]
           (z/postwalk
            root
            (fn [zloc] (or (contains? target-heads (head-name zloc))
                           (pmap-value-ref? zloc)))
            (fn [zloc]
              (when-let [h (hit-for file zloc)]
                (swap! hits conj h))
              zloc))
           @hits))
        [])))

;; =============================================================================
;; IO — file -> hits (recipes.core/run-recipe dispatch target)
;; =============================================================================

(defn scan-file
  "Read `file`, run `scan-source` over it.
   Input:  {:file str}
   Output: vec of hit maps, or {:error str} when unreadable."
  [{:keys [file]}]
  (if (str/blank? (str file))
    {:error "raw-concurrency scan-file: missing :file param"}
    (if-let [src (r/rescue nil (slurp file))]
      (scan-source src :file file)
      {:error (str "Unreadable file: " file)})))