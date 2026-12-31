(ns hive-carto.cartography.command-resolve
  "Separator- and prefix-insensitive resolution of carto subcommands.

   A command is a path of segments. `write-form`, `write_form`, `write form`,
   and `carto write form` all denote the same handler. Pure — no I/O."
  (:require [clojure.string :as str]))

(defn normalize-cmd
  "Tokenize a command into lowercase segments, splitting on any run of
   whitespace, underscore or hyphen. Returns a vector (possibly empty)."
  [cmd]
  (->> (str/split (str/lower-case (str cmd)) #"[-_\s]+")
       (remove str/blank?)
       vec))

(def ^:private implied-prefix-set #{"carto" "action"})
(def ^:private implied-prefix-order ["carto" "action"])

(defn candidate-keys
  "Ordered candidate token-paths for an incoming segment vector. Exact path
   first, then prefix-tolerant variants (drop a redundant leading group
   prefix, or add an implied one). First match wins, so an exact command can
   never be shadowed by a fallback."
  [segs]
  (when (seq segs)
    (let [drop-lead (when (implied-prefix-set (first segs)) (vec (rest segs)))
          add-lead  (map #(into [%] segs) implied-prefix-order)]
      (->> (concat [segs] (when drop-lead [drop-lead]) add-lead)
           (remove nil?)
           (remove empty?)
           distinct
           vec))))

(defn build-index
  "Canonical index: normalize(registered-key) -> registered-key. Throws on a
   normalization collision so two commands can never silently fold together."
  [handler-keys]
  (reduce (fn [idx k]
            (let [nk (normalize-cmd k)]
              (when-let [clash (get idx nk)]
                (throw (ex-info "carto command-key normalization collision"
                                {:a clash :b k :normalized nk})))
              (assoc idx nk k)))
          {} handler-keys))

(defn resolve-key
  "Resolve an incoming command string to a canonical registered key via
   `index` (from build-index), or nil. Pure."
  [index cmd]
  (some index (candidate-keys (normalize-cmd cmd))))

(defn canonical-forms
  "Human-facing composable forms (segments joined by space) for every
   registered key, sorted — for help/error rendering."
  [handler-keys]
  (->> handler-keys (map #(str/join " " (normalize-cmd %))) distinct sort vec))

(defn command-tree
  "Group canonical forms by FIRST segment: sorted {head [tail-or-nil ...]}.

   A single-segment command contributes a nil tail, so `scan` and
   `scan polyglot` share the head \"scan\" with tails [nil \"polyglot\"] —
   a bare command and a family prefix are the same token and must both
   survive the grouping."
  [handler-keys]
  (reduce (fn [acc form]
            (let [[head tail] (str/split form #" " 2)]
              (update acc head (fnil conj []) tail)))
          (sorted-map)
          (canonical-forms handler-keys)))

(defn render-command-tree
  "Render a command tree as one line per family:

     action: checkout, commit, head, log, plan, undo
     scan: (bare), polyglot
     auto

   A head whose only form is bare renders as the bare word. A head that is
   BOTH a command and a family prefix lists `(bare)` first, so the fact that
   the bare form exists is not lost to the grouping."
  [tree]
  (->> tree
       (map (fn [[head tails]]
              (let [subs  (sort (remove nil? tails))
                    bare? (some nil? tails)]
                (if (seq subs)
                  (str head ": " (str/join ", " (cond->> subs bare? (cons "(bare)"))))
                  head))))
       (str/join "\n")))
