(ns hive-carto.cartography.handlers.rename-verdict
  "The verdict half of a rename-symbol answer: what the apply, the source
   caller discovery and the heal together establish. Pure; the handler in
   `handlers.composites` does the IO and merges this map into its answer."
  (:require [clojure.string :as str]))

(defn- short-name
  "Name half of a qualified name; the whole string when it carries no `/`."
  [qn]
  (let [s (str qn)
        i (str/index-of s "/")]
    (if i (subs s (inc i)) s)))

(defn core-collision
  "A warning when the old or the new short name of a rename names a public
   clojure.core var, else nil.

   A stale caller of such a name does not throw: an unqualified reference left
   behind resolves to the core var instead, and the failure surfaces far from
   the rename (a `run!` helper returning nil into a destructuring bind)."
  [qn new-name]
  (let [core (ns-publics 'clojure.core)
        hits (filterv #(contains? core (symbol %))
                      (distinct [(short-name qn) (str new-name)]))]
    (when (seq hits)
      (str "'" (str/join "', '" hits) "' also names clojure.core/"
           (str/join ", clojure.core/" hits)
           ": an unqualified reference the rename misses resolves to the core var"
           " silently instead of failing to compile. Check every caller."))))

(defn rename-outcome
  "Verdict keys for a rename answer.

   `callers` nil means caller discovery from source could not run, so no file
   beyond the ones the patch touched was checked. That is not evidence of
   completeness: the answer is :ok? false with :caller-evidence :unavailable
   unless the caller passed :allow-unverified?. A surviving reference lists its
   file under :still-incomplete and is never ok."
  [{:keys [applied? callers heal scope qn new-name allow-unverified?]}]
  (let [unverified? (nil? callers)
        incomplete  (seq (:still-incomplete heal))
        warning     (core-collision qn new-name)
        ok?         (boolean (and applied?
                                  (not incomplete)
                                  (or (not unverified?) allow-unverified?)))]
    (cond-> {:ok? ok?}
      unverified?
      (assoc :caller-discovery :kg-only
             :caller-evidence  :unavailable
             :caveat (str "clj-kondo could not analyse " scope
                          "; only the files this patch touched were "
                          "checked for surviving references"))

      (and unverified? applied? (not allow-unverified?) (not incomplete))
      (assoc :error (str "Rename UNVERIFIED: caller discovery from source could not run for "
                         scope ", so callers outside the touched files were not checked."
                         " Re-run after `carto scan`, or pass :allow-unverified? true"
                         " to accept the rename as is."))

      (some? callers)
      (assoc :caller-discovery :source)

      (seq (:healed heal))
      (assoc :healed-files (:healed heal)
             :healed-note (str "KG caller discovery missed " (count (:healed heal))
                               " file(s); the surviving references were rewritten"))

      incomplete
      (assoc :still-incomplete (:still-incomplete heal)
             :error (str "Rename INCOMPLETE — the old name survives in "
                         (count (:still-incomplete heal))
                         " file(s) that could not be rewritten"))

      warning
      (assoc :warning warning))))
