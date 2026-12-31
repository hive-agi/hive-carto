;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.rewrite
  "MCP handler for U1.3 Edit-Script DSL.

   Surfaces `hive-carto.carto-editing.rewrite/apply-edit-script!`
   under the codebase-map command `rewrite`. `:pattern` / `:to` arrive as
   Clojure source text (parsed by `pattern-source/parse-source-pattern`);
   `:guard` / `:ensure-require` as EDN strings, so JSON-only MCP clients can
   ship them across the wire."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.cartography.handlers.common
 :refer
 [text-result
  error-result
  coerce-string-vec
  parse-edn
  parse-seq-param
  truthy-param?
  falsey-param?
  iso-gate-opts]]
            [hive-carto.carto-editing.rewrite :as rw]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.cartography.handlers.foreign-rewrite :as foreign-rewrite]
            [hive-carto.cartography.pattern-source :as ps]))

;; =============================================================================
;; Param parsing
;; =============================================================================

(defn- parse-set
  "Coerce a guard set field — accepts vec/seq/set/string. Returns set or nil."
  [v]
  (cond
    (nil? v)    nil
    (set? v)    v
    (string? v) (let [parsed (parse-edn v)]
                  (if (set? parsed) parsed (set parsed)))
    (coll? v)   (set v)
    :else       (throw (ex-info "Cannot coerce to set" {:value v}))))

(defn- build-spec
  "Translate raw MCP params into the rewrite engine's spec shape.

   `:pattern` and `:to` are Clojure SOURCE TEXT (or forms from a Clojure
   caller), parsed here by `pattern-source/parse-source-pattern`: reader
   syntax stays explicit (`#(…)` a fn literal, `'k` a quote, `@x` a deref) and
   the engine renders it back verbatim; `#?`, `#=`, syntax-quote, `::kw` and
   several forms are refused with the reason. `:to` is pattern data, which is
   also what the per-form self-reference guard inspects; when it arrived as
   text, that text rides along as `:to-text` so the engine keeps the layout
   the caller wrote (line breaks, literals as written) at each site.

   `:skip-qns` is carried through verbatim: it names forms the caller declared
   off limits, and the engine enforces it per form. Dropping it here is how a
   skipped qn came back under `:hits` with a replacement count while the form
   was edited anyway."
  [{:keys [pattern to in-file paths ns-in ns-not-in ensure-require skip-qns]}]
  (let [pat       (ps/parse-source-pattern pattern)
        to-form   (ps/parse-source-pattern to)
        guard     (cond-> {}
                    ns-in     (assoc :ns-in     (parse-set ns-in))
                    ns-not-in (assoc :ns-not-in (parse-set ns-not-in)))
        ensure-rs (when ensure-require
                    (let [parsed (parse-edn ensure-require)]
                      (if (sequential? parsed) (vec parsed) [parsed])))
        skips     (when (seq skip-qns) (coerce-string-vec skip-qns))]
    (cond-> {:where (cond-> {:pattern pat}
                      (seq guard)            (assoc :guard guard)
                      (not (empty? paths))   (assoc :paths (coerce-string-vec paths))
                      (and (not (seq paths))
                           (not (str/blank? in-file)))
                      (assoc :in-file in-file))
             :to    to-form}
      (string? to)    (assoc :to-text to)
      (seq ensure-rs) (assoc :ensure-require ensure-rs)
      (seq skips)     (assoc :skip-qns skips))))

;; =============================================================================
;; Param validation — closed scoping contract
;; =============================================================================

(defn- present?
  "True when a param value is meaningfully supplied (non-nil/blank/empty)."
  [v]
  (cond
    (nil? v)    false
    (string? v) (not (str/blank? v))
    (coll? v)   (boolean (seq v))
    :else       true))

(def ^:private footgun-selector-keys
  "Keys callers reach for that are NOT rewrite selectors (valid: :paths/:in-file)."
  [:path :file :file_path])

(defn- footgun-param?
  "True when params carry a non-selector path key (:path/:file/:file_path)."
  [params]
  (boolean (some #(present? (get params %)) footgun-selector-keys)))

(defn- scoped?
  "True when params bound the walk to a file set via :paths or :in-file."
  [{:keys [paths in-file]}]
  (or (present? paths) (present? in-file)))

(defn- all-files-opt-in?
  "True when the caller explicitly opted into a whole-tree rewrite."
  [{:keys [all-files? all_files all_files?]}]
  (boolean (or all-files? all_files all_files?)))

(defn- scoping-error
  "Returns an error-result when the rewrite params do not name a bounded
   file scope, else nil.

   Valid file selectors: `:paths` (vec) and `:in-file` (glob). `:path`,
   `:file`, `:file_path` are not rewrite params. With no selector, a whole-tree
   walk requires an explicit `:all-files?` opt-in."
  [params]
  (cond
    (footgun-param? params)
    (error-result
     (str "rewrite has no :path/:file/:file_path param — valid file selectors "
          "are :paths (vec) or :in-file (glob). Offending keys: "
          (pr-str (select-keys params footgun-selector-keys))))

    (not (or (scoped? params) (all-files-opt-in? params)))
    (error-result
     (str "rewrite refuses to run unscoped (it would walk the whole tree). "
          "Pass :paths (vec), :in-file (glob), or :all-files? true to opt in."))

    :else nil))

;; =============================================================================
;; Output rendering
;; =============================================================================

(defn- render-file-result
  "Compact a file-result map for the MCP response (drop the patch payload —
   too big for the wire; the apply-result + hits convey what changed).

   `:skipped` and `:refused` ride along when a per-form guard fired, so a
   caller can see that its `:skip-qns` was honoured rather than inferring it
   from an absence."
  [r]
  (-> r
      (select-keys [:file :ns :hits :skipped :refused])))

(defn- render-result
  [{:keys [preview? file-results total-replacements files-with-hits files-scanned
           apply-result patch write-outcome explain]}]
  (cond-> {:command            "rewrite"
           :files-scanned      files-scanned
           :files-with-hits    files-with-hits
           :total-replacements total-replacements
           :file-results       (mapv render-file-result file-results)
           :ops                (count (patch/flatten-patch patch))}
    preview?      (assoc :preview? true)
    apply-result  (assoc :apply-result apply-result)
    write-outcome (assoc :writes write-outcome)
    explain       (assoc :explain explain)))

(defn- refused-site
  "One refused substitution site as text: form, file:line, reason, message."
  [{:keys [qn file line reason message]}]
  (str qn " in " file (when line (str ":" line)) " (" reason "): " message))

(defn- refused-error
  "Error-result for a plan a per-form guard, or a per-site substitution,
   refused. The run wrote nothing: refusal happens before the patch is applied,
   and one refused form or site refuses the whole run.

   A self-reference names the offending forms with the self-recursion it would
   create; a refused site (missing capture, a `#()` placeholder escaping its
   fn literal, a template rendering several forms) names its location, the
   engine's reason and message."
  [{:keys [error refused]}]
  (when (= :rewrite/refused error)
    (let [{self-refs true sites false}
          (group-by #(= :rewrite/self-reference (:reason %)) refused)]
      (error-result
       (str "rewrite REFUSED and wrote nothing"
            (when (seq self-refs)
              (str ": the :to template refers to the "
                   "very form it would replace, which substitutes a call to itself "
                   "(this is how a dynamic var became infinite self-recursion). "
                   "Offending form(s): "
                   (str/join ", " (map #(str (:qn %) " in " (:file %)) self-refs))
                   ". Rename the target, or name it in :skip-qns if it must be left alone"))
            (when (seq sites)
              (str (if (seq self-refs) ". Refused site(s): " ": refused site(s): ")
                   (str/join "; " (map refused-site sites))
                   ". Change the :to template, or name the form in :skip-qns"))
            ".")))))

(defn- nothing-written-error
  "Error-result for an APPLY that claimed replacements and wrote nothing:
   every targeted form spliced back byte-identical, so `:total-replacements`
   describes a substitution that never reached the disk. Nil when the run
   is honest, when it is a preview, or when the apply already failed."
  [{:keys [preview? total-replacements write-outcome]}]
  (when (and (not preview?)
             write-outcome
             (pos? (or total-replacements 0))
             (zero? (:forms-written write-outcome)))
    (error-result
     (str "rewrite matched " total-replacements " site(s) and wrote NOTHING. "
          "Every targeted form came back :unchanged? — the substituted text was "
          "byte-identical to what was already on disk, so no file changed ("
          (:forms-unchanged write-outcome) " op(s)). Unchanged: "
          (str/join ", " (map #(or (not-empty (str (:qn %))) (:file %))
                              (:unchanged write-outcome)))))))

;; =============================================================================
;; Iso-gate passthrough
;; =============================================================================

;; =============================================================================
;; Handler
;; =============================================================================

(defn handle-rewrite
  "Run a declarative edit-script across the project.

   Required params:
     :pattern   — Clojure source text (or a form) — pattern with ?vars / _ /
                  literals; `#(…)` matches only a fn literal
     :to        — Clojure source text (or a form) — substitution template; its
                  syntax decides what is emitted (`#(…)`, a list, a scalar)

   Filter params (at least one to bound the search):
     :paths     — vec of file/dir paths (absolute or project-relative)
     :in-file   — glob like \"*.clj\" (alternative to :paths)
     :ns-in     — set/vec of ns name strings (whitelist)
     :ns-not-in — set/vec of ns name strings (blacklist)

   Action params:
     :ensure-require — vec of {:ns string :as string-or-nil} or ns-symbols
     :preview?       — when true, return diff summary without disk writes
     :scope          — project-id for verify-isomorphism

   Isomorphism-gate params (apply mode only, and only with a :scope):
     :allowed-new-edges        — vec of {:from qn :to qn} declared call edges
     :allowed-missing-requires — vec of {:ns caller-ns :needs callee-ns} waivers
     :skip-verify? / :verify? false — run the transaction WITHOUT the gate, for
       a pure symbol substitution that cannot change the call graph (also the
       escape hatch when the stored graph is stale)

   Response: {:command :files-scanned :files-with-hits :total-replacements
              :file-results [{:file :ns :hits}] :ops count
              :apply-result {...}   ;; only when not :preview?
              :writes {:forms-written :forms-unchanged :unchanged}}

   `:total-replacements` counts what the PATTERN matched; `:writes` counts
   what reached the disk. An apply that matched sites and wrote none of them
   is an ERROR, not a success — see `nothing-written-error`.

   A request that names a FOREIGN language tier (`:lang`, a foreign `:qn`, or
   `:paths` a tier claims) runs on that tier: `:pattern` and `:to` are then
   snippets in that language with `__x` placeholders, and the result lands as
   the tier's gated transaction. `foreign-rewrite/rewrite` answers nil for
   every Clojure request, so that path is unchanged."
  [params0]
  (let [params (assoc params0 :preview?
                      (truthy-param? (:preview? params0) (:dry-run? params0)
                                     (:dry-run params0) (:dry_run params0)))
        {:keys [pattern to scope preview?]} params]
    (cond
      (or (nil? pattern) (and (string? pattern) (str/blank? pattern)))
      (error-result "Missing required param 'pattern'; pass :pattern, Clojure source text with ?vars for the holes (e.g. \"(swap! ?a (fn [_] ?expr))\"), and :to, the template that replaces it")

      (or (nil? to) (and (string? to) (str/blank? to)))
      (error-result "Missing required param 'to' (Clojure source text, e.g. \"(reset-vals! ?a ?expr)\")")

      :else
      (or
       (foreign-rewrite/rewrite params)
       (let [scoping-err (scoping-error params)]
         (if scoping-err
           scoping-err
           (let [parse-r (try {:ok (build-spec params)}
                              (catch Exception e {:err :parse-failed
                                                  :reason (ex-message e)}))]
             (if (= :parse-failed (:err parse-r))
               (error-result (str "Failed to parse 'pattern' or 'to' as Clojure source: "
                                  (:reason parse-r)))
               (let [spec (:ok parse-r)
                     opts (merge {:scope    scope
                                  :preview? (boolean preview?)
                                  :explain? (truthy-param? (:explain? params) (:explain params))}
                                 (iso-gate-opts params))
                     run-r (r/rescue
                            {:err :rewrite-failed}
                            {:ok (rw/apply-edit-script! spec opts)})]
                 (if (= :rewrite-failed (:err run-r))
                   (error-result "rewrite failed during apply-edit-script! — see server logs")
                   (let [res (:ok run-r)]
                     (or (refused-error res)
                         (nothing-written-error res)
                         (text-result (render-result res))))))))))))))
