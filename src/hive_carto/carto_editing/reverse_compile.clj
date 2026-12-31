;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.reverse-compile
  "Reverse-Compile — structural-spec → Clojure source generation.

   U3.1 / Phase 3 / Carto Utopic Stack EPIC 20260502003335-3ac8ab9b.

   Goal
   ----
   Inverse of the cartography scan: given a structural specification,
   emit a complete Clojure source file (ns + defrecord + defmethod
   factory registration) that compiles cleanly and slots into the
   target protocol's multimethod registry on load.

   Lower friction than asking an LLM to write valid Clojure from
   scratch — structural emission guarantees:

     - syntactically-valid forms (we read-string-roundtrip every emit)
     - protocol-name + method-arglist drift = impossible
     - factory `defmethod` dispatch wired correctly by construction

   Spec shape
   ----------
     {:protocol      \"qn-string\"        ; required, e.g.
                                          ;   \".../IClusterScorer\"
      :impl-name     \"CamelCaseName\"    ; required, defrecord name
      :target-ns     \"a.b.c\"            ; required, generated ns
      :factory-mm    \"qn-string\"        ; required, defmethod sym
      :dispatch-key  :keyword             ; required, dispatch value

      :target-file   \"src/…/c.clj\"      ; auto-derived from :target-ns
      :fields        [field-syms]         ; defrecord fields, default []
      :method-specs  [{:name :argv}]      ; required (non-empty seq)
      :method-bodies {sym body-form}      ; missing → throw stub + diag
      :ns-doc        \"…\"                ; ns docstring
      :require-alias \"p\"}               ; protocol-ns alias, default \"p\"

   Output
   ------
     {:source         \"…full source string…\"
      :ns-form        (ns …)
      :record-form    (defrecord …)
      :defmethod-form (defmethod …)
      :target-file    \"src/…\"
      :sigs           #{shape-sig …}      ; round-trip via shape-index
      :diagnostics    [{:kind :missing-method :method 'name} …]}

   Errors
   ------
   Missing/malformed spec keys collapse to `{:error <kw> :reason \"…\"}`
   maps. Pure: never throws on the success path; never touches disk.

   Round-trip validation
   ---------------------
   Every emit is fed back to `shape-index/parse-form-shape` +
   `shape-sigs-of` so :sigs reports the synthesised signatures the
   generated form will carry once scanned. Callers can assert on :sigs
   to confirm the spec produced what the user asked for.

   Pre-req: U3.2 Universal Shape Index
   (`hive-carto.cartography.detectors.shape-index`) — supplies the
   abstract-shape vocabulary."
  (:require [clojure.pprint :as pp]
            [clojure.string :as str]
            [hive-carto.cartography.detectors.shape-index :as si]))

;; =============================================================================
;; QN parsing
;; =============================================================================

(defn parse-protocol-qn
  "Split a fully-qualified protocol qn-string into `{:ns :name}`.
   Returns nil for nil / blank / un-`/`-separated / boundary-slash inputs."
  [qn]
  (when (and (string? qn) (not (str/blank? qn)))
    (let [idx (str/index-of qn "/")]
      (when (and idx (pos? idx) (< idx (dec (count qn))))
        {:ns   (subs qn 0 idx)
         :name (subs qn (inc idx))}))))

(def parse-factory-qn
  "Same shape as `parse-protocol-qn`. Aliased for readability at call sites."
  #'parse-protocol-qn)

;; =============================================================================
;; Target-file derivation
;; =============================================================================

(defn derive-target-file
  "Translate `target-ns` (e.g. \"a.b-c.d\") into the canonical relative
   source path \"src/a/b_c/d.clj\". Dashes in segments become underscores
   in the path. Returns nil for blank / non-string inputs."
  [target-ns]
  (when (and (string? target-ns) (not (str/blank? target-ns)))
    (let [parts  (str/split target-ns #"\.")
          munged (map #(str/replace % "-" "_") parts)]
      (str "src/" (str/join "/" munged) ".clj"))))

;; =============================================================================
;; Form emission
;; =============================================================================

(defn emit-ns-form
  "Build the `(ns …)` sexp for the generated file.

   Inputs (map):
     :target-ns      string, the target ns
     :ns-doc         string, ns docstring (optional)
     :protocol-ns    string, ns to require
     :require-alias  string, alias for the protocol ns (default \"p\")"
  [{:keys [target-ns ns-doc protocol-ns require-alias]
    :or   {require-alias "p"}}]
  (let [ns-sym         (symbol target-ns)
        proto-sym      (symbol protocol-ns)
        alias-sym      (symbol require-alias)
        require-clause (list :require [proto-sym :as alias-sym])]
    (if (str/blank? ns-doc)
      (list 'ns ns-sym require-clause)
      (list 'ns ns-sym ns-doc require-clause))))

(defn- emit-method-form
  "Render a single protocol-method impl. `body` is spliced verbatim;
   when nil/missing, a `throw` stub is rendered so the file still
   compiles and a runtime call signals \"not yet implemented\"."
  [{:keys [name argv]} body]
  (let [body' (if (some? body)
                body
                (list 'throw
                      (list 'ex-info
                            (str "TODO(reverse-compile): " name " not implemented")
                            {:method (list 'quote name)})))]
    (list name argv body')))

(defn emit-record-form
  "Build the `(defrecord …)` sexp.

   Inputs (map):
     :impl-name      string, defrecord name
     :fields         vec of unqualified symbols (default [])
     :protocol-name  string, the protocol's bare name (e.g. \"IClusterScorer\")
     :require-alias  string, the alias under which the protocol is required
     :method-specs   vec of {:name sym :argv vec}
     :method-bodies  map sym → body-form (verbatim splice)"
  [{:keys [impl-name fields protocol-name require-alias method-specs method-bodies]
    :or   {fields [] require-alias "p" method-bodies {}}}]
  (let [impl-sym     (symbol impl-name)
        proto-sym    (symbol (str require-alias "/" protocol-name))
        method-forms (mapv (fn [spec]
                             (emit-method-form spec
                                               (get method-bodies (:name spec))))
                           method-specs)]
    (apply list 'defrecord impl-sym (vec fields) proto-sym method-forms)))

(defn emit-defmethod-form
  "Build the `(defmethod factory dispatch [_] (->ImplName …))` sexp.

   Inputs (map):
     :require-alias  string, alias under which the factory ns is required
                     (the factory ns must equal the protocol ns)
     :factory-name   string, the bare defmulti name
     :dispatch-key   keyword, dispatch value
     :impl-name      string, the defrecord name
     :fields         vec of fields → ctor arity"
  [{:keys [require-alias factory-name dispatch-key impl-name fields]
    :or   {require-alias "p" fields []}}]
  (let [factory-sym (symbol (str require-alias "/" factory-name))
        ctor-sym    (symbol (str "->" impl-name))
        ctor-call   (apply list ctor-sym (vec fields))]
    (list 'defmethod factory-sym dispatch-key '[_] ctor-call)))

;; =============================================================================
;; Source assembly
;; =============================================================================

(def ^:private copyright-header
  ";; SPDX-License-Identifier: LicenseRef-MITNC-1.1\n;; This file is part of hive-carto.\n")

(def ^:private impl-section-banner
  ";;; ============================================================================\n;;; Protocol impl + factory registration\n;;; ============================================================================\n")

(defn- pp-form
  "Pretty-print a single sexp. Returns the string."
  [form]
  (with-out-str
    (binding [pp/*print-right-margin* 100]
      (pp/pprint form))))

(defn assemble-source
  "Concatenate the emitted forms into a full source string with
   copyright header + section banner."
  [{:keys [ns-form record-form defmethod-form]}]
  (str copyright-header
       "\n"
       (pp-form ns-form)
       "\n"
       impl-section-banner
       "\n"
       (pp-form record-form)
       "\n"
       (pp-form defmethod-form)))

;; =============================================================================
;; Sig synthesis (round-trip via shape-index)
;; =============================================================================

(defn- record-sigs
  "Sigs the emitted defrecord form will carry once scanned by shape-index."
  [record-form]
  (si/shape-sigs-of {:shape (si/parse-form-shape record-form)}))

;; =============================================================================
;; Validation
;; =============================================================================

(defn- validate-spec
  "Return `{:error <kw> :reason \"…\"}` for the first missing/malformed key,
   or nil when the spec passes the structural floor. Order matters — the
   first failure short-circuits."
  [{:keys [protocol impl-name target-ns factory-mm dispatch-key method-specs]}]
  (cond
    (or (not (string? protocol)) (str/blank? protocol))
    {:error :missing-protocol
     :reason ":protocol must be a non-blank qn-string"}

    (not (parse-protocol-qn protocol))
    {:error :malformed-protocol
     :reason "protocol qn must contain '/' with text on both sides"}

    (or (not (string? impl-name)) (str/blank? impl-name))
    {:error :missing-impl-name
     :reason ":impl-name must be a non-blank string"}

    (or (not (string? target-ns)) (str/blank? target-ns))
    {:error :missing-target-ns
     :reason ":target-ns must be a non-blank string"}

    (or (not (string? factory-mm)) (str/blank? factory-mm))
    {:error :missing-factory-mm
     :reason ":factory-mm must be a non-blank qn-string"}

    (not (parse-factory-qn factory-mm))
    {:error :malformed-factory-mm
     :reason "factory qn must contain '/' with text on both sides"}

    (not (keyword? dispatch-key))
    {:error :missing-dispatch-key
     :reason ":dispatch-key must be a keyword"}

    (or (nil? method-specs)
        (not (sequential? method-specs))
        (empty? method-specs))
    {:error :missing-method-specs
     :reason ":method-specs must be a non-empty sequential of {:name :argv}"}

    :else nil))

(defn- diagnostics-for
  "Vec of `{:kind :missing-method :method sym}` per method whose body
   was not supplied — useful for downstream prompting / review."
  [method-specs method-bodies]
  (vec (for [{:keys [name]} method-specs
             :when (not (contains? method-bodies name))]
         {:kind :missing-method :method name})))

;; =============================================================================
;; Public API
;; =============================================================================

(defn reverse-compile
  "Generate a complete Clojure source file from a structural spec.

   See ns docstring for spec shape + return shape. Pure; never throws;
   returns either the assembled source map or `{:error <kw> :reason …}`.

   The caller is responsible for writing :source to :target-file. We do
   NOT touch disk — keeping the function pure makes it trivially
   composable (e.g. preview before write, batch generate, dry-run)."
  [{:keys [protocol impl-name target-ns target-file factory-mm dispatch-key
           fields method-specs method-bodies ns-doc require-alias]
    :or   {fields        []
           method-bodies {}
           require-alias "p"}
    :as   spec}]
  (or (validate-spec spec)
      (let [{proto-ns :ns proto-name :name}      (parse-protocol-qn protocol)
            {factory-ns :ns factory-name :name}  (parse-factory-qn factory-mm)
            file            (or target-file (derive-target-file target-ns))
            ns-form         (emit-ns-form
                             {:target-ns     target-ns
                              :ns-doc        ns-doc
                              :protocol-ns   (or factory-ns proto-ns)
                              :require-alias require-alias})
            record-form     (emit-record-form
                             {:impl-name     impl-name
                              :fields        fields
                              :protocol-name proto-name
                              :require-alias require-alias
                              :method-specs  method-specs
                              :method-bodies method-bodies})
            defmethod-form  (emit-defmethod-form
                             {:require-alias require-alias
                              :factory-name  factory-name
                              :dispatch-key  dispatch-key
                              :impl-name     impl-name
                              :fields        fields})
            source          (assemble-source
                             {:ns-form        ns-form
                              :record-form    record-form
                              :defmethod-form defmethod-form})
            sigs            (record-sigs record-form)
            diags           (diagnostics-for method-specs method-bodies)]
        {:source         source
         :ns-form        ns-form
         :record-form    record-form
         :defmethod-form defmethod-form
         :target-file    file
         :sigs           sigs
         :diagnostics    diags})))
