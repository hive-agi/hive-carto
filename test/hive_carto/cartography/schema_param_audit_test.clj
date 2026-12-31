;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.schema-param-audit-test
  "Executable honesty audit for the consolidated Carto tool surface.

   Every per-command schema property must be consumed by its handler or route
   through a whole-params helper seam. JSON-safe aliases are compared by their
   canonical post-normalization key. The audit is source-only and store-free."
  (:require [clojure.main :as main]
            [clojure.pprint :as pprint]
            [clojure.repl :as repl]
            [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.op-schemas :as ops]
            [hive-carto.cartography.tools :as tools]
            [clojure.java.io :as io]))

(def ^:private destructive-controls
  "Params whose silent drop can turn a preview/refusal/rollback into a write or
   otherwise materially widen an operation. They receive a dedicated failure
   projection in addition to the general unread-param report."
  #{:all-files? :allow-failures? :apply? :dry-run? :force :i-mean-it
    :keep-on-disk :preview? :reload? :remove-source-if-unused?
    :rollback-on-load-fail? :skip-rescan? :verify-load?})

(def ^:private binding-heads
  '#{binding doseq dotimes for if-let if-some let loop when-first when-let
     when-some})

(def ^:private special-heads
  '#{and case catch cond cond-> cond->> do doto finally fn fn* if if-not let
     letfn loop new or quote recur set! some-> some->> throw try var when
     when-not while -> ->>})

(defn- canonical-param-key
  "Mirror handlers.common/normalize-params for one keyword: trailing underscore
   becomes ?, then remaining underscores become hyphens."
  [k]
  (let [n      (name k)
        n      (if (and (str/ends-with? n "_") (> (count n) 1))
                 (str (subs n 0 (dec (count n))) "?")
                 n)
        folded (str/replace n "_" "-")]
    (keyword (namespace k) folded)))

(defn- destructured-keys
  [binding-form]
  (if-not (map? binding-form)
    #{}
    (let [via-keys (map (comp canonical-param-key keyword name)
                        (concat (:keys binding-form)
                                (:strs binding-form)
                                (:syms binding-form)))
          explicit (keep (fn [[binding lookup]]
                           (when (and (not (#{:as :keys :or :strs :syms} binding))
                                      (keyword? lookup))
                             (canonical-param-key lookup)))
                         binding-form)]
      (into #{} (concat via-keys explicit)))))

(defn- defn-methods
  "defn/defn- form -> [{:args vector :body seq} ...]."
  [form]
  (let [[_ _ & tail] form
        tail (cond-> tail
               (string? (first tail)) rest
               (map? (first (if (string? (first tail)) (rest tail) tail))) rest)]
    (if (vector? (first tail))
      [{:args (first tail) :body (rest tail)}]
      (into []
            (keep (fn [arity]
                    (when (and (seq? arity) (vector? (first arity)))
                      {:args (first arity) :body (rest arity)})))
            tail))))

(defn- auto-keywords->plain
  "Make source-fn output readable outside its original ns. Only keyword token
   qualification changes; the audit does not inspect keyword namespaces."
  [source]
  (str/replace source
               #"::([A-Za-z0-9_.-]+/)?([A-Za-z0-9_.!?*+<>=-]+)"
               (fn [[_ alias-prefix short-name]]
                 (str ":" (or alias-prefix "") short-name))))

(defn- read-handler-form
  [handler-sym handler-ns]
  (let [source (binding [*ns* handler-ns]
                 (repl/source-fn handler-sym))]
    (when-not source
      (throw (ex-info "handler source unavailable" {:handler handler-sym})))
    (binding [*ns* handler-ns
              *read-eval* false]
      (read-string (auto-keywords->plain source)))))

(defn- handler-symbol
  [handler]
  ;; deref to a fixed point: a dispatch entry may be a var whose value is a
  ;; re-export var. The fn object's class names the ns that DEFINES it.
  (let [f (loop [x handler] (if (var? x) (recur @x) x))]
    (symbol (main/demunge (.getName (class f))))))

(defn- param-locals
  [binding-form]
  (cond
    (symbol? binding-form) #{binding-form}
    (map? binding-form)    (if-let [as (:as binding-form)] #{as} #{})
    :else                  #{}))

(defn- form-tree
  [forms]
  (tree-seq coll? seq forms))

(defn- binding-pairs
  [forms]
  (mapcat (fn [form]
            (when (and (seq? form)
                       (symbol? (first form))
                       (contains? binding-heads (symbol (name (first form))))
                       (vector? (second form)))
              (partition 2 (second form))))
          (form-tree forms)))

(defn- narrowing-expression?
  "True when expr intentionally projects/drops keys instead of routing a full
   params map. Its selected keys are counted separately as direct reads."
  [expr]
  (boolean
   (some (fn [form]
           (and (seq? form)
                (symbol? (first form))
                (#{"select-keys" "dissoc"} (name (first form)))))
         (form-tree expr))))

(defn- derived-param-locals
  "Fixed-point aliases of the params map introduced by let-style bindings.
   assoc/cond-> wrappers preserve the contract; select-keys/dissoc do not.
   A map binding contributes its :as alias."
  [body initial]
  (loop [locals initial]
    (let [more (into locals
                     (keep (fn [[binding expr]]
                             (when (and (not (narrowing-expression? expr))
                                        (some locals (form-tree expr)))
                               (cond
                                 (symbol? binding) binding
                                 (map? binding)    (:as binding)
                                 :else             nil))))
                     (binding-pairs body))]
      (if (= locals more) locals (recur more)))))

(defn- keyed-reads
  [body locals]
  (into #{}
        (mapcat
         (fn [form]
           (when (seq? form)
             (let [[head subject key-or-path] form
                   op (when (symbol? head) (name head))]
               (cond
                 (and (keyword? head) (contains? locals subject))
                 [(canonical-param-key head)]

                 (and (contains? #{"contains?" "find" "get" "update"} op)
                      (contains? locals subject)
                      (keyword? key-or-path))
                 [(canonical-param-key key-or-path)]

                 (and (= "get-in" op)
                      (contains? locals subject)
                      (vector? key-or-path)
                      (keyword? (first key-or-path)))
                 [(canonical-param-key (first key-or-path))]

                 (and (= "select-keys" op)
                      (contains? locals subject)
                      (vector? key-or-path))
                 (map canonical-param-key (filter keyword? key-or-path))

                 :else nil))))
         (form-tree body))))

(defn- nested-destructured-reads
  "Keys read by map-destructuring any expression that still carries a params
   local, e.g. `(let [{:keys [scope mode]} (normalize-params params)] ...)`."
  [body locals]
  (into #{}
        (mapcat (fn [[binding expr]]
                  (when (and (map? binding)
                             (not (narrowing-expression? expr))
                             (some locals (form-tree expr)))
                    (destructured-keys binding))))
        (binding-pairs body)))

(defn- core-or-special-call?
  [handler-ns head]
  (let [bare (symbol (name head))
        resolved (or (when handler-ns (ns-resolve handler-ns head))
                     (ns-resolve 'clojure.core bare))
        owner (some-> resolved meta :ns ns-name str)]
    (or (contains? special-heads bare)
        (= "clojure.core" owner)
        (some-> owner (str/starts-with? "clojure.")))))

(def ^:private max-hop-depth
  "Delegate hops followed before a chain is reported as an unresolved frontier."
  6)

(declare hop-contract)

(defn- delegate-calls
  "Calls passing a params local as a WHOLE argument, as
   {:head sym :arg-index n}. The index names which parameter of the callee
   becomes ITS params local."
  [body locals handler-ns]
  (into #{}
        (mapcat (fn [form]
                  (when (and (seq? form)
                             (symbol? (first form))
                             (not (core-or-special-call? handler-ns (first form))))
                    (keep-indexed (fn [i arg]
                                    (when (and (symbol? arg) (contains? locals arg))
                                      {:head (first form) :arg-index i}))
                                  (rest form)))))
        (form-tree body)))

(defn- auditable-var
  "The callee's var when this audit can read its source, else nil."
  [handler-ns head]
  (when-let [v (and handler-ns
                    (try (ns-resolve handler-ns head) (catch Exception _ nil)))]
    (when (var? v)
      (let [owner (some-> v meta :ns ns-name str)]
        (when (and owner (str/starts-with? owner "hive-carto.")) v)))))

(defn- ns-source-forms
  "Every top-level form of `ns-obj`'s source file, or nil when unreadable."
  [ns-obj]
  (try
    (let [path (-> (ns-name ns-obj) str (str/replace "-" "_") (str/replace "." "/"))
          res  (some (fn [ext] (io/resource (str path ext))) [".clj" ".cljc"])]
      (when res
        (with-open [rdr (java.io.PushbackReader.
                         (io/reader (java.io.StringReader.
                                     (auto-keywords->plain (slurp res)))))]
          (binding [*ns* ns-obj *read-eval* false]
            (doall (take-while #(not= ::eof %)
                               (repeatedly #(read {:eof ::eof :read-cond :allow} rdr))))))))
    (catch Throwable _ nil)))

(defn- arity-methods
  "A defn/defmethod tail -> [{:args vector :body seq} ...]."
  [tail]
  (if (vector? (first tail))
    [{:args (first tail) :body (rest tail)}]
    (into []
          (keep (fn [a] (when (and (seq? a) (vector? (first a)))
                          {:args (first a) :body (rest a)})))
          tail)))

(defn- defmethod-methods
  "Every `defmethod` body of multimethod `mm-name` in its defining ns."
  [ns-obj mm-name]
  (into []
        (comp (filter #(and (seq? %) (= 'defmethod (first %)) (symbol? (second %))
                            (= (name mm-name) (name (second %)))))
              (mapcat (fn [[_ _ _dispatch & tail]] (arity-methods tail))))
        (ns-source-forms ns-obj)))

(defn- callee-methods
  "Arity bodies to audit for a delegate var: a multimethod contributes every
   `defmethod`, an ordinary fn its own arities."
  [v]
  (let [m (meta v)]
    (if (instance? clojure.lang.MultiFn (try @v (catch Throwable _ nil)))
      (defmethod-methods (:ns m) (:name m))
      (some-> (try (read-handler-form (:name m) (:ns m)) (catch Throwable _ nil))
              defn-methods))))

(defn- method-contract
  "One arity's consumed keys, following delegate hops. `param-index` names the
   argument holding the params map. A narrower arity contributes nothing; a
   varargs head at or before the index is an unresolved frontier."
  [{:keys [args body]} handler-ns param-index ctx]
  (let [head-args (vec (take (inc param-index) args))]
    (cond
      (and (< (count args) (inc param-index)) (not (some #{'&} args)))
      {:consumed #{} :unresolved #{}}

      (some #{'&} head-args)
      {:consumed #{} :unresolved #{'?varargs}}

      :else
      (let [param-binding (nth args param-index)
            locals (derived-param-locals body (param-locals param-binding))
            direct (set/union (destructured-keys param-binding)
                              (nested-destructured-reads body locals)
                              (keyed-reads body locals))
            calls  (delegate-calls body locals handler-ns)]
        (if (or (empty? calls) (neg? (:depth ctx)))
          {:consumed direct
           :unresolved (into #{} (map (comp symbol str :head)) calls)}
          (let [hop (hop-contract calls handler-ns ctx)]
            {:consumed (set/union direct (:consumed hop))
             :unresolved (:unresolved hop)}))))))

(defn- methods-contract
  [methods handler-ns param-index ctx]
  (reduce (fn [acc method]
            (let [r (method-contract method handler-ns param-index ctx)]
              (-> acc
                  (update :consumed set/union (:consumed r))
                  (update :unresolved set/union (:unresolved r)))))
          {:consumed #{} :unresolved #{}}
          methods))

(defn- hop-contract
  "Union the consumed keys of every auditable delegate. `visited` is keyed on
   [qn arg-index]: a fn that re-dispatches to its own wider arity moves the
   params map to a different index, and that hop is the one carrying the keys."
  [calls handler-ns ctx]
  (reduce
   (fn [acc {:keys [head arg-index]}]
     (if-let [v (auditable-var handler-ns head)]
       (let [m    (meta v)
             sym  (symbol (str (ns-name (:ns m))) (str (:name m)))
             node [sym arg-index]]
         (if (contains? (:visited ctx) node)
           acc
           (if-let [methods (seq (callee-methods v))]
             (let [sub (methods-contract methods (:ns m) arg-index
                                         (-> ctx
                                             (update :visited conj node)
                                             (update :depth dec)))]
               (-> acc
                   (update :consumed set/union (:consumed sub))
                   (update :unresolved set/union (:unresolved sub))))
             (update acc :unresolved conj sym))))
       (update acc :unresolved conj (symbol (str head)))))
   {:consumed #{} :unresolved #{}}
   calls))

(defn- form-contract
  [handler-form handler-ns]
  (methods-contract (defn-methods handler-form) handler-ns 0
                    {:visited #{} :depth max-hop-depth}))

(def ^:private frontier-waivers
  "Commands whose delegate chain leaves the statically auditable region, each
   with the reason it is accepted. A waiver covers ORDINARY params only:
   `destructive-controls` are measured against the unwaived set, so no waiver
   can hide one. Every waived key must actually be unread — asserted by
   `frontier-waivers-carry-no-ghosts`."
  {"formula"
   {:params #{:bindings :facts :mode :smell :threshold}
    :reason (str "run-formula routes params through a Result pipeline "
                 "(validate -> decode -> validate-decoded) and reads the keys "
                 "off the unwrapped :ok payload via varargs helpers. Its "
                 "accepted key set is PROJECTED from :carto/formula-args, so "
                 "schema/handler divergence cannot be expressed there.")}

   "multi"
   {:params #{:concurrency :scope :stop-on-error? :select}
    :reason (str "all four are read past a protocol dispatch the walker "
                 "cannot follow — it reports multi.ports/execute and "
                 "ports/admits? as :unresolved and stops. Each is verified "
                 "read: :select in multi/step.clj (pulled off the merged "
                 "op-spec) and multi/project.clj (row projection); "
                 ":stop-on-error? by SequentialStrategy and :concurrency by "
                 "ParallelStrategy in multi/strategy.clj; :scope as a SHARED "
                 "DEFAULT merged under every op-spec in multi/step.clj, which "
                 "is the documented way a batch names its scope once.")}

   "carto_detect"
   {:params #{:min-loc :max-members}
    :reason (str "detector-specific params of the body-dup detector. The "
                 "handler passes the whole params map to "
                 "detect-cache/run-detector-cached, which looks the detector "
                 "up in the registry and calls its :run-fn through a var held "
                 "in an atom; the walker cannot follow that dispatch. Both are "
                 "read by detectors.body-dup/run-fn and pinned by "
                 "body-dup-test (min-loc 50 clusters nothing; max-members caps "
                 "the listed members and counts the rest under :more).")}

   "refactor-tx"
   {:params #{:allowed-removed-edges}
    :reason (str "read on the FOREIGN-tier branch by "
                 "handlers.foreign-tx/allowed-set. handle-refactor-tx hands "
                 "the whole params map to foreign-tx/refactor-tx, which "
                 "forwards it to run-ops! nested inside a map literal under "
                 ":params — the walker follows a whole-map argument but not "
                 "one buried in a constructed map, so the chain ends there. "
                 "The Clojure branch has no removed-edge concept, which is "
                 "why the key reads as unconsumed on this side. That it is "
                 "ADVERTISED at all is pinned separately by "
                 "iso-gate-declarations-the-handler-reads-are-advertised; "
                 "before 2026-09-04 it was absent from the schema and the MCP "
                 "boundary stripped it, making every edge-removing refactor "
                 "unreachable through the tool.")}})

(defn- audit-one
  [{:keys [command advertised handler-form handler-ns handler]}]
  (let [advertised (into #{} (map canonical-param-key) advertised)
        {:keys [consumed unresolved]} (form-contract handler-form handler-ns)
        unread  (set/difference advertised consumed)
        waived  (get-in frontier-waivers [command :params] #{})]
    {:command command
     :handler handler
     :advertised advertised
     :consumed consumed
     :unresolved unresolved
     :waived (set/intersection unread waived)
     :missing (set/difference unread waived)
     ;; measured against the UNWAIVED set: no waiver can hide a destructive drop
     :destructive-missing (set/intersection unread destructive-controls)}))

(defn- live-audit
  []
  (into []
        (keep (fn [[command handler]]
                (when-let [properties (ops/command-input-properties command)]
                  (let [sym (handler-symbol handler)
                        v   (requiring-resolve sym)]
                    (audit-one {:command command
                                :advertised (keys properties)
                                :handler sym
                                :handler-form (read-handler-form sym (some-> v meta :ns))
                                :handler-ns (some-> v meta :ns)})))))
        (sort-by key @#'tools/handlers)))

(defn- defect-report
  [rows]
  (with-out-str
    (pprint/pprint
     (mapv #(select-keys % [:command :handler :missing
                            :destructive-missing :waived :unresolved])
           rows))))

(deftest synthetic-unread-param-is-a-loud-defect
  (let [row (audit-one
             {:command "synthetic-write"
              :advertised #{:used :preview_}
              :handler 'synthetic/handle
              :handler-form '(defn handle [{:keys [used]}] used)})]
    (is (= #{:preview?} (:missing row)))
    (is (= #{:preview?} (:destructive-missing row))
        "a dropped preview alias is classified as destructive, not waived")))

(defn- ^{:clj-kondo/ignore [:unused-private-var]} probe-delegate
  "Fixture for the hop tests: a helper reading one key off a whole params map.
   Referenced from a QUOTED form the audit reads as data, so no caller is
   visible to the linter."
  [{:keys [beta]}]
  beta)

(defn- ^{:clj-kondo/ignore [:unused-private-var]} probe-multi-dispatch
  "Fixture for the hop tests: re-dispatch to a wider arity, moving the params
   map to a different argument index. Referenced from a QUOTED form the audit
   reads as data, so no caller is visible to the linter."
  ([params] (probe-multi-dispatch ::default nil params))
  ([_mode _extra {:keys [delta]}] delta))

(def ^:private probe-ns
  (find-ns 'hive-carto.cartography.schema-param-audit-test))

(deftest whole-map-helper-delegation-is-accounted
  (testing "a delegate's own reads are credited to the caller"
    (let [row (audit-one
               {:command "synthetic-delegation"
                :advertised #{:alpha :beta}
                :handler 'synthetic/handle
                :handler-ns probe-ns
                :handler-form '(defn handle [{:keys [alpha] :as params}]
                                 [alpha (probe-delegate params)])})]
      (is (= #{:alpha :beta} (:consumed row)))
      (is (empty? (:missing row)))))

  (testing "delegation does NOT credit the caller with keys nothing reads"
    (let [row (audit-one
               {:command "synthetic-delegation-gap"
                :advertised #{:alpha :beta :gamma}
                :handler 'synthetic/handle
                :handler-ns probe-ns
                :handler-form '(defn handle [{:keys [alpha] :as params}]
                                 [alpha (probe-delegate params)])})]
      (is (= #{:gamma} (:missing row))
          "an unread param behind a delegate was invisible while :delegated? waived it")))

  (testing "a destructive control behind a delegate is never waived"
    (let [row (audit-one
               {:command "synthetic-delegation-destructive"
                :advertised #{:beta :preview_}
                :handler 'synthetic/handle
                :handler-ns probe-ns
                :handler-form '(defn handle [params] (probe-delegate params))})]
      (is (= #{:preview?} (:destructive-missing row)))))

  (testing "a hop follows a re-dispatch that moves params to another arity"
    (let [row (audit-one
               {:command "synthetic-redispatch"
                :advertised #{:delta}
                :handler 'synthetic/handle
                :handler-ns probe-ns
                :handler-form '(defn handle [params] (probe-multi-dispatch params))})]
      (is (= #{:delta} (:consumed row)))
      (is (empty? (:missing row))))))

(deftest alias-canonicalization-matches-the-dispatch-boundary
  (doseq [advertised (keys (ops/input-properties))
          :let [canonical (canonical-param-key advertised)]
          :when (not= canonical advertised)]
    (is (= ::probe
           (get (common/normalize-params {advertised ::probe}) canonical))
        (str advertised " must fold to " canonical))))

(deftest every-advertised-property-belongs-to-a-handler-schema
  (let [commands (keys @#'tools/handlers)
        schema-keys (set (keep ops/command-schema-key commands))
        per-command (keep ops/command-input-properties commands)
        mapped (reduce set/union #{} (map (comp set keys) per-command))
        advertised (set (keys (ops/input-properties)))]
    (is (= (set (keys ops/schemas)) schema-keys)
        "every op-schema is owned by at least one dispatchable command")
    (is (= advertised mapped)
        "the per-command audit must cover the same union the MCP tool advertises")))

(deftest advertised-params-are-consumed-or-routed
  (let [rows (live-audit)
        defects (filterv (comp seq :missing) rows)
        unsafe (filterv (comp seq :destructive-missing) rows)]
    (testing "ordinary advertised params never disappear at a handler boundary"
      (is (empty? defects) (defect-report defects)))
    (testing "destructive controls have no waiver path"
      (is (empty? unsafe) (defect-report unsafe)))))

(deftest delegation-is-a-hop-not-an-exemption
  (let [rows (live-audit)
        with-params (remove (comp empty? :advertised) rows)
        blind (remove (comp seq :consumed) with-params)]
    (testing "a delegating handler is followed, never credited with everything"
      (is (empty? blind)
          (str "commands whose params are read by nothing the audit can see: "
               (pr-str (sort (map :command blind))))))
    (testing "the file-writing commands are inside the audit, not exempt from it"
      (let [writers #{"write-form" "refactor-tx" "rename-symbol" "raw-splice"
                      "extract-namespace" "extract-helper" "ns-edit" "rewrite"
                      "recipe" "delete-form" "scan" "scan-polyglot" "sync"}
            covered (into #{} (comp (filter #(contains? writers (:command %)))
                                    (filter (comp seq :consumed))
                                    (map :command))
                          rows)]
        (is (= writers (set/intersection writers covered))
            (str "file-writers with no observed param reads: "
                 (pr-str (sort (set/difference writers covered)))))))))

(deftest frontier-waivers-carry-no-ghosts
  (let [by-command (into {} (map (juxt :command identity)) (live-audit))]
    (doseq [[command {:keys [params reason]}] frontier-waivers]
      (testing command
        (is (contains? by-command command)
            "a waiver names a command that no longer exists")
        (is (and (string? reason) (seq reason))
            "every waiver states its reason")
        (when-let [row (get by-command command)]
          (is (= params (:waived row))
              (str "stale waiver: these keys are now read and must leave the "
                   "waiver -> " (pr-str (sort (set/difference params (:waived row)))))))))))

(deftest scan-polyglot-directory-is-read-not-dropped
  (testing "the shape that indexed the server's cwd when :directory was dropped"
    (let [hns        (find-ns 'hive-carto.cartography.handlers.polyglot)
          advertised (keys (ops/command-input-properties "scan-polyglot"))
          run        (fn [form] (audit-one {:command "scan-polyglot"
                                            :advertised advertised
                                            :handler 'probe
                                            :handler-ns hns
                                            :handler-form form}))
          ;; Both fixtures read :paths, as the real handler does — it is
          ;; advertised so the command can REFUSE it rather than drop it
          ;; silently. :directory is the discriminator under test here.
          dropping   '(defn handle-scan-polyglot [params]
                        (let [{:keys [scope mode binary analyzer paths]}
                              (common/normalize-params params)]
                          (if (seq paths)
                            (common/error-result "refused")
                            (leg/plan {:scope scope :routing :force :depth mode
                                       :binary binary :analyzer analyzer}))))
          honouring  '(defn handle-scan-polyglot [params]
                        (let [{:keys [scope directory mode binary analyzer paths]}
                              (common/normalize-params params)
                              target (or scope directory)]
                          (if (seq paths)
                            (common/error-result "refused")
                            (leg/plan {:scope target :routing :force :depth mode
                                       :binary binary :analyzer analyzer}))))]
      (is (= #{:directory} (:missing (run dropping)))
          "a param the handler never reads must be reported even though it delegates")
      (is (empty? (:missing (run honouring)))
          "and reading it must clear the report"))))

(deftest iso-gate-declarations-the-handler-reads-are-advertised
  ;; The REVERSE direction of every other audit in this namespace.
  ;;
  ;; The rest ask "is each advertised property consumed by a handler?", and
  ;; draw their universe from the schema. A param the handler READS and the
  ;; schema never declares is therefore absent from BOTH sides of those
  ;; comparisons and cannot fail them -- the blind-to-the-empty-case shape.
  ;;
  ;; Measured 2026-09-04: `foreign-tx/allowed-set` read :allowed-removed-edges
  ;; in two spellings while the schema advertised neither, so the MCP boundary
  ;; stripped it and NO edge-removing refactor could be declared through the
  ;; tool. Every suite here was green throughout, because a handler-side param
  ;; is not in any of their universes.
  (let [advertised (set (keys (ops/command-input-properties "refactor-tx")))]
    (doseq [k [:allowed-new-edges :allowed-removed-edges :allowed-missing-requires]]
      (testing (str k " reaches the handler")
        (is (contains? advertised k)
            (str k " is read on the refactor-tx path but not advertised. The"
                 " MCP boundary drops undeclared params, so the capability is"
                 " unreachable through the tool even though the code supports"
                 " it."))))))
