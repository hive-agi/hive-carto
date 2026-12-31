(ns hive-carto.cartography.op-schemas-test
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.op-schemas :as ops]
            [hive-spi.schema.registry :as reg]
            [hive-spi.schema.derive :as der]
            [clojure.string :as str]
            [malli.core :as m]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(deftest self-installed-on-load
  (testing "requiring op-schemas registers its bundle into the spi registry"
    (is (contains? (reg/registered) :carto/search-args))))

(deftest install-uninstall-lifecycle
  (testing "uninstall! removes the bundle; install! restores it (idempotent)"
    (ops/uninstall!)
    (is (not (contains? (reg/registered) :carto/search-args)))
    (ops/install!)
    (is (contains? (reg/registered) :carto/search-args))
    (is (= (vec (keys ops/schemas)) (ops/install!)))))

(deftest registered-schema-drives-derivation
  (testing "the registered schema is usable through the derivation lever"
    (ops/install!)
    (let [op (der/compile-op :carto/search-args)]
      (testing "permissive :scopes tolerates blank/nil elements (handler oracle)"
        (is ((:validate op) {:scopes ["" "  " nil]})))
      (testing "invalid enum rejected with humanized explanation"
        (let [res ((:coerce->result op) {:visibility "banana"})]
          (is (= :parse/schema-violation (:error res)))
          (is (contains? (:explanation res) :visibility))))
      (testing "derived MCP inputSchema is a bare object at root"
        (is (= "object" (:type (der/input-schema :carto/search-args))))))))

(deftest input-properties-single-source
  (ops/install!)
  (testing "all carto op-schemas register on load"
    (is (contains? (reg/registered) :carto/qn-args))
    (is (contains? (reg/registered) :carto/search-args)))
  (testing "input-properties unions derived MCP props across all carto schemas"
    (let [props (ops/input-properties)]
      (is (every? #(contains? props %)
                  [:qn :function :scope :ns-pattern :name-pattern
                   :form-type :visibility :lang :limit :scopes])))))

(deftest handler-honoured-controls-are-advertised-not-dark
  (ops/install!)
  (testing "a control the handler already reads but no schema declares is DARK:
            input-properties is the single source of the tool inputSchema, so an
            undeclared param is undiscoverable to every MCP caller"
    (let [rewrite    (ops/command-input-properties "rewrite")
          write-form (ops/command-input-properties "write-form")
          union      (ops/input-properties)]
      (testing "rewrite advertises both iso-gate opt-outs handle-rewrite honours"
        (is (contains? rewrite :skip-verify?))
        (is (contains? rewrite :verify?))
        (is (every? #(contains? union %) [:skip-verify? :verify?])
            "and both survive the union that feeds the tool inputSchema"))
      (testing "write-form advertises the ns-spec-loss escape hatch it honours"
        (is (contains? write-form :allow-ns-spec-loss?))
        (is (contains? union :allow-ns-spec-loss?)))
      (testing "each control carries its own non-blank description"
        (doseq [param [:skip-verify? :verify? :allow-ns-spec-loss?]]
          (is (not (str/blank? (:description (get union param))))
              (str param " is documented, not merely present"))))
      (testing "the descriptions say what the control actually does"
        (is (str/includes? (:description (get union :skip-verify?)) "isomorphism")
            "skip-verify? names the gate it turns off")
        (is (str/includes? (:description (get union :verify?)) "skip-verify?")
            "verify? false points at its equivalent spelling")
        (is (str/includes? (:description (get union :allow-ns-spec-loss?)) ":require")
            "the hatch names the specs a lossy ns write would drop")
        (is (str/includes? (:description (get union :allow-ns-spec-loss?)) "ns-edit")
            "and points at the op that edits specs without retyping the form"))
      (testing "no competing :description — a param declared by two schemas with
                different text is reported as a conflict and logged at WARN"
        (let [conflicted (set (map :param (:conflicts (ops/input-properties*))))]
          (doseq [param [:skip-verify? :verify? :allow-ns-spec-loss?]]
            (is (not (contains? conflicted param))
                (str param " is declared once, so its doc text is unambiguous"))))))))

(deftest action-plan-verbosity-is-advertised-and-gated
  (ops/install!)
  (testing "handle-action-plan reads :verbosity (summary | diff | full); the
            schema must declare it, or the knob is dark to every MCP caller and
            an unknown value slips through the open map unchecked"
    (let [op (der/compile-op :carto/action-plan-args)]
      (testing "the three honoured values and nil/absent pass"
        (doseq [v ["summary" "diff" "full" nil]]
          (is ((:validate op) {:verbosity v}) (str (pr-str v) " is accepted")))
        (is ((:validate op) {:verb "make-pure"})))
      (testing "an unknown value is refused with a :verbosity explanation"
        (let [res ((:coerce->result op) {:verbosity "loud"})]
          (is (= :parse/schema-violation (:error res)))
          (is (contains? (:explanation res) :verbosity))))
      (testing "the derived inputSchema documents it"
        (let [prop (get-in (der/input-schema :carto/action-plan-args)
                           [:properties :verbosity])]
          (is (some? prop))
          (is (str/includes? (str (:description prop)) "diff-preview")))))))

(deftest new-controls-validate-in-the-shapes-their-handlers-accept
  (ops/install!)
  (testing "a gate stricter than the handler turns a working call into a rejection"
    (let [rewrite-ok?    (:validate (der/compile-op :carto/rewrite-args))
          write-form-ok? (:validate (der/compile-op :carto/write-form-args))
          rewrite-base   {:pattern "(swap! ?a (fn [_] ?e))" :to "(reset! ?a ?e)"}]
      (testing "iso-gate opt-outs: handle-rewrite reads \"true\"/\"false\" strings
                as well as booleans, so the schema must too"
        (is (rewrite-ok? (assoc rewrite-base :skip-verify? true)))
        (is (rewrite-ok? (assoc rewrite-base :skip-verify? "true")))
        (is (rewrite-ok? (assoc rewrite-base :verify? false)))
        (is (rewrite-ok? (assoc rewrite-base :verify? "false")))
        (is (rewrite-ok? rewrite-base) "both stay optional — absent keeps the gate on"))
      (testing "write-form accepts the declared ns-spec removal, and its absence"
        (is (write-form-ok? {:new-body "(ns a)" :allow-ns-spec-loss? true}))
        (is (write-form-ok? {:new-body "(ns a)"}))))))

(defn- param-entry
  "The [param props child] (or [param child]) entry `schema-form` declares for
   `param`, or nil when it declares none."
  [schema-form param]
  (some (fn [entry]
          (when (and (vector? entry) (= param (first entry))) entry))
        (rest schema-form)))

(defn- param-child
  "Malli child schema `schema-form` gates `param` with, or nil."
  [schema-form param]
  (some-> (param-entry schema-form param) last))

(defn- param-doc
  "The :description `schema-form` carries for `param`, or nil."
  [schema-form param]
  (let [props (second (param-entry schema-form param))]
    (when (map? props) (:description props))))

(defn- param-owners
  "{schema-key child-schema} for every op-schema declaring `param`."
  [param]
  (into (sorted-map)
        (keep (fn [[schema-key form]]
                (when-let [child (param-child form param)]
                  [schema-key child])))
        ops/schemas))

(defn- enum-values
  "Every :enum value reachable in a derived JSON-Schema fragment, including the
   :oneOf/:anyOf/:allOf branches malli emits for [:maybe [:enum ...]]."
  [fragment]
  (when (map? fragment)
    (concat (:enum fragment)
            (mapcat enum-values
                    (concat (:oneOf fragment) (:anyOf fragment) (:allOf fragment))))))

(defn- derived-shapes
  "Set of derived fragments for `param` across its owning schemas, :description
   stripped — one element means every owner constrains the value identically."
  [param]
  (into #{}
        (keep (fn [schema-key]
                (some-> (get (:properties (der/input-schema schema-key)) param)
                        (dissoc :description))))
        (sort (keys ops/schemas))))

(deftest published-enum-never-admits-a-value-an-owning-gate-rejects
  (ops/install!)
  (let [props (:properties (ops/input-properties*))]
    (testing "the merged tool inputSchema is one flat param set, so an enum it
              publishes is read as legal by EVERY command taking that param"
      (doseq [[param fragment] (sort-by key props)
              :let [values (seq (enum-values fragment))]
              :when values
              [schema-key child] (param-owners param)
              value values]
        (is (m/validate child value)
            (str param " advertises " (pr-str value) " which " schema-key
                 " rejects at the op boundary"))))
    (testing ":required-tier drops the value only recipe accepts"
      (is (= #{"structural" "malli" "typed" "generative" "proof"}
             (set (enum-values (:required-tier props)))))
      (is (not (m/validate (param-child (:carto/formula-args ops/schemas) :required-tier)
                           "none"))
          "formula's gate refuses none — publishing it was the type-level lie")
      (is (m/validate (param-child (:carto/recipe-args ops/schemas) :required-tier)
                      "none")
          "recipe still accepts it; the canonical description says so"))
    (testing ":mode publishes no enum — its five vocabularies do not intersect"
      (is (empty? (enum-values (:mode props))))
      (is (= 5 (count (param-owners :mode))))
      (doseq [fragment ["auto|full|minimal" "raw" "preview|apply|commit"
                        "greenfield|brownfield" "fast|moderate|full"]]
        (is (str/includes? (:description (:mode props)) fragment)
            (str "the description carries the per-command vocabulary " fragment))))))

(deftest a-shared-param-publishes-one-shape-and-declares-any-divergence
  (ops/install!)
  (let [props (:properties (ops/input-properties*))]
    (doseq [param (sort (keys props))
            :let [shapes (derived-shapes param)]
            :when (< 1 (count shapes))]
      (is (contains? ops/shared-param-fragments param)
          (str param "'s schemas constrain it differently and no canonical "
               "fragment says which constraint is safe to publish")))
    (testing "params whose schemas agree publish exactly the shape they agree on"
      (doseq [param (sort (keys props))
              :let [shapes (derived-shapes param)]
              :when (= 1 (count shapes))]
        (is (= (first shapes) (dissoc (get props param) :description))
            (str param " publishes the one derived shape"))))
    (testing "a declared fragment is published verbatim under its canonical text"
      (doseq [[param fragment] ops/shared-param-fragments]
        (is (= fragment (dissoc (get props param) :description))
            (str param " publishes its authored fragment"))
        (is (contains? ops/shared-param-docs param)
            (str param " declares a fragment but no canonical description"))
        (is (< 1 (count (derived-shapes param)))
            (str param " no longer diverges — the fragment entry is dead"))))))

(deftest canonical-docs-replace-the-longest-description-heuristic
  (ops/install!)
  (let [report (ops/input-properties*)
        props  (:properties report)]
    (doseq [[param text] (sort-by key ops/shared-param-docs)]
      (is (= text (:description (get props param)))
          (str param " publishes its canonical text verbatim"))
      (is (< 1 (count (param-owners param)))
          (str param " is declared by more than one schema (no dead entry)")))
    (testing ":qn keeps the capability the longest description omitted"
      (is (str/includes? (:description (:qn props)) "@path~fingerprint")
          "read-form / write-form / delete-form address forms structurally")
      (doseq [schema-key [:carto/read-form-args :carto/write-form-args
                          :carto/delete-form-args]]
        (is (str/includes? (param-doc (schema-key ops/schemas) :qn)
                           "@path~fingerprint")
            (str schema-key " is one of the ops that accepts it"))))
    (testing "every settled collision is settled by a canonical entry"
      (is (= [] (:conflicts report))
          "an unwaived, uncanonicalised collision must not ship")
      (is (seq (:canonicalized report)))
      (is (every? #(contains? ops/shared-param-docs %) (:canonicalized report))))))

(deftest snake-case-alias-inherits-its-sibling-description
  (testing "an undescribed snake_case alias takes its kebab sibling's text"
    (let [out (ops/inherit-alias-descriptions
               {:as-of {:description "Snapshot."} :as_of {:type "string"}})]
      (is (= "snake_case alias for :as-of. Snapshot."
             (get-in out [:as_of :description])))
      (is (= {:description "Snapshot."} (:as-of out)) "the sibling is untouched")))
  (testing "a trailing-underscore alias resolves to the ?-suffixed sibling"
    (let [out (ops/inherit-alias-descriptions
               {:preview? {:description "Dry run."} :preview_ {}
                :allow-failures? {:description "Keep failures."} :allow_failures {}})]
      (is (= "snake_case alias for :preview?. Dry run."
             (get-in out [:preview_ :description])))
      (is (= "snake_case alias for :allow-failures?. Keep failures."
             (get-in out [:allow_failures :description])))))
  (testing "a described alias keeps its own text"
    (let [in {:skip-qns {:description "Skip."} :skip_qns {:description "own"}}]
      (is (= in (ops/inherit-alias-descriptions in)))))
  (testing "no described sibling: the alias stays undescribed"
    (let [in {:entry_limit {} :entry-limit {}}]
      (is (= in (ops/inherit-alias-descriptions in)))))
  (testing "a description inside a oneOf branch counts as the sibling's"
    (is (= "snake_case alias for :x-y. Branch."
           (get-in (ops/inherit-alias-descriptions
                    {:x-y {:oneOf [{:type "string" :description "Branch."}]} :x_y {}})
                   [:x_y :description]))))
  (testing "the live merged schema: no alias is undescribed while its sibling is described"
    (let [{:keys [properties undescribed]} (ops/input-properties*)]
      (doseq [p [:as_of :preview_ :parallel_ :stop_on_error_]]
        (is (not (some #{p} undescribed)) (str p " inherits its sibling's text"))
        (is (str/starts-with? (:description (get properties p)) "snake_case alias for :"))))))

(deftest deliberately-divergent-params-stay-divergent
  (ops/install!)
  (let [report (ops/input-properties*)
        waived (set (keys ops/divergent-param-waivers))]
    (is (= [:name-pattern :ns-pattern :paths] (:waived report))
        "the waiver is what excludes them, not an accident of the merge")
    (is (empty? (filter waived (map :param (:conflicts report)))))
    (testing "each waived param really does read differently per command"
      (doseq [param waived]
        (is (< 1 (count (into #{} (keep #(param-doc % param)) (vals ops/schemas))))
            (str param " must keep more than one per-op reading"))
        (is (not (str/blank? (get ops/divergent-param-waivers param)))
            (str param "'s waiver states its reason"))))
    (testing "the merged text carries every reading, since it cannot pick one"
      (doseq [reading ["PREFIX" "SUBSTRING" "EXACT"]]
        (is (str/includes? (:ns-pattern ops/shared-param-docs) reading)))
      (doseq [reading ["EXACT" "LITERAL" "match-mode"]]
        (is (str/includes? (:name-pattern ops/shared-param-docs) reading))))))

(deftest input-properties-are-derived-once-per-registry-state
  (testing "an unchanged registry answers the SAME value, without re-deriving"
    (let [a (ops/input-properties*)
          b (ops/input-properties*)]
      (is (identical? a b))))
  (testing "a registration that changes the registry re-derives, to an equal value"
    (let [before (ops/input-properties*)
          k      :carto-test/cache-probe-args]
      (try
        (reg/register! k [:map [:probe :string]])
        (let [after (ops/input-properties*)]
          (is (not (identical? before after))
              "a new registry map must miss the cache")
          (is (= before after)
              "a schema outside the carto bundle adds no carto param"))
        (finally
          (reg/deregister-all! [k])))))
  (testing "install! re-registering the same forms is a cache hit"
    (let [a (ops/input-properties*)]
      (ops/install!)
      (is (identical? a (ops/input-properties*))))))