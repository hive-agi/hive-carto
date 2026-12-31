(ns hive-carto.cartography.capability-test
  "Capability-manifest conformance, wire shape, and describe behavior.

   Behaviour only. Every count asserted here is DERIVED from the live
   dispatcher; the conscious pins (command-floor, wire-property-floor,
   undescribed-ceiling, conflict-ceiling) are ratchets and live in
   hive-carto.cartography.ratchet-test, tagged ^:ratchet, run by the release
   workflow as their own hard-red step."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-addon.capability :as addon-cap]
            [hive-carto.cartography.capability :as capability]
            [hive-carto.cartography.op-schemas :as ops]
            [hive-carto.cartography.tools :as tools]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn- live-handlers []
  (var-get (ns-resolve 'hive-carto.cartography.tools 'handlers)))

(defn- live-command-count
  "Handlers plus the two dispatch branches outside them, `help` and `describe`.
   Derived, never pinned: a stale pin must not fail a behavioural test here,
   nor hide among the suite's tolerated failures."
  []
  (+ 2 (count (live-handlers))))

(defn- live-manifest []
  (capability/manifest (conj (keys (live-handlers)) "describe")))

(defn- describe-body [of]
  (let [params (cond-> {:command "describe"}
                 of (assoc :of of))]
    (json/read-str (:text (tools/handle-codebase-map params)) :key-fn keyword)))

(def ^:private describe-inputs
  {:catalog nil
   :declared "write-form"
   :space "write form"
   :underscore "write_form"
   :undeclared "ns"
   :unknown "nope"})

(defn describe-case [case]
  {:case case
   :body (describe-body (get describe-inputs case))})

(defn- required-param-names [body]
  (mapv :param (get-in body [:accepted :required])))

(defn describe-case-ok? [{case-id :case body :body}]
  (case case-id
    :catalog
    (and (map? (:commands body))
         (= (live-command-count) (get-in body [:coverage :total]))
         (string? (:next body)))

    (:declared :space :underscore)
    (and (= "capability/declared" (:status body))
         (= "write-form" (:command body))
         (= "carto/write-form-args" (:schema body))
         (= ["new-body"] (required-param-names body)))

    :undeclared
    (and (= "capability/undeclared" (:status body))
         (= "ns" (:command body))
         (str/includes? (:note body) "command=help"))

    :unknown
    (and (string? (:error body))
         (= (live-command-count) (:total body))
         (vector? (:declared body)))

    false))

(deftest describe-undeclared-carries-derived-params
  (testing "an undeclared command with an op-schema answers its own params"
    (let [body (describe-body "read-form")]
      (is (= "capability/undeclared" (:status body)))
      (is (map? (:params body)))
      (is (= (set (keys (ops/command-input-properties "read-form")))
             (set (keys (:params body)))))
      (is (str/includes? (:note body) ":params"))))
  (testing "the per-command params are far smaller than the advertised union"
    (is (< (* 10 (count (pr-str (:params (describe-body "read-form")))))
           (count (pr-str (:properties (get tools/tool-def :inputSchema))))))))

(deftest manifest-covers-every-dispatchable-command
  (let [handlers (live-handlers)
        manifest (live-manifest)
        expected (into #{"help" "describe"} (keys handlers))
        coverage (addon-cap/coverage manifest)]
    (is (addon-cap/valid-manifest? manifest))
    (is (= expected (:all-commands manifest)))
    (is (= (live-command-count) (:total coverage))
        "help and describe are the only dispatch branches outside handlers")))

(deftest advertised-wire-does-not-regress
  ;; The property-count FLOOR is a ratchet: ratchet-test/ratchet-wire-property-floor.
  (let [input-schema (get tools/tool-def :inputSchema)
        properties (:properties input-schema)
        command-enum (get-in properties ["command" :enum])
        envelope-keys (set (filter string? (keys properties)))
        derived-keys (remove string? (keys properties))]
    (is (= #{"command" "config" "goal" "timeout" "timeout-ms"}
           envelope-keys))
    (is (every? keyword? derived-keys))
    (is (= ["command"] (:required input-schema)))
    (is (= (:all-commands (live-manifest)) (set command-enum)))
    (is (= (live-command-count) (count command-enum))
        "the enum lists each dispatchable command exactly once")
    (is (contains? (set command-enum) "describe"))))

(deftest op-schema-description-report-is-deterministic
  ;; The undescribed and conflict CEILINGS are ratchets:
  ;; ratchet-test/ratchet-undescribed-ceiling and ratchet-conflict-ceiling.
  (let [report (ops/input-properties*)
        rebuilds (repeatedly 50 ops/input-properties*)]
    (is (every? keyword? (keys (:properties report))))
    (is (= [:name-pattern :ns-pattern :paths] (:waived report))
        "the declared waivers, and only those, are exempt from the ratchet")
    (is (every? #(= report %) rebuilds))))

(deftest wire-property-merge-is-deterministic
  ;; Conflict-freedom is a ratchet: ratchet-test/ratchet-conflict-ceiling.
  (let [report   (tools/wire-input-properties*)
        wire     (get-in tools/tool-def [:inputSchema :properties])
        envelope (select-keys wire ["command" "config" "goal" "timeout" "timeout-ms"])
        rebuilds (repeatedly 20 tools/wire-input-properties*)]
    (is (every? keyword? (keys (:properties report)))
        "derived params are keyword-keyed; only the envelope uses strings")
    (is (= wire (merge envelope (:properties report)))
        "tool-def publishes the hand-defined envelope plus exactly the merged
         derived properties — nothing reaches the wire outside the report")
    (is (every? #(= report %) rebuilds)
        "the detector fold walks sorted keys, not an unsorted atom")))

(deftest describe-has-four-explicit-result-shapes
  (doseq [case (keys describe-inputs)]
    (is (describe-case-ok? (describe-case case)) (name case)))
  (testing "separator aliases resolve to the exact declared contract"
    (let [declared (describe-body "write-form")]
      (is (= declared (describe-body "write form")))
      (is (= declared (describe-body "write_form")))))
  (testing "the JSON wire preserves the schema namespace"
    (is (= "carto/write-form-args" (:schema (describe-body "write-form"))))))

(deftrifecta describe-contract-property
  hive-carto.cartography.capability-test/describe-case
  {:gen           (gen/elements (vec (keys describe-inputs)))
   :pred          describe-case-ok?
   :property-type :pred
   :num-tests     100})

(def ^:private writing-commands
  "Commands that mutate files and therefore must DECLARE their capability:
   left undeclared, describe would report them as :effect/read."
  ["raw-splice" "write-form"])

(defn writing-command-effects
  "command -> the effect set `describe` publishes for it, plus its status."
  [command]
  (let [body (describe-body command)]
    {:status  (:status body)
     :schema  (:schema body)
     :effects (set (:effects body))}))

(defn- declares-write? [{:keys [status effects]}]
  (and (= "capability/declared" status)
       (contains? effects "effect/write")))

(deftrifecta writing-command-declares-write
  hive-carto.cartography.capability-test/writing-command-effects
  {:apply?        true
   :golden-path   "test/golden/capability/writing-command-effects.edn"
   :cases         {:raw-splice ["raw-splice"]
                   :write-form ["write-form"]}
   :gen           (gen/fmap vector (gen/elements writing-commands))
   :pred          declares-write?
   :property-type :pred-fn
   :num-tests     20
   :mutations     [["undeclared-read" (fn [_] {:status  "capability/undeclared"
                                               :schema  nil
                                               :effects #{"effect/read"}})]]})
