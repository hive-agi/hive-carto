;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.patterns-test
  "Coverage for the named-pattern library — the saved house rules behind
   `patterns-list` / `patterns-run` and `q/patterns` / `q/pattern`
   (kanban [CARTO-QUERY] 20260615030251-150e076d).

   Structural runs go against a per-run temp project, never the real tree: a
   rule that counts this repository would change its answer every commit.

   The extension contracts (a new :kind is a new defmethod; a :detector pattern
   reaches its engine through the real registry, with a STUB entry rather than a
   with-redefs) are asserted directly — they are the reason the registry is
   shaped this way, and a schema cannot state them."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.handlers.patterns :as handler]
            [hive-carto.cartography.op-schemas :as op-schemas]
            [hive-carto.cartography.patterns.builtin :as builtin]
            [hive-carto.cartography.patterns.core :as pcore]
            [hive-carto.cartography.patterns.kinds :as kinds]
            [hive-carto.cartography.patterns.schema :as pschema]
            [hive-carto.cartography.q :as q]
            [hive-schemas.test :refer [deftrifecta-predicate]])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

;; =============================================================================
;; Fixture project
;; =============================================================================

(def ^:dynamic *project-root* nil)

(def ^:private leaky-src
  "A silent catch with a THREE-form body — unreachable by a positional pattern,
   which is the whole reason the library can express this rule."
  (str "(ns fix.leaky)\n"
       "(defn load-it [p]\n"
       "  (try (open p) (parse p) (close p)\n"
       "       (catch Exception e nil)))\n"))

(def ^:private clean-src
  (str "(ns fix.clean)\n"
       "(defn add [a b] (+ a b))\n"))

(def ^:private library-src
  "Lives under a patterns/ path, so its quoted template is a DEFINITION and the
   engine must not report it as a violation."
  (str "(ns fix.lib)\n"
       "(def rule '(try ?&body (catch Exception ?e nil)))\n"))

(defn- write-fixture!
  [root rel content]
  (let [f (io/file root rel)]
    (io/make-parents f)
    (spit f content)
    f))

(defn- temp-project-fixture
  [f]
  (let [dir (.toFile (Files/createTempDirectory
                      "patterns-test" (make-array FileAttribute 0)))]
    (try
      (write-fixture! dir "deps.edn" (pr-str {:paths ["src"]}))
      (write-fixture! dir "src/fix/leaky.clj" leaky-src)
      (write-fixture! dir "src/fix/clean.clj" clean-src)
      (write-fixture! dir "src/hive_carto/cartography/patterns/fix_lib.clj" library-src)
      (binding [*project-root* (.getPath dir)]
        (f))
      (finally
        (doseq [^java.io.File x (reverse (file-seq dir))]
          (.delete x))))))

(defn- restore-registry-fixture
  "The builtins are the only registrants, so a wipe plus a re-register restores
   the registry exactly — no snapshot needed."
  [f]
  (try (f)
       (finally
         (pcore/reset-registry!)
         (builtin/register-builtins!))))

(use-fixtures :each temp-project-fixture restore-registry-fixture)

;; =============================================================================
;; Registry
;; =============================================================================

(deftest register-and-lookup-round-trip
  (let [entry (pcore/register! :probe {:description "probe"
                                       :kind        :structural
                                       :patterns    ['(f ?x)]})]
    (testing "normalization fills :key, :name, :tags"
      (is (= :probe (:key entry)))
      (is (= "probe" (:name entry)))
      (is (= [] (:tags entry))))

    (testing "lookup by keyword, by string key, and by :name"
      (is (= entry (pcore/get-pattern :probe)))
      (is (= entry (pcore/get-pattern "probe"))))

    (testing "unregister removes it"
      (pcore/unregister! :probe)
      (is (nil? (pcore/get-pattern :probe))))))

(deftest malformed-entry-is-refused
  (testing "a missing :kind is a load-time error, not a runtime surprise"
    (is (thrown? clojure.lang.ExceptionInfo
                 (pcore/register! :bad {:description "no kind"})))))

(deftest listing-is-stable-and-projected
  (let [a (pcore/list-patterns)
        b (pcore/list-patterns)]
    (is (= a b) "listing order must not shuffle between calls")
    (is (= (sort (map :name a)) (map :name a)) "sorted by :name")
    (is (every? #(= #{:key :name :description :kind :tags} (set (keys %))) a)
        "the listing is a summary — no :patterns, no :detector")))

(deftest builtins-are-registered-and-conform
  ;; The builtin COUNT is a ratchet: ratchet-test/ratchet-builtin-count, run as
  ;; its own hard-red release step. Here: every builtin, however many, conforms.
  (is (seq builtin/builtins) "the builtin library is empty")
  (doseq [entry builtin/builtins]
    (is (pschema/valid-pattern? (pcore/get-pattern (:key entry)))
        (str (:key entry) " does not conform to schema/Pattern")))
  (testing "every detector-backed builtin names a detector that exists"
    (doseq [{:keys [key detector kind]} builtin/builtins
            :when (= :detector kind)]
      (is (some? (detectors/get-detector detector))
          (str key " delegates to unregistered detector " detector)))))

;; =============================================================================
;; :structural — over the fixture project
;; =============================================================================

(deftest structural-pattern-needs-the-segment-matcher
  (testing "the silent-catch rule finds a three-form body"
    (let [run (pcore/run-pattern :silent-catch {:scope *project-root*})]
      (is (= 1 (:count run)))
      (is (= :structural (:kind run)))
      (is (re-find #"leaky\.clj" (-> run :hits first :file)))
      (is (= :silent-catch (-> run :hits first :pattern))))))

(deftest self-definitions-are-excluded-and-counted
  (testing "a quoted template under patterns/ is a definition, not a violation"
    (let [run (pcore/run-pattern :silent-catch {:scope *project-root*})]
      (is (= 2 (:scanned run)) "both the violation and the definition matched")
      (is (= 1 (:excluded run)) "the definition was dropped")
      (is (= 1 (:count run)))
      (is (not-any? #(re-find #"fix_lib\.clj" (str (:file %))) (:hits run))))))

(deftest an-empty-structural-pattern-is-refused
  (pcore/register! :hollow {:description "no templates" :kind :structural})
  (is (thrown? clojure.lang.ExceptionInfo
               (pcore/run-pattern :hollow {:scope *project-root*}))))

(deftest unknown-pattern-throws-with-the-menu
  (let [e (try (pcore/run-pattern :no-such-rule {:scope *project-root*})
               (catch clojure.lang.ExceptionInfo ex ex))]
    (is (= ::pcore/unknown-pattern (:type (ex-data e))))
    (is (seq (:available (ex-data e))) "the error names what IS available")))

;; =============================================================================
;; DIP — a :detector pattern reaches its engine through the real registry
;; =============================================================================

(deftest detector-pattern-delegates-through-the-registry
  (let [seen (atom nil)]
    (detectors/register! :stub-detector
                         {:description "test stub"
                          :run-fn      (fn [params]
                                         (reset! seen params)
                                         [{:qn "fix.leaky/load-it" :file "leaky.clj"
                                           :line 2 :confidence 0.9}])})
    (try
      (pcore/register! :stub-rule {:description "delegates to the stub"
                                   :kind        :detector
                                   :detector    "stub-detector"})
      (let [run (pcore/run-pattern :stub-rule {:scope *project-root*})]
        (testing "the scope reaches the detector unmodified"
          (is (= *project-root* (:scope @seen))))
        (testing "hits are tagged with the rule and the engine that answered"
          (is (= 1 (:count run)))
          (is (= :stub-rule (-> run :hits first :pattern)))
          (is (= "stub-detector" (-> run :hits first :detector)))))
      (finally
        (detectors/unregister! :stub-detector)))))

;; =============================================================================
;; OCP — a new kind is a new method, never an edit to the registry
;; =============================================================================

(defmethod pcore/run-kind ::probe-kind
  [entry _opts]
  [{:file "synthetic" :qn (str (:key entry))}])

(deftest a-new-kind-needs-no-edit-to-core
  (pcore/register! :probe-kind-rule {:description "an out-of-tree engine"
                                     :kind        ::probe-kind})
  (let [run (pcore/run-pattern :probe-kind-rule {:scope *project-root*})]
    (is (= 1 (:count run)))
    (is (= "synthetic" (-> run :hits first :file)))))

(deftest a-kind-with-no-engine-says-so
  (pcore/register! :orphan-kind-rule {:description "no method"
                                      :kind        ::nobody-implements-this})
  (let [e (try (pcore/run-pattern :orphan-kind-rule {:scope *project-root*})
               (catch clojure.lang.ExceptionInfo ex ex))]
    (is (= ::pcore/unknown-kind (:type (ex-data e))))
    (is (seq (:known (ex-data e))) "the error names the kinds that DO have engines")))

;; =============================================================================
;; Dual-surface parity — the epic's acceptance condition
;; =============================================================================

(defn- parse-result
  "Read a handler's text payload back to data, whichever encoder was available."
  [{:keys [text]}]
  (if-let [read-str (common/try-resolve 'clojure.data.json/read-str)]
    (read-str text :key-fn keyword)
    (read-string text)))

(deftest repl-and-mcp-answer-identically
  (testing "patterns-list vs q/patterns"
    (let [mcp  (parse-result (handler/handle-patterns-list {}))
          repl (q/patterns)]
      (is (= (count repl) (:count mcp)))
      (is (= (mapv :name repl) (mapv :name (:patterns mcp))))))

  (testing "patterns-run vs q/pattern — same scope, same count"
    (let [repl (q/pattern :silent-catch {:scope *project-root*})
          mcp  (parse-result (handler/handle-patterns-run
                              {:pattern-key "silent-catch"
                               :scope       *project-root*}))]
      (is (= (:count repl) (:count mcp)))
      (is (= (:excluded repl) (:excluded mcp)))))

  (testing "q/shape with a keyword returns exactly the run's hits"
    (is (= (:hits (q/pattern :silent-catch {:scope *project-root*}))
           (q/shape :silent-catch {:scope *project-root*})))))

(deftest patterns-run-without-a-key-explains-itself
  (let [out (parse-result (handler/handle-patterns-run {:scope *project-root*}))]
    (is (:error out))
    (is (re-find #"silent-catch" (str (:error out)))
        "the refusal enumerates the available keys")))

(deftest truncation-is-declared-never-silent
  (let [out (parse-result (handler/handle-patterns-run
                           {:pattern-key "silent-catch"
                            :scope       *project-root*
                            :limit       0}))]
    (is (= 1 (:count out)) "the reported count stays the FULL count")))

;; =============================================================================
;; Wiring — a half-registered command is invisible until a server restart
;; =============================================================================

(deftest commands-route-in-tools
  (let [handlers @(requiring-resolve 'hive-carto.cartography.tools/handlers)]
    (doseq [cmd ["patterns-list" "patterns-run"]]
      (is (contains? handlers cmd) (str cmd " is not in the handlers map"))
      (is (ifn? (get handlers cmd))))))

(deftest op-schemas-advertise-the-commands
  (doseq [k [:carto/patterns-list-args :carto/patterns-run-args]]
    (is (contains? op-schemas/schemas k) (str k " missing from op-schemas")))

  (testing "the pattern-key param reaches the wire, described by us"
    (let [props (op-schemas/input-properties)]
      (is (contains? props :pattern-key)
          "a param absent from every op schema is never sent by a client")
      (is (re-find #"patterns-list enumerates them"
                   (str (:description (get props :pattern-key))))
          ":pattern-key is ours alone, so our description must be the advertised one")))

  (testing "shared params are copied byte-identically from an existing schema"
    ;; input-properties resolves each param across ALL op schemas and the LONGER
    ;; description wins globally. A shared param re-described here would rewrite
    ;; the docs every other command advertises, so the rule is: copy, never
    ;; reword. Asserted against the source we copied from, not against the
    ;; global winner — some third schema already carries a longer :scope blurb.
    (let [ours   (into {} (comp (filter vector?) (map (fn [[k opts & _]] [k opts])))
                       (get op-schemas/schemas :carto/patterns-run-args))
          detect (into {} (comp (filter vector?) (map (fn [[k opts & _]] [k opts])))
                       (get op-schemas/schemas :carto/carto-detect-args))]
      (doseq [p [:scope :limit]]
        (is (= (:description (get detect p))
               (:description (get ours p)))
            (str "patterns-run reworded the shared param " p
                 " — copy the existing description verbatim instead"))))))

;; =============================================================================
;; Value object — free coverage from the schema
;; =============================================================================

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta-predicate pattern-entry-conformance
  hive-carto.cartography.patterns.schema/valid-pattern?
  {:schema pschema/Pattern})

;; Keep the kinds ns loaded even when a linter cannot see the defmethod use.
(comment kinds/search-scope)
