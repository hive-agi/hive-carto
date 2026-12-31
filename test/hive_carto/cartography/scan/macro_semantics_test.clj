(ns hive-carto.cartography.scan.macro-semantics-test
  "Grammar discovery for dependency macros, and the address rule that keeps a
   `:reference` form from stealing the address of the var it names."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-schemas.test :as hst]
            [hive-shape.fs.ops :as fs-ops]
            [hive-shape.parse.forms :as shape-forms]
            [hive-shape.parse.semantics :as shape-semantics]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-carto.cartography.scan.macro-semantics :as macro-semantics]
            [hive-carto.cartography.scan.macro-semantics.defaults :as defaults]
            [hive-carto.cartography.scan.macro-semantics.infer :as infer]
            [hive-carto.cartography.scan.macro-semantics.ports :as ports]
            [hive-carto.cartography.scan.macro-semantics.schema :as schema]
            [hive-carto.cartography.scan.macro-semantics.sources :as sources]))

;; =============================================================================
;; Stubs (DIP — every port substituted, no filesystem, no global registry)
;; =============================================================================

(defrecord StubSource [registrations]
  ports/IMacroGrammarSource
  (-grammars [_ _ctx] registrations))

(defrecord ThrowingSource []
  ports/IMacroGrammarSource
  (-grammars [_ _ctx] (throw (ex-info "source unavailable" {}))))

(defrecord AtomRegistry [state]
  ports/IGrammarRegistry
  (-registered [_ head] (get @state head))
  (-install! [_ head semantics] (swap! state assoc head semantics) semantics))

(defn- atom-registry [] (->AtomRegistry (atom {})))

(def ^:private reference-grammar
  {:type :=> :name-index 1 :name-style :symbol :address-style :reference})

(def ^:private qualified-grammar
  {:type :defstate :name-index 1 :name-style :symbol :address-style :qualified})

(defn- registration-of
  [head grammar origin]
  (infer/registration head grammar origin))

;; Restore the process-wide parse registry after every test: it is shared with
;; every other consumer in the image.
(defn- with-clean-parse-registry
  [f]
  (let [snapshot (shape-semantics/registrations)]
    (try
      (f)
      (finally
        (doseq [head (keys (shape-semantics/registrations))]
          (shape-semantics/unregister! head))
        (doseq [[head semantics] snapshot]
          (shape-semantics/register! head semantics {:replace? true}))))))

(use-fixtures :each with-clean-parse-registry)

;; =============================================================================
;; Inference
;; =============================================================================

(deftest naming-parameter-recognises-only-name-shaped-parameters
  (testing "parameters that name the form"
    (is (every? infer/naming-parameter?
                ["name" "sym" "symbol" "var" "subject"
                 "given-sym" "fn-sym" "fn-name" "mm-name" "var-name"])))
  (testing "parameters that do not"
    (is (not-any? infer/naming-parameter?
                  ["&" "body" "bindings" "opts" "value" "specs" "" nil 42]))))

(deftest arglist-grammar-follows-the-heads-own-spelling
  (testing "a non-def head REFERS to a definition made elsewhere"
    (is (= reference-grammar
           (infer/arglist->grammar 'malli.core/=> ["given-sym" "value"]))))
  (testing "a def-prefixed head INTRODUCES the name it is given"
    (is (= qualified-grammar
           (infer/arglist->grammar 'mount.core/defstate ["name" "&" "body"]))))
  (testing "a macro whose first parameter names nothing yields no grammar"
    (is (nil? (infer/arglist->grammar 'clojure.core.async/go ["&" "body"])))
    (is (nil? (infer/arglist->grammar 'clojure.core/with-open ["bindings" "&" "body"])))))

(deftest macro-source-yields-the-grammar-of-any-naming-arity
  (is (= reference-grammar
         (infer/macro-source->grammar
          'malli.core/=> "(defmacro => [given-sym value] `(do ~given-sym ~value))")))
  (testing "a later arity still counts"
    (is (some? (infer/macro-source->grammar
                'my.dsl/thing
                "(defmacro thing ([] nil) ([name & body] name))"))))
  (testing "no naming arity, no grammar"
    (is (nil? (infer/macro-source->grammar
               'my.dsl/quiet "(defmacro quiet [& body] nil)")))))

(deftest lint-as-projects-core-def-targets-only
  (let [out (infer/lint-as->registrations {'my.dsl/defroute 'clojure.core/defn
                                           'my.dsl/defrule  'schema.core/defn
                                           'my.dsl/nope     'clojure.core/inc}
                                          "cfg.edn")]
    (testing "a head linted as a core def head keeps its OWN name as the type"
      (is (= :defroute (get-in out ['my.dsl/defroute :grammar :type])))
      (is (= :qualified (get-in out ['my.dsl/defroute :grammar :address-style]))))
    (testing "the target is matched by short name, so schema.core/defn counts"
      (is (contains? out 'my.dsl/defrule)))
    (testing "a target that is not a def head contributes nothing"
      (is (not (contains? out 'my.dsl/nope))))))

(deftest dependency-entries-read-macro-entries-only
  (let [entries {"malli.core/=>"       {:tags ["form:defmacro" "file:malli.jar"]
                                        :content "(defmacro => [given-sym value] nil)"}
                 "malli.core/validate" {:tags ["form:defn"]
                                        :content "(defn validate [s v] true)"}
                 "acme.core/go"        {:tags ["form:defmacro"]
                                        :content "(defmacro go [& body] nil)"}}
        out     (infer/dependency-entries->registrations entries)]
    (is (= #{'malli.core/=>} (set (keys out))))
    (is (= :arglist (get-in out ['malli.core/=> :provenance :origin])))
    (is (= "malli.jar" (get-in out ['malli.core/=> :provenance :detail])))))

(deftest declared-defaults-are-well-formed
  (testing "the shipped table is non-empty and states the malli contract head"
    (is (seq defaults/declared-grammars))
    (is (contains? defaults/declared-grammars 'malli.core/=>)))
  (testing "every declared head is qualified and every grammar conforms"
    (is (every? namespace (keys defaults/declared-grammars)))
    (is (every? defaults/declared-grammar? (vals defaults/declared-grammars))))
  (testing "a function-schema head never claims the address of its subject"
    (is (= :reference (get-in defaults/declared-grammars ['malli.core/=> :address-style])))
    (is (= :reference (get-in defaults/declared-grammars
                              ['clojure.spec.alpha/fdef :address-style])))))

;; =============================================================================
;; Precedence + installation (ports stubbed)
;; =============================================================================

(deftest stronger-origin-wins-whichever-way-the-fold-runs
  (let [declared (registration-of 'a/b reference-grammar :declared)
        inferred (registration-of 'a/b qualified-grammar :arglist)]
    (is (= declared (get (infer/merge-registrations {'a/b inferred} {'a/b declared}) 'a/b)))
    (is (= declared (get (infer/merge-registrations {'a/b declared} {'a/b inferred}) 'a/b)))))

(deftest collect-folds-sources-and-survives-a-broken-one
  (let [srcs [(->StubSource {'a/b (registration-of 'a/b qualified-grammar :arglist)})
              (->ThrowingSource)
              (->StubSource {'a/b (registration-of 'a/b reference-grammar :declared)
                             'c/d (registration-of 'c/d qualified-grammar :project)})]
        out  (macro-semantics/collect srcs {})]
    (is (= #{'a/b 'c/d} (set (keys out))))
    (is (= :declared (get-in out ['a/b :provenance :origin])))))

(deftest install-never-takes-a-head-it-did-not-bind
  (let [registry (atom-registry)
        origins  (atom {})]
    (testing "a free head is taken"
      (is (= ['a/b] (:installed (macro-semantics/install!
                                 registry origins
                                 {'a/b (registration-of 'a/b qualified-grammar :arglist)})))))
    (testing "carto upgrades its own weaker binding"
      (is (= ['a/b] (:installed (macro-semantics/install!
                                 registry origins
                                 {'a/b (registration-of 'a/b reference-grammar :declared)}))))
      (is (= :declared (get @origins 'a/b))))
    (testing "and never downgrades it"
      (is (= ['a/b] (:skipped (macro-semantics/install!
                               registry origins
                               {'a/b (registration-of 'a/b qualified-grammar :arglist)})))))
    (testing "a head bound by anything else is left alone"
      (ports/-install! registry 'e/f :foreign-value)
      (is (= ['e/f] (:skipped (macro-semantics/install!
                               registry origins
                               {'e/f (registration-of 'e/f reference-grammar :declared)}))))
      (is (= :foreign-value (ports/-registered registry 'e/f))))))

(deftest register-for-scope-installs-through-injected-ports
  (let [registry (atom-registry)
        origins  (atom {})
        srcs     [(->StubSource {'malli.core/=> (registration-of 'malli.core/=> reference-grammar :declared)})]
        result   (macro-semantics/register-for-scope! srcs registry origins {:project-dir "/nowhere"})]
    (is (= ['malli.core/=>] (:installed result)))
    (is (some? (ports/-registered registry 'malli.core/=>)))))

;; =============================================================================
;; The address rule — what makes a contract addressable WITHOUT stealing the
;; address of the function it constrains.
;; =============================================================================

(def ^:private contract-after
  "(ns f (:require [malli.core :as m]))\n(defn baz [x] x)\n(m/=> baz [:=> [:cat :any] :any])\n")

(def ^:private contract-before
  "(ns f (:require [malli.core :as m]))\n(m/=> baz [:=> [:cat :any] :any])\n(defn baz [x] x)\n")

(defn- install-malli-grammar! []
  (shape-semantics/register! 'malli.core/=>
                             (infer/grammar->semantics reference-grammar)
                             {:replace? true}))

(deftest reference-form-is-addressable-and-leaves-the-subject-address-alone
  (install-malli-grammar!)
  (doseq [[label source] [["contract after the defn" contract-after]
                          ["contract before the defn" contract-before]]]
    (testing label
      (testing "the typed address resolves to the contract"
        (is (= :=> (:type (shape-forms/extract-form-by-name source "f/=>:baz")))))
      (testing "the bare address still resolves to the function"
        (is (= :defn (:type (shape-forms/extract-form-by-name source "f/baz"))))))))

(deftest reference-form-becomes-a-carto-entry-under-its-typed-qn
  (install-malli-grammar!)
  (let [forms (:forms (shape-forms/file-outline contract-after))
        qns   (mapv #(digest/form->qn "f" %) forms)]
    (is (= ["f/ns" "f/baz" "f/=>:baz"] qns))
    (testing "and carries the name of the var it constrains"
      (is (= "baz" (:name (last forms)))))))

(deftest without-a-grammar-the-contract-is-invisible
  (shape-semantics/unregister! 'malli.core/=>)
  (let [forms (:forms (shape-forms/file-outline contract-after))]
    (is (= [:ns :defn :other] (mapv :type forms)))
    (is (nil? (:name (last forms))))))

(deftest an-inferred-grammar-never-weakens-a-structurally-named-head
  (testing "heads the structural classifier already names INTRODUCE their name"
    (is (infer/introduces-name? 'clojure.core/ns))
    (is (infer/introduces-name? 'clojure.test/deftest))
    (is (infer/introduces-name? 'my.dsl/defthing)))
  (testing "and everything else only refers"
    (is (not (infer/introduces-name? 'malli.core/=>)))
    (is (not (infer/introduces-name? 'clojure.core/memfn))))
  (testing "so `ns` keeps the qualified address the structural path gives it"
    (is (= :qualified (:address-style
                       (infer/arglist->grammar 'clojure.core/ns ["name" "&" "references"])))))
  (testing "and the ns form is still reachable by its namespace name"
    (shape-semantics/register! 'clojure.core/ns
                               (infer/grammar->semantics
                                (infer/arglist->grammar 'clojure.core/ns ["name" "&" "references"]))
                               {:replace? true})
    (let [source "(ns my.app.lossy\n  \"Doc.\"\n  (:require [clojure.string :as str]))\n\n(defn alpha [x] (inc x))\n"]
      (is (= :ns (:type (shape-forms/extract-form-by-name source "my.app.lossy")))))))

(deftest a-reference-form-never-competes-for-the-bare-name
  (install-malli-grammar!)
  (let [file (doto (java.io.File/createTempFile "macro-semantics" ".clj") .deleteOnExit)]
    (spit file "(ns f (:require [malli.core :as m]))\n(defn baz [x] x)\n(m/=> baz [:=> [:cat :any] :any])\n")
    (let [found (fs-ops/read-all-forms-by-name {:file (.getAbsolutePath file) :qn "f/baz"})]
      (testing "the contract is not a candidate for the name it constrains"
        (is (= 1 (count (:forms found))))
        (is (= :defn (:type (first (:forms found))))))
      (testing "so a by-name edit is not refused as ambiguous"
        (is (nil? (fs-ops/ambiguous-form-guard {:file (.getAbsolutePath file)
                                                :qn "f/baz"
                                                :op "write-form"})))))))

;; =============================================================================
;; Schema-synthesized coverage
;; =============================================================================

(defn merge-registrations*
  "Uncurried trifecta subject over [current incoming]."
  [[current incoming]]
  (infer/merge-registrations current incoming))

(hst/deftrifecta-from-schema merge-registrations-tests
  hive-carto.cartography.scan.macro-semantics-test/merge-registrations*
  {:in  [:tuple schema/Registrations schema/Registrations]
   :out schema/Registrations
   :rel (fn [[current incoming] out]
          (and (= (set (keys out))
                  (into (set (keys current)) (keys incoming)))
               (every? (fn [[head registration]]
                         (= registration
                            (if (infer/stronger? (get incoming head) (get current head))
                              (get incoming head)
                              (get current head))))
                       out)))
   :num-tests 100
   :mutation false})

(hst/deftrifecta-predicate declared-grammar-tests
  hive-carto.cartography.scan.macro-semantics.defaults/declared-grammar?
  {:schema schema/MacroGrammar})
