;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.mallify.static.inference-test
  "Static contract inference, checked leave-one-out.

   The fixture is a self-contained source string, so the suite names no sibling
   checkout. Each function's own contract is withheld, the rest are kept, and
   the inferred contract is compared to the one that was withheld."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.action-algebra.contract :as contract]
            [hive-carto.candidate.mallify.static.facts :as facts]
            [hive-carto.cartography.source-forms :as source-forms]
            [hive-carto.candidate.mallify.static.lattice :as slat]
            [hive-carto.candidate.mallify.static.provider :as provider]
            [hive-carto.candidate.mallify.static.rules :as rules]
            [hive-logic.fixpoint :as fp]
            [hive-contracts.lattice :as lat]
            [hive-contracts.workflow.facts :as cfacts]
            [hive-carto.candidate.mallify.static.resolve :as resolve]
            [clojure.java.io :as io]
            [hive-carto.cartography.handlers.contract-density :as hcd]
            [malli.core :as m]))

(def ^:private fixture
  "(ns example.orders
     (:require [malli.core :as m]
               [example.schema :as schema]))

   (def open-statuses #{:pending :partial})

   (defn open?
     [order]
     (contains? open-statuses (:order/status order)))

   (defn lapsed?
     [order ^Date now]
     (boolean (when-let [d (:order/expires-at order)] (not= nil d))))

   (defn resolution
     [order now]
     (if (and (open? order) (not (lapsed? order now)))
       :applied
       :late))

   (defn chargeable?
     [order now]
     (and (= :pending (:order/status order))
          (not (lapsed? order now))))

   (defn summarise
     [{:keys [id] :as order} now]
     (if (open? order) :open :closed))

   (defn stale?
     ([order now] (stale? order now 0))
     ([order now window] (and (open? order) (lapsed? order now))))

   (m/=> open? [:=> [:cat schema/Order] :boolean])
   (m/=> lapsed? [:=> [:cat schema/Order schema/Instant] :boolean])
   (m/=> resolution [:=> [:cat schema/Order schema/Instant] [:enum :applied :late]])
   (m/=> chargeable? [:=> [:cat schema/Order schema/Instant] :boolean])")

(def ^:private code-facts
  (facts/facts 'example.orders (source-forms/read-forms fixture)))

(def ^:private declared
  (into {}
        (comp (filter #(= :fn/contract (first %))) (map (fn [[_ q s]] [q s])))
        code-facts))

(defn- leave-one-out
  [rule-set target]
  (let [seed (remove #(and (= :fn/contract (first %)) (= target (second %))) code-facts)]
    (get (:contracts (rules/infer rule-set seed)) target)))

(defn- qn [n] (symbol "example.orders" (str n)))

(deftest the-malli-lattice-is-a-lattice
  (testing "conformance is decided by hive-logic's laws, which know no malli"
    (let [samples [slat/bottom slat/top :int :string :boolean :map
                   [:enum :a] [:enum :b] [:enum :a :b]
                   'schema/Order [:or :int :string]
                   [:map [:a :int]] [:map [:a :string] [:b :int]]]]
      (is (= [] (lat/law-violations slat/malli-lattice samples)))
      (is (lat/conforming? slat/malli-lattice samples))))
  (testing "map entries merge through malli, and the merge is canonical"
    (is (= (lat/join slat/malli-lattice [:map [:a :int]] [:map [:a :string]])
           (lat/join slat/malli-lattice [:map [:a :string]] [:map [:a :int]])))
    (is (= [:map [:a [:or :int :string]]]
           (lat/join slat/malli-lattice [:map [:a :int]] [:map [:a :string]])))))

(deftest spec-conforms-the-parameter-syntax
  (testing "core.specs.alpha classifies bindings; malli stays the contract language"
    (is (= :local-symbol (first (facts/param-kind 'order))))
    (is (= :map-destructure (first (facts/param-kind '{:keys [a] :as o}))))
    (is (= :seq-destructure (first (facts/param-kind '[x y & z]))))
    (is (contains? code-facts [:fn/destructure (qn "summarise") 0 :map]))))

(deftest projects-the-declared-evidence-and-nothing-else
  (is (contains? code-facts [:fn/param (qn "resolution") 0 'order]))
  (is (contains? code-facts [:fn/hint (qn "lapsed?") 1 'Date]))
  (is (contains? code-facts [:code/call (qn "resolution") (qn "open?") 0 'order]))
  (is (contains? code-facts [:fn/return-tails (qn "resolution") 2]))
  (testing "a multi-arity defn contributes no parameter facts"
    (is (contains? code-facts [:fn/multi-arity (qn "stale?")]))
    (is (empty? (filter #(and (= :fn/param (first %)) (= (qn "stale?") (second %)))
                        code-facts)))))

(deftest code-facts-are-term-carrying-not-propositional
  (testing "every head is a QUALIFIED keyword, as hive-contracts' Fact requires"
    (is (every? #(qualified-keyword? (first %)) code-facts)))
  (testing "but the arguments carry terms that Fact excludes BY DESIGN"
    (let [contract-fact (first (filter #(= :fn/contract (first %)) code-facts))
          param-fact    (first (filter #(= :fn/param (first %)) code-facts))]
      (is (some? contract-fact))
      ;; GroundLiteral is [:or :keyword :string :boolean :int :double] and
      ;; excludes symbols, because there a symbol would denote a VARIABLE.
      ;; Here a symbol is a qualified name used as a constant, and an argument
      ;; may be a whole malli schema the rules read positionally.
      (is (vector? (nth contract-fact 2)) "carries a schema, not a scalar")
      (is (symbol? (nth param-fact 3)) "carries a symbol, not a scalar")
      (is (false? (cfacts/fact? contract-fact)))
      (is (false? (cfacts/fact? param-fact)))))
  (testing "so the two vocabularies share a head convention, nothing more"
    (is (true? (cfacts/fact? [:demo/ready true])))))

(deftest suggestive-mode-reproduces-a-withheld-contract
  (is (= '[:=> [:cat schema/Order schema/Instant] [:enum :applied :late]]
         (leave-one-out rules/suggestive-rules (qn "resolution"))))
  (is (= '[:=> [:cat schema/Order schema/Instant] :boolean]
         (leave-one-out rules/suggestive-rules (qn "chargeable?")))))

(deftest sound-mode-gets-returns-exactly-and-abstains-on-arguments
  (is (= '[:=> [:cat :any :any] [:enum :applied :late]]
         (leave-one-out rules/sound-rules (qn "resolution"))))
  (is (= '[:=> [:cat :any] :boolean]
         (leave-one-out rules/sound-rules (qn "open?"))))
  (testing "destructuring is sound evidence, so it survives in sound mode"
    (is (= '[:=> [:cat :map :any] [:enum :closed :open]]
           (leave-one-out rules/sound-rules (qn "summarise"))))))

(deftest a-multi-arity-function-abstains
  (is (nil? (leave-one-out rules/suggestive-rules (qn "stale?"))))
  (is (nil? (leave-one-out rules/sound-rules (qn "stale?")))))

(defn- weaker-or-equal?
  [got want]
  (and (= (count got) (count want))
       (slat/admits-all? (last got) (last want))
       (let [ga (rest (second got))
             wa (rest (second want))]
         (and (= (count ga) (count wa))
              (every? true? (map slat/admits-all? ga wa))))))

(deftest sound-inference-never-narrows-a-declared-contract
  (testing "the MALLIFY-W6 acceptance criterion, per function"
    (doseq [[target want] declared]
      (when-let [got (leave-one-out rules/sound-rules target)]
        (is (weaker-or-equal? got want)
            (str target " inferred " (pr-str got)
                 " which is not weaker-or-equal to " (pr-str want)))))))

(deftest every-premise-is-a-fact-that-was-present
  (let [fx (:fixpoint (rules/infer rules/suggestive-rules code-facts))]
    (doseq [[_ ds] (:fixpoint/derivations fx)
            d      ds
            p      (:derivation/premises d)]
      (is (contains? (:fixpoint/facts fx) p)
          (str "premise not in fact set: " (pr-str p))))))

(deftest a-derived-fact-traces-back-to-asserted-facts
  (let [seed (remove #(and (= :fn/contract (first %)) (= (qn "resolution") (second %)))
                     code-facts)
        fx   (:fixpoint (rules/infer rules/suggestive-rules seed))
        f    [:param/type (qn "resolution") 0 'schema/Order]]
    (is (fp/derived? fx f))
    (is (seq (fp/explain fx f)))
    (let [t (fp/trace fx f)]
      (is (= :derived (:source t)))
      (is (every? #(= :asserted (:source %)) (mapcat :premises (:via t)))))))

(deftest emitted-contracts-declare-static-provenance-and-cap-at-none
  (testing "rendering is contract/contract-form's job, not ours"
    (let [target (qn "resolution")
          form   (provider/emit target (leave-one-out rules/suggestive-rules target))
          props  (nth (nth form 2) 1)]
      (is (= 'malli.core/=> (first form)))
      (is (= 'resolution (second form)))
      (is (= :inferred-static (:provenance/kind props)))
      (is (= provider/source-id (:provenance/source props)))
      (is (contract/provenance? props))
      (is (= '[:cat schema/Order schema/Instant] (nth (nth form 2) 2)))))
  (testing "a schema that already carries properties round-trips"
    (let [target (qn "resolution")
          once   (provider/emit target (leave-one-out rules/suggestive-rules target))
          twice  (provider/emit target (nth once 2))]
      (is (= '[:cat schema/Order schema/Instant] (nth (nth twice 2) 2)))
      (is (= :inferred-static (:provenance/kind (nth (nth twice 2) 1))))))
  (testing "static evidence discharges nothing on its own"
    (is (= :none (get contract/max-discharge-tier :inferred-static)))))

(deftest the-port-refuses-a-non-source-rather-than-reflecting
  (is (= :mallify.static/not-a-schema-source
         (:error (provider/schemas {:not "a source"})))))

(def ^:private guarded-src
  "(ns demo.pre)
   (defn tag [k]
     {:pre [(keyword? k)]}
     :tagged)
   (defn boxed [x]
     {:pre [(instance? String x)]}
     :boxed)
   (defn loose [k]
     {:pre [(other.ns/keyword? k)]}
     :tagged)
   (defn ret-map [] {:a 1})")

(defn- guarded-facts []
  (facts/facts 'demo.pre (source-forms/read-forms guarded-src)))

(deftest a-pre-assertion-is-sound-evidence-about-an-argument
  (testing "the position sound mode otherwise has almost no evidence for"
    (let [cs (:contracts (rules/infer rules/sound-rules (guarded-facts)))]
      (is (= '[:=> [:cat :keyword] [:enum :tagged]] (get cs 'demo.pre/tag))
          "a :pre predicate types the argument, not just the return")))
  (testing "(instance? C x) is the same evidence a ^C hint carries"
    (is (contains? (guarded-facts) [:fn/hint 'demo.pre/boxed 0 'String]))
    (is (= '[:=> [:cat :string] [:enum :boxed]]
           (get (:contracts (rules/infer rules/sound-rules (guarded-facts))) 'demo.pre/boxed)))))

(deftest a-foreign-predicate-never-binds-to-the-core-table
  (testing "other.ns/keyword? is not clojure.core/keyword?"
    (is (empty? (filter #(and (= :fn/precondition (first %)) (= 'demo.pre/loose (second %)))
                        (guarded-facts))))
    (is (= '[:=> [:cat :any] [:enum :tagged]]
           (get (:contracts (rules/infer rules/sound-rules (guarded-facts))) 'demo.pre/loose)))))

(deftest a-body-that-is-only-a-map-is-a-return-value-not-a-condition-map
  (let [fs (guarded-facts)]
    (is (contains? fs [:fn/returns-literal 'demo.pre/ret-map 0 :map]))
    (is (empty? (filter #(and (= :fn/precondition (first %)) (= 'demo.pre/ret-map (second %))) fs)))))

(deftest every-assembled-schema-is-a-schema-malli-accepts
  (testing "a bare :vector is a child-error, so a vector literal must not emit one"
    (let [fs (facts/facts 'demo.coll
                          (source-forms/read-forms
                           "(ns demo.coll)
                            (defn pair [a b] [a b])
                            (defn tagset [x] #{:a})"))
          cs (:contracts (rules/infer rules/sound-rules fs))]
      (is (seq cs))
      (doseq [[qn schema] cs]
        (is (some? (m/schema schema)) (str qn " assembled a schema malli rejects"))))))

(deftest a-branch-that-can-fall-through-returns-nil-too
  (testing "MALLIFY-NIL: omitting the implicit nil made the return type too NARROW,
            which instrumenting 79 installed contracts caught as invalid-output"
    (let [cs (:contracts
              (rules/infer rules/sound-rules
                           (facts/facts 'demo
                                        (source-forms/read-forms
                                         "(ns demo)
                                          (defn w   [x] (when x [1 2]))
                                          (defn wl  [x] (when-let [y (seq x)] :got))
                                          (defn i   [x] (if x [1 2]))
                                          (defn c   [x] (cond (pos? x) :pos (neg? x) :neg))"))))]
      (is (= '[:or :nil [:vector :any]] (last (get cs 'demo/w)))  "when falls through")
      (is (= '[:or :nil [:enum :got]]   (last (get cs 'demo/wl))) "when-let falls through")
      (is (= '[:or :nil [:vector :any]] (last (get cs 'demo/i)))  "if without else falls through")
      (is (= '[:or :nil [:enum :neg :pos]] (last (get cs 'demo/c))) "cond without :else falls through")))
  (testing "a branch that CANNOT fall through gains no spurious nil"
    (let [cs (:contracts
              (rules/infer rules/sound-rules
                           (facts/facts 'demo
                                        (source-forms/read-forms
                                         "(ns demo)
                                          (defn ie [x] (if x [1] [2]))
                                          (defn ce [x] (cond (pos? x) :pos :else :non-pos))"))))]
      (is (= '[:vector :any] (last (get cs 'demo/ie))))
      (is (= '[:enum :non-pos :pos] (last (get cs 'demo/ce)))))))

(deftest a-qualified-call-never-binds-to-a-same-named-local-def
  (testing "a call head is RESOLVED, not name-matched"
    (let [src "(ns shadow.demo (:require [clojure.string :as str]))
               (defn join [xs] :joined)
               (defn build [xs] (str/join xs))"
          fs  (facts/facts 'shadow.demo (source-forms/read-forms src))
          cs  (:contracts (rules/infer rules/sound-rules fs))]
      (is (empty? (filter #(= :fn/returns-call (first %)) fs))
          "str/join leaves the namespace, so it yields no return premise")
      (is (nil? (get cs 'shadow.demo/build))
          "build abstains instead of inheriting the unrelated local join's return")
      (is (= [:=> [:cat :any] [:enum :joined]] (get cs 'shadow.demo/join))
          "while the local join is still inferred from its own literal"))))

(deftest a-contract-propagates-across-a-namespace-boundary
  (testing "a contract declared in one namespace types a caller in another"
    (let [core    "(ns cross.core (:require [malli.core :as m]))
                   (defn parse-id [s] :parsed)
                   (m/=> parse-id [:=> [:cat :string] [:enum :parsed]])"
          api     "(ns cross.api (:require [cross.core :as core]))
                   (defn handle [s] (core/parse-id s))"
          fc      (source-forms/read-forms core)
          fa      (source-forms/read-forms api)
          defined (into (facts/defined-qns 'cross.core fc)
                        (facts/defined-qns 'cross.api fa))
          all     (into (facts/facts 'cross.core fc (resolve/source-resolver core defined))
                        (facts/facts 'cross.api fa (resolve/source-resolver api defined)))
          cs      (:contracts (rules/infer rules/sound-rules all))]
      (is (contains? all '[:fn/returns-call cross.api/handle 0 cross.core/parse-id])
          "the call crossing the boundary is a premise")
      (is (= [:=> [:cat :any] [:enum :parsed]] (get cs 'cross.api/handle))
          "and the callee's declared return flows into the caller"))))

(deftest the-resolver-admits-only-indexed-qns
  (let [defined #{"r.demo/local" "clojure.string/join" "other.ns/helper"}
        r       (resolve/source-resolver
                 "(ns r.demo (:require [clojure.string :as str] [other.ns :refer [helper]]))"
                 defined)]
    (testing "an alias resolves to the namespace it names"
      (is (= 'clojure.string/join (resolve/callee r 'str/join))))
    (testing "a fully-qualified head resolves as written"
      (is (= 'clojure.string/join (resolve/callee r 'clojure.string/join))))
    (testing "a bare head resolves within its own namespace"
      (is (= 'r.demo/local (resolve/callee r 'local))))
    (testing "a referred head resolves to the namespace it came from"
      (is (= 'other.ns/helper (resolve/callee r 'helper))))
    (testing "a head naming nothing indexed is a miss, never a false edge"
      (is (nil? (resolve/callee r 'nope/nada)))
      (is (nil? (resolve/callee r 'undefined-local))))))

(defn- with-temp-src
  "Write `source` as one file in a fresh directory and call `f` with its path."
  [source f]
  (let [dir  (.toFile (java.nio.file.Files/createTempDirectory
                       "density" (make-array java.nio.file.attribute.FileAttribute 0)))
        file (io/file dir "demo.clj")]
    (spit file source)
    (try (f (.getAbsolutePath dir))
         (finally (.delete file) (.delete dir)))))

(deftest the-inferable-layer-answers-from-the-static-sweep
  (with-temp-src
    "(ns density.demo)\n(defn flag? [x] (= x 1))\n(defn opaque [x] (mystery x))\n"
    (fn [root]
      (let [f (provider/inferable-fn [root])]
        (testing "a qn the sweep assembles a contract for is inferable"
          (is (true? (f 'density.demo/flag?))))
        (testing "a qn it abstains on is not"
          (is (false? (f 'density.demo/opaque))))))))

(deftest the-density-scan-observes-inferability-only-when-asked
  (with-temp-src
    "(ns density.demo2)\n(defn flag? [x] (= x 1))\n"
    (fn [root]
      (let [off (hcd/density-payload {:paths [root] :with-callers? false})
            on  (hcd/density-payload {:paths [root] :with-callers? false
                                      :with-inferable? true})]
        (testing "left off, the layer is UNOBSERVED rather than negative"
          (is (false? (:inferable-observed? off)))
          (is (seq (:density/queue off)))
          (is (every? nil? (map :density/inferable? (:density/queue off)))))
        (testing "opted in, every queued row carries a verdict"
          (is (true? (:inferable-observed? on)))
          (is (every? some? (map :density/inferable? (:density/queue on)))))))))
