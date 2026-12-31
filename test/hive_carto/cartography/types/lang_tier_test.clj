(ns hive-carto.cartography.types.lang-tier-test
  "A foreign declaration reaches `types` through its tier's evidence.

   Three subjects, weakest first:
     - the dialect alone, over hand-built candidates (pure);
     - the handler's foreign source leg over a STUB tier implementing the
       evidence role with canned answers, injected through the handler's own
       seams (search, slurp, order, tier), never by redefinition;
     - the descriptor adapter over hive-shape's REAL reference tier, which
       ships with an :evidence entry, so the whole chain from a descriptor
       map to a :malli-rung fact is crossed once end to end."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.types :as h]
            [hive-carto.cartography.lang.descriptor-tier :as dt]
            [hive-carto.cartography.lang.ports :as lports]
            [hive-carto.cartography.types.candidate :as cand]
            [hive-carto.cartography.types.dialects.all :as all]
            [hive-carto.cartography.types.dialects.lang-tier :as lt]
            [hive-carto.cartography.types.ports :as ports]
            [hive-carto.cartography.types.registry :as registry]
            [hive-carto.cartography.verify.vocabulary :as vocab]
            [clojure.data.json :as json]))

;; =============================================================================
;; The dialect, pure
;; =============================================================================

(def ^:private nat [:int {:min 0}])

(def ^:private contract
  {:schema [:=> [:cat nat nat] nat] :unmapped [] :arity 2})

(deftest the-dialect-claims-only-a-candidate-carrying-a-contract
  (let [d (lt/dialect)]
    (is (= :lang-tier (ports/dialect-id d)))
    (is (nil? (ports/recognize d {:qn "m/add" :form-type "decl"})))
    (is (nil? (ports/recognize d {:qn "m/add" :contract {:schema [:map]}}))
        "a map that is not a function schema is not a contract")
    (is (nil? (ports/recognize d nil)))
    (let [f (ports/recognize d {:qn "m/add" :name "add" :ns "m" :lang "zig"
                                :file "/r/m.zig" :line 3
                                :contract contract
                                :provable {:provable? true :reasons [] :details []}})]
      (is (= {:dialect :lang-tier :type-kind :contract :tier :malli
              :qn "m/add" :subject "m/add" :name "add" :ns "m" :lang "zig"
              :file "/r/m.zig" :line 3 :unmapped [] :provable? true :reasons []}
             f)))))

(deftest an-unprovable-contract-still-stands-at-the-malli-rung
  (let [f (ports/recognize (lt/dialect)
                           {:qn "m/greet" :contract {:schema [:=> [:cat :any] :string]
                                                     :unmapped ["Person"] :arity 1}
                            :provable {:provable? false :reasons [:unmapped-type]}})]
    (is (= :malli (:tier f)))
    (is (false? (:provable? f)))
    (is (= [:unmapped-type] (:reasons f)))
    (is (= ["Person"] (:unmapped f)))))

(deftest a-discharged-obligation-lifts-the-fact-to-the-proof-rung
  (let [ref {:law-id :foreign/zig.m.add :theorem 'add-right-id
             :artifact "sha256:0" :prover :ansatz}
        f   (ports/recognize (lt/dialect)
                             {:qn "m/add" :lang "zig" :contract contract
                              :provable {:provable? true :reasons []}
                              :proof ref})]
    (is (= :proof (:tier f)))
    (is (true? (:provable? f)))
    (is (= :malli (:tier (ports/recognize (lt/dialect) {:qn "m/add" :contract contract})))
        "without an artifact the contract stands at the malli rung")))

;; =============================================================================
;; The candidate producer, pure
;; =============================================================================

(deftest a-foreign-declaration-becomes-a-candidate-under-its-module
  (is (= {:qn "store/save" :name "save" :ns "store" :form-type "decl"
          :lang "zig" :file "/r/src/store.zig" :line 7 :form {:name "save" :line 7}
          :contract contract}
         (cand/decl->candidate {:file "/r/src/store.zig" :lang "zig"}
                               {:name "save" :line 7} contract nil)))
  (testing "a tier-minted id wins over the derived qn"
    (is (= "pkg.a/T.M" (:qn (cand/decl->candidate {:file "/r/a.go"} {:id "pkg.a/T.M" :name "T.M"} nil nil)))))
  (testing "python spells its name under :py/name"
    (is (= "mod/f" (:qn (cand/decl->candidate {:file "/r/mod.py"} {:py/name "f" :py/line 2} nil nil)))))
  (testing "a nameless declaration is no candidate"
    (is (nil? (cand/decl->candidate {:file "/r/x.zig"} {:kind :zig/unknown} nil nil)))))

;; =============================================================================
;; The handler's foreign leg, over a stub tier injected through the seams
;; =============================================================================

(defrecord StubEvidenceTier [decls contracts provables]
  lports/ILangDialect
  (language [_] :stub)
  (claims-extension? [_ ext] (= "stub" ext))
  lports/ILangParse
  (parse-source [_ _source] {:decls decls})
  lports/ILangEvidence
  (contract-of [_ decl] (get contracts (:name decl)))
  (provable-of [_ decl] (get provables (:name decl) {:provable? false :reasons [:no-contract] :details []}))
  (lift-of [_ _decl] {:error "not needed here" :reason :entry-absent}))

(def ^:private stub-tier
  (->StubEvidenceTier [{:name "add" :line 1} {:name "greet" :line 5} {:name "main" :line 9}]
                      {"add"   contract
                       "greet" {:schema [:=> [:cat :any] :string] :unmapped ["Person"] :arity 1}}
                      {"add"   {:provable? true :reasons [] :details []}
                       "greet" {:provable? false :reasons [:unmapped-type] :details []}}))

(defn- answer-of
  "Run the handler with injected seams and read its JSON answer back with
   keyword keys. Keyword VALUES come back as strings, which is what the
   wire carries."
  [tier-fn rows params]
  (all/install!)
  (let [r (h/handle-types* (fn [_] rows)
                           (fn [_] "irrelevant: the stub parses nothing")
                           vocab/ladder-order
                           tier-fn
                           params)]
    (json/read-str (:text r) :key-fn keyword)))

(deftest the-foreign-leg-grades-a-stub-tier-s-declarations
  ;; Namespaced keys lose their namespace on the JSON wire, so `:legs
  ;; :source/foreign-files` reads back as `:foreign-files`, the same way
  ;; `:source/files` always has.
  (let [rows   [{:qn "m/add" :file "/r/m.stub" :type "function" :line 1}]
        answer (answer-of (fn [path] (when (str/ends-with? path ".stub") stub-tier))
                          rows {:source "source"})]
    (is (= 2 (:count answer)) "add and greet carry contracts; main does not")
    (is (= {:lang-tier 2} (:by-dialect answer)))
    (is (= {:malli 2} (:by-tier answer)))
    (is (= "malli" (get-in answer [:ladder :highest])))
    (is (= {:asked 2 :provable 1} (:provable answer)))
    (is (= 1 (get-in answer [:legs :foreign-files])))
    (is (= ["m/add" "m/greet"] (mapv :qn (:types answer))))))

(deftest a-clojure-file-never-reaches-the-tier-fn
  (let [asked (atom [])
        rows  [{:qn "a.b/c" :file "/r/a/b.clj" :type "defn" :line 1}]]
    (answer-of (fn [path] (swap! asked conj path) nil) rows {:source "source"})
    (is (empty? @asked))))

(deftest the-read-budget-spans-both-legs
  (let [rows   [{:qn "m/add" :file "/r/m.stub" :type "function" :line 1}
                {:qn "n/add" :file "/r/n.stub" :type "function" :line 1}]
        answer (answer-of (fn [_] stub-tier) rows {:source "source" :max-files 1})]
    (is (= 1 (get-in answer [:legs :foreign-files])))
    (is (true? (:capped? answer)))
    (is (= 2 (:files-available answer)))))

;; =============================================================================
;; The descriptor adapter over hive-shape's real reference tier
;; =============================================================================

(def ^:private reference-descriptor-sym
  'hive-shape.lang.reference/descriptor)

(defn- reference-tier []
  (some-> (requiring-resolve reference-descriptor-sym) deref dt/->tier))

(deftest the-descriptor-adapter-answers-the-evidence-role
  (if-let [t (reference-tier)]
    (let [decl {:doc [] :name "add" :body ["sig a:nat b:nat -> nat" "ret a + b"]}]
      (is (satisfies? lports/ILangEvidence t))
      (is (= {:schema [:=> [:cat nat nat] nat] :unmapped [] :arity 2}
             (lports/contract-of t decl)))
      (is (true? (:provable? (lports/provable-of t decl))))
      (is (= '[(malli.core/=> add [:=> [:cat [:int {:min 0}] [:int {:min 0}]] [:int {:min 0}]])
               (ansatz.core/defn add [a b] (+ a b))]
             (:forms (lports/lift-of t decl))))
      (testing "a declaration the tier states no signature for"
        (is (nil? (lports/contract-of t {:doc [] :name "greet" :body ["print hello"]})))
        (is (false? (:provable? (lports/provable-of t {:doc [] :name "greet" :body ["print hello"]}))))))
    (println "SKIP: hive-shape.lang.reference is not on the classpath; the descriptor adapter was not measured")))

(deftest a-descriptor-without-evidence-refuses-the-role-per-entry
  (if-let [d (some-> (requiring-resolve reference-descriptor-sym) deref)]
    (let [t (dt/->tier (dissoc d :evidence))]
      (is (= :entry-absent (:reason (lports/contract-of t {:name "add"})))))
    (println "SKIP: hive-shape.lang.reference is not on the classpath")))

(deftest the-whole-chain-from-a-ref-file-to-a-malli-fact
  (if-let [d (some-> (requiring-resolve reference-descriptor-sym) deref)]
    (let [sample (some-> (requiring-resolve 'hive-shape.lang.reference/sample) deref)
          t      (dt/->tier d)
          rows   [{:qn "sample/add" :file "/r/sample.ref" :type "def" :line 8}]
          answer (do (all/install!)
                     (json/read-str
                      (:text (h/handle-types* (fn [_] rows)
                                              (fn [_] sample)
                                              vocab/ladder-order
                                              (fn [path] (when (str/ends-with? path ".ref") t))
                                              {:source "source"}))
                      :key-fn keyword))]
      (is (= 1 (:count answer)))
      (is (= "sample/add" (:qn (first (:types answer)))))
      (is (= "malli" (get-in answer [:ladder :highest])))
      (is (= {:asked 1 :provable 1} (:provable answer))))
    (println "SKIP: hive-shape.lang.reference is not on the classpath")))

(deftest the-registry-holds-lang-tier-ahead-of-polyglot
  (all/install!)
  (let [ids (registry/registered)]
    (is (< (.indexOf ^java.util.List ids :lang-tier)
           (.indexOf ^java.util.List ids :polyglot)))))
