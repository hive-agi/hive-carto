;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.query.impact-tests-trifecta-test
  "Trifecta + properties for `query.impact-tests/impact-tests`, the pure
   changed-files -> test-namespaces selector.

   The laws pinned here:

     MONOTONE     adding a changed file can never shrink the selected set.
     EXACT        the selected set equals an independent ORACLE (a separate
                  reference implementation of the three rules), so nothing
                  outside the closure is selected and nothing inside is missed.
     JUSTIFIED    every selected test carries a reason with a path.
     TOTAL        every changed file the graph cannot place is reported under
                  :unresolved-files, never silently dropped.

   The mutants call `original`, the selector captured BEFORE the mutation
   facet swaps the var root, and always at its 3-arity: its 2-arity goes back
   through the var, so calling it from a mutant would recurse into the mutant
   and be 'caught' by a StackOverflowError instead of by a behavioural
   difference."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.query.impact-tests :as sut]))

(def ^:private original
  "The selector as loaded, captured before any mutation swaps the var root."
  sut/impact-tests)

;;; ---------------------------------------------------------------------------
;;; Fixture graphs
;;; ---------------------------------------------------------------------------

(def ^:private diamond
  "src/a.clj declares ns acme.a; d depends on a/f; the test depends on d."
  {:qns-by-file {"src/a.clj" #{"acme.a/f" "acme.a/g"}
                 "test/a_test.clj" #{"acme.a-test/t"}}
   :ns-by-qn {"acme.a/f" "acme.a" "acme.a/g" "acme.a" "acme.a-test/t" "acme.a-test"}
   :ns-by-file {"src/a.clj" "acme.a" "test/a_test.clj" "acme.a-test"}
   :dependents {"acme.a/f" #{"acme.d/h"}
                "acme.d/h" #{"acme.a-test/t"}
                "acme.a/g" #{}}
   :ns-requires {"acme.a-test" #{"acme.a"}}
   :test-nses #{"acme.a-test"}
   :test-file-by-ns {"acme.a-test" "test/a_test.clj"}})

(def ^:private two-cycle
  "A cycle must terminate and must not select an unrelated test."
  {:qns-by-file {"src/x.clj" #{"acme.x/p"} "test/z_test.clj" #{"acme.z-test/t"}}
   :ns-by-qn {"acme.x/p" "acme.x" "acme.z-test/t" "acme.z-test"}
   :ns-by-file {"src/x.clj" "acme.x" "test/z_test.clj" "acme.z-test"}
   :dependents {"acme.x/p" #{"acme.x/q"} "acme.x/q" #{"acme.x/p"}}
   :ns-requires {}
   :test-nses #{"acme.z-test"}
   :test-file-by-ns {"acme.z-test" "test/z_test.clj"}})

(def ^:private no-require-only
  "The :ns-require rule: a test that :requires the changed ns with NO qn edge."
  {:qns-by-file {"src/m.clj" #{"acme.m/defmethod.impl"}}
   :ns-by-qn {"acme.m/defmethod.impl" "acme.m"}
   :ns-by-file {"src/m.clj" "acme.m" "test/m_test.clj" "acme.m-test"}
   :dependents {}
   :ns-requires {"acme.m-test" #{"acme.m" "clojure.test"}}
   :test-nses #{"acme.m-test"}
   :test-file-by-ns {"acme.m-test" "test/m_test.clj"}})

(def ^:private defmethod-two-hop
  "defmulti in acme.disc, its defmethod in acme.impl (an edge to the defmulti),
   and a test that only :requires acme.impl."
  {:qns-by-file {"src/disc.clj" #{"acme.disc/render"}
                 "src/impl.clj" #{"acme.impl/render::pdf"}}
   :ns-by-qn {"acme.disc/render" "acme.disc" "acme.impl/render::pdf" "acme.impl"}
   :ns-by-file {"src/disc.clj" "acme.disc" "src/impl.clj" "acme.impl"
                "test/impl_test.clj" "acme.impl-test"}
   :dependents {"acme.disc/render" #{"acme.impl/render::pdf"}}
   :ns-requires {"acme.impl" #{"acme.disc"} "acme.impl-test" #{"acme.impl"}}
   :test-nses #{"acme.impl-test"}
   :test-file-by-ns {"acme.impl-test" "test/impl_test.clj"}})

(def ^:private new-test-file
  "A brand-new test file: on disk (ns-by-file), no indexed qn, requires nothing
   that changed."
  {:qns-by-file {"src/a.clj" #{"acme.a/f"}}
   :ns-by-qn {"acme.a/f" "acme.a"}
   :ns-by-file {"src/a.clj" "acme.a" "test/new_test.clj" "acme.new-test"}
   :dependents {}
   :ns-requires {"acme.new-test" #{"acme.a"}}
   :test-nses #{"acme.new-test"}
   :test-file-by-ns {"acme.new-test" "test/new_test.clj"}})

(def ^:private unrelated
  {:qns-by-file {"src/u.clj" #{"acme.u/f"}}
   :ns-by-qn {"acme.u/f" "acme.u"}
   :ns-by-file {"src/u.clj" "acme.u"}
   :dependents {}
   :ns-requires {}
   :test-nses #{}
   :test-file-by-ns {}})

(def ^:private macro-chain
  "N1: acme.m/defx is a macro; acme.usem expands it at top level (the edge
   lands on usem's ns form, which nothing depends on); acme.api requires
   acme.usem and acme.api-test requires acme.api. Three require hops from the
   change, through two non-test namespaces."
  {:qns-by-file {"src/acme/m.clj" #{"acme.m/defx"} "src/acme/usem.clj" #{"acme.usem/ns"}
                 "src/acme/api.clj" #{"acme.api/f"} "test/acme/api_test.clj" #{"acme.api-test/t"}}
   :ns-by-qn {"acme.m/defx" "acme.m" "acme.usem/ns" "acme.usem" "acme.api/f" "acme.api"
              "acme.api-test/t" "acme.api-test"}
   :ns-by-file {"src/acme/m.clj" "acme.m" "src/acme/usem.clj" "acme.usem"
                "src/acme/api.clj" "acme.api" "test/acme/api_test.clj" "acme.api-test"}
   :dependents {"acme.m/defx" #{"acme.usem/ns"}}
   :ns-requires {"acme.usem" #{"acme.m"} "acme.api" #{"acme.usem"} "acme.api-test" #{"acme.api"}}
   :test-nses #{"acme.api-test"}
   :test-file-by-ns {"acme.api-test" "test/acme/api_test.clj"}})

(def ^:private registry
  "N1: a defmethod in acme.impl.pdf (edge to the defmulti acme.disc/render),
   loaded only through acme.registry, which acme.system requires; the test
   requires acme.system. The defmethod file changes."
  {:qns-by-file {"src/acme/disc.clj" #{"acme.disc/render"}
                 "src/acme/impl/pdf.clj" #{"acme.impl.pdf/render::pdf"}}
   :ns-by-qn {"acme.disc/render" "acme.disc" "acme.impl.pdf/render::pdf" "acme.impl.pdf"}
   :ns-by-file {"src/acme/disc.clj" "acme.disc" "src/acme/impl/pdf.clj" "acme.impl.pdf"
                "src/acme/registry.clj" "acme.registry" "src/acme/system.clj" "acme.system"
                "test/acme/system_test.clj" "acme.system-test"}
   :dependents {"acme.disc/render" #{"acme.impl.pdf/render::pdf"}}
   :ns-requires {"acme.impl.pdf" #{"acme.disc"} "acme.registry" #{"acme.impl.pdf"}
                 "acme.system" #{"acme.registry"} "acme.system-test" #{"acme.system"}}
   :test-nses #{"acme.system-test"}
   :test-file-by-ns {"acme.system-test" "test/acme/system_test.clj"}})

(def ^:private helper-chain
  "N1 + N4: a helper of a helper. test/acme/h2.clj (acme.h2) is required by
   acme.helpers, which acme.helpers2 requires, which acme.core-test requires.
   The helpers live in test files but are NOT tests."
  {:qns-by-file {"test/acme/h2.clj" #{"acme.h2/mk"}}
   :ns-by-qn {"acme.h2/mk" "acme.h2"}
   :ns-by-file {"test/acme/h2.clj" "acme.h2" "test/acme/helpers.clj" "acme.helpers"
                "test/acme/helpers2.clj" "acme.helpers2" "test/acme/core_test.clj" "acme.core-test"}
   :dependents {}
   :ns-requires {"acme.helpers" #{"acme.h2"} "acme.helpers2" #{"acme.helpers"}
                 "acme.core-test" #{"acme.helpers2"}}
   :test-nses #{"acme.core-test"}
   :test-file-by-ns {"acme.core-test" "test/acme/core_test.clj"}})

(def ^:private vanished
  "N2: src/acme/mid.clj was deleted (or renamed away). No file declares
   acme.mid any more; its namespace follows from its path, and acme.old-test
   still requires it (and now fails to load)."
  {:qns-by-file {}
   :ns-by-qn {}
   :ns-by-file {"test/acme/old_test.clj" "acme.old-test" "src/acme/mid2.clj" "acme.mid2"}
   :path-ns-by-file {"src/acme/mid.clj" "acme.mid"}
   :dependents {}
   :ns-requires {"acme.old-test" #{"acme.mid"}}
   :test-nses #{"acme.old-test"}
   :test-file-by-ns {"acme.old-test" "test/acme/old_test.clj"}})

;;; ---------------------------------------------------------------------------
;;; Golden + mutation trifecta over `impact-tests`
;;; ---------------------------------------------------------------------------

(deftrifecta impact-tests
  hive-carto.cartography.query.impact-tests/impact-tests
  {:golden-path "test/golden/carto/impact-tests.edn"
   :apply?      true
   :cases
   {:diamond      [diamond ["src/a.clj"]]
    :diamond-g    [diamond ["src/a.clj" "test/a_test.clj"]]
    :cycle        [two-cycle ["src/x.clj"]]
    :require-only [no-require-only ["src/m.clj"]]
    :two-hop      [defmethod-two-hop ["src/disc.clj"]]
    :new-test     [new-test-file ["test/new_test.clj"]]
    :unrelated    [unrelated ["src/u.clj"]]
    :unknown      [diamond ["src/nope.clj"]]
    :macro-chain  [macro-chain ["src/acme/m.clj"]]
    :registry     [registry ["src/acme/impl/pdf.clj"]]
    :helper-chain [helper-chain ["test/acme/h2.clj"]]
    :vanished     [vanished ["src/acme/mid.clj" "src/acme/mid2.clj"]]}
   :gen      (gen/tuple (gen/elements [diamond two-cycle no-require-only defmethod-two-hop
                                       new-test-file unrelated macro-chain registry
                                       helper-chain vanished])
                        (gen/vector (gen/elements ["src/a.clj" "src/x.clj" "src/m.clj"
                                                   "src/u.clj" "src/disc.clj"
                                                   "test/new_test.clj" "src/nope.clj"
                                                   "test/a_test.clj" "src/acme/m.clj"
                                                   "src/acme/impl/pdf.clj" "test/acme/h2.clj"
                                                   "src/acme/mid.clj"])
                                    0 3))
   :pred     (fn [r]
               (and (vector? (:tests r))
                    (vector? (:unresolved-files r))
                    (every? #(contains? (:reasons r) %) (:tests r))
                    (= (:run-all? r) (not (:complete? r)))
                    (= (:complete? r) (and (empty? (:unresolved-files r))
                                           (empty? (:unindexed-files r))))))
   :num-tests 200
   :mutations
   ;; Each mutant changes at least one golden case (named in the label).
   [["drop the ns-require rule (kills :require-only, :two-hop)"
     (fn [g files] (original (assoc g :ns-requires {}) files {}))]
    ["drop the closure rule (kills :diamond)"
     (fn [g files] (original (assoc g :dependents {}) files {}))]
    ["one require hop only: closure qns lose their ns (kills :two-hop)"
     (fn [g files]
       (let [changed (into #{} (mapcat #(get (:qns-by-file g) % #{})) files)]
         (original (update g :ns-by-qn select-keys changed) files {})))]
    ["a changed test file is not a test (kills :new-test)"
     (fn [g files]
       (original (update g :ns-by-file #(into {} (remove (fn [[f _]] (str/starts-with? f "test/"))) %))
                 files {}))]
    ["claim every changed file is resolved (kills :unknown)"
     (fn [g files] (assoc (original g files {}) :unresolved-files []))]
    ["select every test, not just the affected ones (kills :cycle)"
     (fn [g files]
       (let [r (original g files {})]
         (assoc r :tests (vec (sort (distinct (concat (:tests r) (:test-nses g))))))))]
    ["N1: the require closure stops after one hop from a seed (kills :macro-chain, :registry, :helper-chain)"
     (fn [g files]
       (let [reqs (:ns-requires g)
             seeds (into (set (keep #(get (:ns-by-file g) %) files))
                         (keep #(get (:ns-by-qn g) %) (mapcat #(get (:qns-by-file g) % #{}) files)))
             one-hop (into {} (filter (fn [[n rs]] (or (contains? (:test-nses g) n)
                                                       (some seeds rs))))
                           reqs)]
         (original (assoc g :ns-requires one-hop) files {})))]
    ["N2: a vanished file's path names no namespace (kills :vanished)"
     (fn [g files] (original (dissoc g :path-ns-by-file) files {}))]
    ["N3: an incomplete selection still claims completeness (kills :unknown, :new-test)"
     (fn [g files] (assoc (original g files {}) :complete? true :run-all? false :incomplete []))]]})


(defn- oracle
  "REFERENCE implementation of the selection, written independently of the
   selector: fixpoints over plain sets. The tests that must run when `files`
   change in `g`. The affected namespaces are closed under 'requires an
   affected namespace' to a fixpoint, through every namespace."
  [g files]
  (let [changed-qns (into #{} (mapcat #(get (:qns-by-file g) % #{})) files)
        reach       (loop [seen changed-qns]
                      (let [nxt (into seen (mapcat #(get (:dependents g) % #{})) seen)]
                        (if (= nxt seen) seen (recur nxt))))
        changed-ns  (-> (set (keep #(get (:ns-by-file g) %) files))
                        (into (keep #(get (:path-ns-by-file g) %) files))
                        (into (keep #(get (:ns-by-qn g) %) changed-qns)))
        reach-ns    (set (keep #(get (:ns-by-qn g) %) reach))
        affected    (loop [a (set/union changed-ns reach-ns)]
                      (let [nxt (into a (for [[n rs] (:ns-requires g)
                                              :when (seq (set/intersection (set rs) a))]
                                          n))]
                        (if (= nxt a) a (recur nxt))))
        tests       (:test-nses g)]
    (set/union (set/intersection tests changed-ns)
               (set/intersection tests reach-ns)
               (set (for [t tests
                          :let [rs (get (:ns-requires g) t #{})]
                          :when (seq (disj (set/intersection (set rs) affected) t))]
                      t)))))

;;; ---------------------------------------------------------------------------
;;; Properties over generated dependency graphs
;;; ---------------------------------------------------------------------------

(def ^:private gen-ns
  (gen/elements ["acme.a" "acme.b" "acme.c" "acme.d" "acme.e" "acme.a-test" "acme.b-test"]))

(def ^:private gen-qn
  (gen/fmap (fn [[n f]] (str n "/" f))
            (gen/tuple gen-ns (gen/elements ["f" "g" "h"]))))

(defn- file-of
  "A file per namespace: src/<ns>.clj, or test/<ns>.clj for *-test."
  [n]
  (str (if (sut/test-ns-name? n) "test/" "src/") (str/replace n "." "/") ".clj"))

(def ^:private gen-graph
  (gen/fmap
   (fn [[qns edges reqs]]
     (let [by-qn    (into {} (map (juxt identity #(subs % 0 (str/index-of % "/")))) qns)
           nses     (set (vals by-qn))
           qns-by-file (reduce (fn [acc qn]
                                 (update acc (file-of (by-qn qn)) (fnil conj #{}) qn))
                               {} qns)
           test-set (set (filter sut/test-ns-name? nses))]
       {:qns-by-file     qns-by-file
        :ns-by-qn        by-qn
        :ns-by-file      (into {} (map (fn [n] [(file-of n) n])) nses)
        :dependents      (reduce (fn [acc [from to]]
                                   (if (and (contains? by-qn from) (contains? by-qn to)
                                            (not= from to))
                                     (update acc to (fnil conj #{}) from)
                                     acc))
                                 {} edges)
        :ns-requires     (reduce (fn [acc [from to]]
                                   (if (and (contains? nses from) (contains? nses to)
                                            (not= from to))
                                     (update acc from (fnil conj #{}) to)
                                     acc))
                                 {} reqs)
        :test-nses       test-set
        :test-file-by-ns (into {} (map (fn [n] [n (file-of n)])) nses)
        :all-files       (set (keys qns-by-file))}))
   (gen/tuple (gen/vector gen-qn 1 8)
              (gen/vector (gen/tuple gen-qn gen-qn) 0 12)
              (gen/vector (gen/tuple gen-ns gen-ns) 0 14))))

(def ^:private candidate-files
  ["src/acme/a.clj" "src/acme/b.clj" "src/acme/c.clj"
   "test/acme/a_test.clj" "test/acme/b_test.clj" "src/nope.clj"])

(defspec closure-is-monotone-in-the-changed-set 200
  (prop/for-all [[g picks] (gen/tuple gen-graph
                                      (gen/vector (gen/elements candidate-files) 0 3))]
    (let [files (vec (filter (:all-files g) picks))
          base  (sut/impact-tests g files)
          all-f (first (sort (:all-files g)))
          more  (sut/impact-tests g (conj files all-f))]
      (every? (set (:tests more)) (:tests base)))))

(defspec the-selection-equals-the-oracle 300
  (prop/for-all [[g picks] (gen/tuple gen-graph
                                      (gen/vector (gen/elements candidate-files) 1 3))]
    (let [files (vec (filter (:all-files g) picks))]
      (= (oracle g files) (set (:tests (sut/impact-tests g files)))))))

(defspec every-selected-test-carries-a-justifying-path 100
  (prop/for-all [[g picks] (gen/tuple gen-graph
                                      (gen/vector (gen/elements candidate-files) 1 2))]
    (let [files (vec (filter (:all-files g) picks))
          r (sut/impact-tests g files)]
      (every? (fn [t]
                (let [rs (get-in r [:reasons t])]
                  (and (seq rs)
                       (every? (fn [{:keys [via path]}]
                                 (and (#{:qn-closure :ns-require :changed-file} via)
                                      (vector? path)
                                      (seq path)))
                               rs))))
              (:tests r)))))

(defspec unresolved-files-are-reported-never-dropped 100
  (prop/for-all [g gen-graph]
    (let [files ["src/nope.clj" "src/also-nope.clj"]
          r (sut/impact-tests g files)]
      (and (= (set files) (set (:unresolved-files r)))
           (empty? (:tests r))))))

(def ^:private gen-chained-graph
  "A generated graph with a planted require chain acme.chain-test -> acme.cK
   -> ... -> acme.c0 (K in 1..6) through non-test namespaces with no qn edge,
   plus random cross requires: the transitive case a bounded hop count misses."
  (gen/fmap (fn [[g k extra]]
              (let [chain (mapv #(str "acme.c" %) (range (inc k)))
                    reqs  (reduce (fn [acc [a b]] (update acc a (fnil conj #{}) b))
                                  (:ns-requires g)
                                  (concat (map vector (rest chain) chain)
                                          [["acme.chain-test" (peek chain)]]
                                          (for [[a b] extra :when (not= a b)] [a b])))]
                (-> g
                    (assoc :ns-requires reqs)
                    (update :ns-by-file merge (into {} (map (fn [n] [(file-of n) n])) (conj chain "acme.chain-test")))
                    (update :test-nses conj "acme.chain-test"))))
            (gen/tuple gen-graph (gen/choose 1 6)
                       (gen/vector (gen/tuple (gen/elements ["acme.a" "acme.c1" "acme.c3" "acme.a-test"])
                                              (gen/elements ["acme.c0" "acme.c2" "acme.b"]))
                                   0 4))))

(defspec a-test-requiring-a-changed-ns-transitively-is-selected 300
  ;; SOUNDNESS, stated without the oracle: if test T requires* (through any
  ;; chain of namespaces, test or not) the namespace of a changed file, T is
  ;; selected.
  (prop/for-all [[g picks] (gen/tuple gen-chained-graph
                                      (gen/vector (gen/elements candidate-files) 1 3))]
    (let [files     (vec (cons "src/acme/c0.clj" (filter (:all-files g) picks)))
          changed   (set (keep #(get (:ns-by-file g) %) files))
          requires* (fn [t] (loop [seen #{} todo [t]]
                              (if-let [[n & more] (seq todo)]
                                (let [nxt (remove seen (get (:ns-requires g) n #{}))]
                                  (recur (into seen nxt) (into (vec more) nxt)))
                                seen)))
          selected  (set (:tests (sut/impact-tests g files)))]
      (every? (fn [t] (or (empty? (set/intersection (disj (requires* t) t) changed))
                          (contains? selected t)))
              (:test-nses g)))))

(deftest examples-the-require-closure-is-transitive
  (testing "a macro used at top level, three require hops from the test"
    (let [r (sut/impact-tests macro-chain ["src/acme/m.clj"])]
      (is (= ["acme.api-test"] (:tests r)))
      ;; test -> api -(require)-> the closure path that reached usem's ns form
      (is (= ["acme.api-test" "acme.api" "acme.m/defx" "acme.usem/ns"]
             (-> r :reasons (get "acme.api-test") first :path)))
      (is (= "acme.m" (-> r :reasons (get "acme.api-test") first :changed-ns)))))
  (testing "a defmethod loaded through a registry namespace"
    (is (= ["acme.system-test"] (:tests (sut/impact-tests registry ["src/acme/impl/pdf.clj"]))))
    (is (= ["acme.system-test"] (:tests (sut/impact-tests registry ["src/acme/disc.clj"])))))
  (testing "a helper of a helper; the helpers are not tests"
    (is (= ["acme.core-test"] (:tests (sut/impact-tests helper-chain ["test/acme/h2.clj"])))))
  (testing "a vanished source seeds the closure from its path"
    (let [r (sut/impact-tests vanished ["src/acme/mid.clj"])]
      (is (= ["acme.old-test"] (:tests r)))
      (is (= ["src/acme/mid.clj"] (:vanished-files r)))
      (is (= [] (:unresolved-files r)))
      (is (true? (:complete? r)))))
  (testing "an unplaceable change makes the selection incomplete, loudly"
    (let [r (sut/impact-tests diamond ["src/a.clj" "resources/rules.edn"])]
      (is (false? (:complete? r)))
      (is (true? (:run-all? r)))
      (is (= [:unresolved-files] (:incomplete r))))))
