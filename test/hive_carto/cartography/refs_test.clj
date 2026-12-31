;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.refs-test
  "Trifecta (golden + property + mutation) + integration coverage for the pure
   exact-reference core `hive-carto.cartography.refs`.

   The core turns clj-kondo :var-usages/:var-definitions (which already resolve
   alias/:refer/fully-qualified references to a canonical :to ns + :name) into
   classified reference hits. The regression-critical invariants:

   - a reference matches the target IFF (:to == target-ns) AND (:name == name)
     — so aliased / :refer'd / FQ refs all match, and an unrelated same-named
     symbol in another ns does NOT (the killer mutant: 'match by name only');
   - the target's own def sites are returned SEPARATELY (never as references);
   - a nil :from-var is a top-level mention (:top-level? true), not 'ns/'.

   Subjects are pure, no IO — golden is deterministic, mutation is clean."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.refs :as refs]))

;; =============================================================================
;; parse-target — split 'ns/name' | 'name'
;; =============================================================================

(def ^:private target-gen
  (gen/one-of
   [(gen/fmap (fn [[a b]] (str a "/" b))
              (gen/tuple gen/symbol gen/symbol))
    (gen/fmap str gen/symbol)
    (gen/return "foo")
    (gen/return "a.b.c/foo")]))

(defn- parse-target-ok?
  "Total: always {:ns str|nil :name str}; name non-blank for non-blank input."
  [{:keys [ns name] :as out}]
  (and (map? out)
       (or (nil? ns) (string? ns))
       (string? name)
       (seq name)))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta parse-target-contract
  hive-carto.cartography.refs/parse-target
  {:golden-path "test/golden/cartography/refs_parse_target.edn"
   :cases {:qualified      "a.b/c"
           :bare           "foo"
           :dotted-ns      "hive.core/map"
           :nested-slash   "a/b/c"
           :trailing-slash "ns/"
           :single-slash   "/"}
   :gen       target-gen
   :pred      parse-target-ok?
   :num-tests 300
   :mutations [["always-bare: never split on '/'"
                (fn [s] {:ns nil :name (str s)})]
               ["first-slash: split on FIRST '/' instead of last"
                (fn [s] (let [s (str s) i (.indexOf s "/")]
                          (if (pos? i) {:ns (subs s 0 i) :name (subs s (inc i))}
                              {:ns nil :name s})))]
               ["drop-trailing-guard: emit blank name for 'ns/'"
                (fn [s] (let [s (str s) i (.lastIndexOf s "/")]
                          (if (pos? i) {:ns (subs s 0 i) :name (subs s (inc i))}
                              {:ns nil :name s})))]]})

;; =============================================================================
;; usage->hit — project a matching var-usage into a reference hit
;; =============================================================================

(def ^:private usage-gen
  (gen/let [from     gen/symbol
            from-var (gen/one-of [(gen/return nil) gen/symbol])
            to       gen/symbol
            nm       gen/symbol
            alias    (gen/one-of [(gen/return nil) gen/symbol])
            row      gen/nat
            col      gen/nat]
    (cond-> {:from from :to to :name nm :row row :col col
             :filename "/p/f.clj"}
      from-var (assoc :from-var from-var)
      alias    (assoc :alias alias))))

(defn- usage-hit-ok? [{:keys [qn kind ref-to name] :as h}]
  (and (string? qn) (seq qn)
       (= :reference kind)
       (string? ref-to)
       (string? name)
       (contains? h :line) (contains? h :col)))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta usage->hit-contract
  hive-carto.cartography.refs/usage->hit
  {:golden-path "test/golden/cartography/refs_usage_hit.edn"
   :cases {:body       {:from 'a.ns :from-var 'g :to 't.ns :name 'foo
                        :row 5 :col 2 :arity 1 :filename "/p/a.clj"}
           :top-level  {:from 'a.ns :to 't.ns :name 'foo
                        :row 3 :col 1 :filename "/p/a.clj"}
           :aliased    {:from 'a.ns :from-var 'g :to 't.ns :name 'foo
                        :alias 'al :row 5 :col 2 :filename "/p/a.clj"}
           :blank-from-var {:from 'a.ns :from-var (symbol "") :to 't.ns :name 'foo
                            :row 9 :col 4 :filename "/p/a.clj"}}
   :gen       usage-gen
   :pred      usage-hit-ok?
   :num-tests 300
   :mutations [["drop-top-level-guard: 'ns/' qn when from-var is nil"
                (fn [u] {:qn (str (:from u) "/" (:from-var u))
                         :file (:filename u) :line (:row u) :col (:col u)
                         :name (str (:name u)) :ref-to (str (:to u)) :kind :reference})]
               ["lose-alias: never record the referencing alias"
                (fn [u] (let [q (refs/usage-qn u)]
                          (cond-> {:qn (or q (str (:from u)))
                                   :file (:filename u) :line (:row u) :col (:col u)
                                   :name (str (:name u)) :ref-to (str (:to u)) :kind :reference}
                            (nil? q) (assoc :top-level? true)
                            (:arity u) (assoc :arity (:arity u)))))]]})

;; =============================================================================
;; find-references — resolution + classification + exclusion
;; =============================================================================

(def ^:private fixture
  "Synthetic clj-kondo analysis: three references to target.ns/foo (FQ/alias/
   top-level), one unrelated other.ns/foo reference, one bar reference; plus the
   target's own def and an unrelated same-named def."
  {:var-usages
   [{:from 'a.ns :from-var 'caller-1 :to 'target.ns :name 'foo :row 10 :col 3
     :filename "/p/a.clj"}
    {:from 'b.ns :from-var 'caller-2 :to 'target.ns :name 'foo :alias 't :arity 2
     :row 20 :col 5 :filename "/p/b.clj"}
    {:from 'c.ns :to 'target.ns :name 'foo :row 3 :col 12 :filename "/p/c.clj"}
    {:from 'd.ns :from-var 'caller-3 :to 'other.ns :name 'foo :row 8 :col 2
     :filename "/p/d.clj"}
    {:from 'a.ns :from-var 'caller-1 :to 'target.ns :name 'bar :row 11 :col 3
     :filename "/p/a.clj"}]
   :var-definitions
   [{:ns 'target.ns :name 'foo :row 1 :col 1 :private false :filename "/p/target.clj"}
    {:ns 'other.ns :name 'foo :row 1 :col 1 :private false :filename "/p/other.clj"}]})

(deftest find-references-qualified
  (let [{:keys [references definitions ambiguous-namespaces]}
        (refs/find-references fixture "target.ns/foo")]
    (testing "matches FQ + aliased + top-level refs, excludes unrelated same-named + other symbols"
      (is (= 3 (count references)))
      (is (every? #(= "target.ns" (:ref-to %)) references))
      (is (= #{"foo"} (set (map :name references)))))
    (testing "sorted by file/line/col"
      (is (= ["/p/a.clj" "/p/b.clj" "/p/c.clj"] (map :file references))))
    (testing "enclosing-def qn from :from/:from-var"
      (is (= "a.ns/caller-1" (:qn (first references))))
      (is (= "t" (:alias (second references))))
      (is (= 2 (:arity (second references)))))
    (testing "nil :from-var -> top-level, not 'ns/'"
      (let [top (nth references 2)]
        (is (= "c.ns" (:qn top)))
        (is (true? (:top-level? top)))))
    (testing "the target's own def is returned separately (never as a reference)"
      (is (= 1 (count definitions)))
      (is (= "target.ns/foo" (:qn (first definitions))))
      (is (= :definition (:kind (first definitions))))
      (is (not-any? #(= :definition (:kind %)) references)))
    (testing "qualified target is unambiguous"
      (is (nil? ambiguous-namespaces)))))

(deftest find-references-bare-is-ambiguous
  (let [{:keys [references definitions ambiguous-namespaces]}
        (refs/find-references fixture "foo")]
    (testing "bare name matches EVERY foo across namespaces"
      (is (= 4 (count references)))
      (is (= #{"target.ns" "other.ns"} (set (map :ref-to references)))))
    (testing "both same-named defs are returned"
      (is (= 2 (count definitions))))
    (testing "ambiguity is flagged with the distinct namespaces"
      (is (= #{"target.ns" "other.ns"} (set ambiguous-namespaces))))))

(deftest find-references-miss
  (testing "a symbol with no references yields empty, not an error"
    (let [{:keys [references definitions]}
          (refs/find-references fixture "target.ns/does-not-exist")]
      (is (= [] references))
      (is (= [] definitions)))))
