(ns hive-carto.cartography.structural-grep-test
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.structural-grep :as g]))

(def sample
  (str "(ns demo)\n"
       "(defn foo [x] (inc x))\n"
       "(defn- bar [x y] (+ x y))\n"
       "(defn vari [x & rest] rest)\n"
       "(defn multi\n"
       "  ([x] x)\n"
       "  ([x y] [x y]))\n"
       "(def answer 42)\n"
       "(defprotocol IFoo (ping [this]))\n"))

(deftest form-type-filter
  (testing "defn only"
    (let [hits (g/search-source sample {:form-type :defn})]
      (is (= #{"foo" "vari" "multi"} (set (map :name hits))))))
  (testing "defn + defn-"
    (let [hits (g/search-source sample {:form-type #{:defn :defn-}})]
      (is (contains? (set (map :name hits)) "bar"))))
  (testing "def"
    (let [hits (g/search-source sample {:form-type :def})]
      (is (= ["answer"] (map :name hits)))))
  (testing "defprotocol"
    (let [hits (g/search-source sample {:form-type :defprotocol})]
      (is (= ["IFoo"] (map :name hits))))))

(deftest ns-form-type-filter
  (testing "form-type:ns matches the (ns ...) form (was 0 matches — card 20260718200040)"
    (let [hits (g/search-source sample {:form-type :ns})]
      (is (= ["demo"] (map :name hits)))
      (is (= :ns (:form-type (first hits))))))
  (testing "string form-type coerces"
    (is (= ["demo"] (map :name (g/search-source sample {:form-type "ns"})))))
  (testing "ns matches by ns-pattern too, and appears in the unfiltered set"
    (is (contains? (set (map :name (g/search-source sample {}))) "demo"))))

(deftest name-pattern-filter
  (testing "string exact"
    (let [hits (g/search-source sample {:form-type :defn :name-pattern "foo"})]
      (is (= ["foo"] (map :name hits)))))
  (testing "regex"
    (let [hits (g/search-source sample {:form-type :defn :name-pattern #"^m"})]
      (is (= ["multi"] (map :name hits)))))
  (testing "explicit regex alternation works"
    (let [hits (g/search-source sample {:form-type #{:defn :defn-}
                                        :name-pattern "foo|bar"
                                        :match-mode :regex})]
      (is (= #{"foo" "bar"} (set (map :name hits)))))))

(deftest arity-filter
  (testing "fixed arity 1 excludes variadic"
    (let [hits (g/search-source sample {:form-type :defn :arity 1})]
      (is (= #{"foo" "multi"} (set (map :name hits))))))
  (testing "arity 2 hits bar/multi — but defn-only filters bar out"
    (let [hits (g/search-source sample {:form-type #{:defn :defn-} :arity 2})]
      (is (= #{"bar" "multi"} (set (map :name hits))))))
  (testing "variadic"
    (let [hits (g/search-source sample {:form-type :defn :arity :variadic})]
      (is (= ["vari"] (map :name hits))))))

(deftest no-filters-returns-all-defs
  (let [hits (g/search-source sample {})
        names (set (map :name hits))]
    (is (contains? names "foo"))
    (is (contains? names "answer"))
    (is (contains? names "IFoo"))))

(deftest hits-include-line-and-match-str
  (let [[hit] (g/search-source sample {:form-type :defn :name-pattern "foo"})]
    (is (pos? (:line hit)))
    (is (string? (:match-str hit)))
    (is (= :defn (:form-type hit)))))

(def ^:private ns-gamma-source
  (str "(ns alpha.beta.gamma)\n"
       "(defn only-here [x] x)\n"))

(def ^:private ns-gammazoid-source
  ;; ns name has `alpha.beta.gamma` as a strict PREFIX — the exact-vs-prefix tripwire.
  (str "(ns alpha.beta.gammazoid)\n"
       "(defn sibling [y] y)\n"))

(deftest ns-pattern-filter
  (testing "exact ns match keeps the form"
    (is (= ["only-here"]
           (map :name (g/search-source ns-gamma-source
                                       {:form-type :defn :ns-pattern "alpha.beta.gamma"})))))
  (testing "EXACT not PREFIX — a sibling ns that merely has the pattern as a prefix is excluded"
    (is (= []
           (map :name (g/search-source ns-gammazoid-source
                                       {:form-type :defn :ns-pattern "alpha.beta.gamma"})))))
  (testing "no ns-pattern is match-all (back-compat)"
    (is (= ["sibling"]
           (map :name (g/search-source ns-gammazoid-source {:form-type :defn})))))
  (testing "/regex/ opt-in gives fuzzy ns matching"
    (is (= ["sibling"]
           (map :name (g/search-source ns-gammazoid-source
                                       {:form-type :defn :ns-pattern "/^alpha\\.beta\\.gamma/"})))))
  (testing "ns-pattern with no matching ns in the source yields nothing (never a dump)"
    (is (= []
           (map :name (g/search-source ns-gamma-source
                                       {:form-type :defn :ns-pattern "no.such.ns"}))))))

;; Regression for CARTO-BUG 7ab54ee4: `*foo*` must use real wildcard semantics
;; when callers explicitly request :glob. Raw strings remain literal so Clojure
;; punctuation names such as `byte-array?` are exact by default.
(deftest wildcard-glob-name-pattern
  (testing "*substring* matches anywhere in the bare name"
    (is (= ["foo"] (map :name (g/search-source sample {:form-type :defn :name-pattern "*oo*"
                                                         :match-mode :glob})))))
  (testing "prefix* glob"
    (is (= ["foo"] (map :name (g/search-source sample {:form-type :defn :name-pattern "f*"
                                                         :match-mode :glob})))))
  (testing "*suffix glob"
    (is (= #{"vari" "multi"}
           (set (map :name (g/search-source sample {:form-type :defn :name-pattern "*i"
                                                     :match-mode :glob}))))))
  (testing "? matches exactly one char"
    (is (= ["bar"] (map :name (g/search-source sample {:form-type #{:defn :defn-} :name-pattern "ba?"
                                                         :match-mode :glob})))))
  (testing "a glob that matches nothing real still yields [] (true negative, not error)"
    (is (= [] (map :name (g/search-source sample {:form-type :defn :name-pattern "*zzz*"
                                                   :match-mode :glob})))))
  (testing "exact (no metachars) stays EXACT — no accidental substring widening"
    (is (= [] (map :name (g/search-source sample {:form-type :defn :name-pattern "oo"}))))))

(deftest wildcard-glob-ns-pattern
  (testing "*gamma* substring matches the ns"
    (is (= ["only-here"]
           (map :name (g/search-source ns-gamma-source {:form-type :defn :ns-pattern "*gamma*"
                                                         :match-mode :glob})))))
  (testing "*gamma anchored suffix distinguishes gamma from gammazoid"
    (is (= ["only-here"]
           (map :name (g/search-source ns-gamma-source {:form-type :defn :ns-pattern "*gamma"
                                                         :match-mode :glob}))))
    (is (= []
           (map :name (g/search-source ns-gammazoid-source {:form-type :defn :ns-pattern "*gamma"
                                                             :match-mode :glob})))))
  (testing "literal dots are quoted; * spans a segment"
    (is (= ["only-here"]
           (map :name (g/search-source ns-gamma-source {:form-type :defn :ns-pattern "alpha.*.gamma"
                                                         :match-mode :glob}))))))

(def def-macro-sample
  "(ns sample.tests)\n(deftest checks-invariant (is true))\n(defonce cache (atom {}))\n(defspec roundtrip 100)\n(deftrifecta-from-schema tri {:in :int})\n(println \"top-level call, not a def\")")

(deftest open-classification-surfaces-unknown-def-macros
  (testing "def-prefixed heads classify as themselves; non-def calls stay invisible"
    (is (= [[:ns "sample.tests"]
            [:deftest "checks-invariant"]
            [:defonce "cache"]
            [:defspec "roundtrip"]
            [:deftrifecta-from-schema "tri"]]
           (mapv (juxt :form-type :name)
                 (g/search-source def-macro-sample {}))))))

(deftest open-form-type-filter-matches-unknown-def-macros
  (testing "form-type filter admits unknown def-macro types instead of empty-set rejection"
    (is (= ["checks-invariant"]
           (mapv :name (g/search-source def-macro-sample {:form-type :deftest}))))
    (is (= ["cache"]
           (mapv :name (g/search-source def-macro-sample {:form-type "defonce"})))
        "string spelling coerces identically"))
  (testing "name-pattern alone reaches def-macro forms (was silently 0)"
    (is (= [[:deftest "checks-invariant"]]
           (mapv (juxt :form-type :name)
                 (g/search-source def-macro-sample {:name-pattern "checks-invariant"}))))))

(def kw-registered-sample
  (str "(ns demo.subs\n  (:require [re-frame.core :as rf]))\n"
       "(rf/reg-sub :items (fn [db _] (:items db)))\n"
       "(rf/reg-sub :loading? (fn [db _] (:loading? db)))\n"
       "(rf/reg-event-db ::open-modal (fn [db _] db))\n"
       "(s/def ::parcela int?)\n"
       "(defevent ::baz {:a 1})\n"
       "(defn helper [x] x)\n"
       "(println \"plain call, names nothing\")\n"))

(deftest keyword-registered-forms-are-visible
  (testing "form-type filter reaches (rf/reg-sub :kw ...) — the indexer already names these"
    (is (= ["items" "loading?"]
           (mapv :name (g/search-source kw-registered-sample {:form-type :reg-sub}))))
    (is (= ["open-modal"]
           (mapv :name (g/search-source kw-registered-sample {:form-type "reg-event-db"})))
        "string spelling coerces identically"))
  (testing "alias-qualified heads classify by their BARE name, as carto scan does"
    (is (= #{[:reg-sub "items"] [:reg-sub "loading?"]
             [:reg-event-db "open-modal"] [:def "parcela"] [:defevent "baz"]}
           (into #{} (comp (remove #(= :ns (:form-type %)))
                           (remove #(= "helper" (:name %)))
                           (map (juxt :form-type :name)))
                 (g/search-source kw-registered-sample {})))))
  (testing "a call form that names nothing stays invisible"
    (is (empty? (filter #(= "println" (:form-type %))
                        (g/search-source kw-registered-sample {}))))))

(deftest keyword-registered-name-patterns
  (testing "bare keyword name matches"
    (is (= [[:reg-sub "items"]]
           (mapv (juxt :form-type :name)
                 (g/search-source kw-registered-sample {:name-pattern "items"})))))
  (testing "head-qualified registration spelling matches too (carto qn projection)"
    (is (= [[:reg-sub "loading?"]]
           (mapv (juxt :form-type :name)
                 (g/search-source kw-registered-sample {:name-pattern "reg-sub:loading?"})))))
  (testing "glob over keyword-registered names"
    (is (= #{"items" "loading?"}
           (set (map :name (g/search-source kw-registered-sample
                                            {:form-type :reg-sub
                                             :name-pattern "*"
                                             :match-mode :glob})))))))
