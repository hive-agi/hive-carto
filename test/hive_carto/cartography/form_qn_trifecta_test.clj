(ns hive-carto.cartography.form-qn-trifecta-test
  "Golden, property and mutation facets for the pure form-address boundary."
  (:require [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.form-qn :as qn]
            [hive-shape.parse.forms :as forms]
            [hive-shape.parse.anchor :as anchor]
            [hive-carto.cartography.handlers.common :as common]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.string :as str]
            [clojure.set :as set]
            [clojure.test.check.properties :as prop]))

(deftrifecta parse-dispatch-edn
  hive-carto.cartography.form-qn/parse
  {:golden-path "test/golden/cartography/form-qn-parse.edn"
   :apply? true
   :cases {:vector ["scene/draw::[::a]" {}]
           :map ["scene/draw::{:k ::v}" {}]
           :short ["defmulti:draw" {:allow-short? true}]
           :no-short ["defmulti:draw" {}]
           :keyword ["scene/draw::::square" {}]
           :slashed-symbol ["scene/draw::a/0" {}]
           :missing ["scene/draw::" {}]
           :bad-base ["scene/draw name" {}]
           :bad-vector ["scene/draw::[::a" {}]
           :trailing ["scene/draw::foo]" {}]}
   :xf #(if (r/ok? %) (:ok %) (get-in % [:error :reason]))
   :gen (gen/let [n (gen/elements ["alpha" "beta" "gamma" "delta"])
                  suffix (gen/elements ["" "::[::a]" "::{:k ::v}" "::)" "::a/0"])
                  allow? gen/boolean]
          [(str "generated.scene/" n suffix) {:allow-short? allow?}])
   :pred #(if (.endsWith ^String (str (get-in % [:error :input])) "::a/0")
            (r/ok? %)
            (or (r/ok? %) (= :dispatch (get-in % [:error :reason]))))
   :num-tests 60
   :mutations [["always-reject" (fn [& _] (r/err {:reason :dispatch}))]
               ["always-accept" (fn [s & _] (r/ok s))]]})

(def fixture-source
  "(ns scene)\n(defn alpha [] 1)\n(defn beta [] 2)\n(defmulti draw identity)\n(defmethod draw [scene-id :centres] [s] s)\n")

(def fixture-forms (forms/addressable-forms fixture-source))

(def fixture-top (qn/top-level-spans fixture-source))

(def family-source
  "A multimethod family whose bare name is ambiguous (review round 3, item
   3): a defmulti, methods with distinct dispatch values, a string and a
   keyword dispatch hive-shape reads as one (\"a\" / :a), and a defn defined
   twice."
  (str "(ns sample.scene)\n"
       "(defn alpha [] 1)\n(defn beta [] 2)\n"
       "(defmulti draw identity)\n(defmethod draw ::square [x] x)\n"
       "(defmethod draw [::a] [x] x)\n"
       "(defmethod draw {:k ::v} [x] x)\n"
       "(defmethod draw \"a\" [x] x)\n"
       "(defmethod draw :a [x] x)\n"
       "(defn alpha [] 3)\n"))

(def family-forms (forms/addressable-forms family-source))

(def family-top (qn/top-level-spans family-source))

(def nested-fixtures
  "[forms top-level] of sources whose anchors name NESTED forms (review round
   3, item 1): inside a reader conditional, a defprotocol, a (comment ...)."
  (into {}
        (map (fn [[k source]]
               [k [(forms/addressable-forms source) (qn/top-level-spans source)]]))
        {:reader-conditional "(ns rc.core)\n\n#?(:clj (defn bar [] 1))\n\n(defn baz [] 2)\n"
         :protocol-member    "(ns p.core)\n\n(defprotocol Shape\n  (area [this])\n  (perimeter [this]))\n\n(defn other [] 1)\n"
         :comment-block      "(ns m.core)\n\n(comment\n  (defn inner [] 1)\n  )\n\n(defn outer [] 2)\n"}))

(def ^:private resolve-original
  "The production resolver, held before a mutant replaces the var root, so a
   mutant can delegate to it for everything it does not break."
  qn/resolve-in-forms)

(defn- every-start-top-level
  "Spans that claim every form starts a top-level node: the resolver as it
   was before decision D1, kept as a mutant."
  [forms]
  (mapv (fn [{:keys [form]}] {:line (:line form) :col (:col form)
                              :end-line (:end-line form) :end-col (:col form)})
        forms))

(deftrifecta resolve-anchor
  hive-carto.cartography.form-qn/resolve-in-forms
  {:golden-path "test/golden/cartography/form-qn-anchor.edn"
   :apply? true
   :cases {:short [fixture-forms fixture-top "alpha"]
           :qualified [fixture-forms fixture-top "scene/beta"]
           :typed [fixture-forms fixture-top "defmulti:draw"]
           :namespace [fixture-forms fixture-top "scene/ns"]
           :dispatch [fixture-forms fixture-top "scene/draw::[scene-id :centres]"]
           :missing [fixture-forms fixture-top "scene/missing"]
           :wrong-dispatch [fixture-forms fixture-top "scene/draw::[:no :such]"]
           :nested-reader-conditional (conj (:reader-conditional nested-fixtures) "rc.core/bar")
           :nested-protocol-member (conj (:protocol-member nested-fixtures) "p.core/area")
           :nested-comment (conj (:comment-block nested-fixtures) "m.core/inner")
           :top-level-control (conj (:comment-block nested-fixtures) "m.core/outer")
           :ambiguous-family [family-forms family-top "sample.scene/draw"]
           :duplicate-defs [family-forms family-top "sample.scene/alpha"]}
   :xf #(if (r/ok? %) (select-keys (:ok %) [:line :type :name])
            (select-keys (:error %) [:type :candidates :duplicates :enclosing :suggestions]))
   :gen (gen/let [id (gen/elements ["defn" "defmulti" "defmethod"])]
          (let [source (str "(ns generated.scene)\n(" id " target"
                            (if (= id "defmethod") " :key [x] x)\n"
                                " [x] x)\n"))
                candidates (forms/addressable-forms source)
                chosen (some #(when (= "target" (get-in % [:form :name])) %) candidates)
                address (some-> chosen :anchors first anchor/anchor->string)]
            [candidates (qn/top-level-spans source) (or address "generated.scene/missing")]))
   :pred #(and (r/ok? %)
               (= 2 (get-in % [:ok :line]))
               (= "target" (get-in % [:ok :name])))
   :num-tests 60
   :mutations [["always-missing" (fn [& _] (r/err {:type :carto/anchor-not-found}))]
               ["always-first" (fn [entries & _] (r/ok (:form (first entries))))]
               ["no-top-level-check" (fn [forms _ input]
                                       (resolve-original forms (every-start-top-level forms) input))]
               ["bare-candidates" (fn [forms top input]
                                    ;; fdab7fd's shape: spellings without the
                                    ;; line that tells the reader which form.
                                    (let [out (resolve-original forms top input)]
                                      (if (get-in out [:error :candidates])
                                        (update-in out [:error :candidates] #(mapv :anchor %))
                                        out)))]]})

(def ^:private collision-palette
  "Forms that collide on purpose: a multimethod family, dispatch values
   hive-shape reads as one (\"a\" / :a), an aliased multimethod, and the same
   defn twice when the generator picks it twice."
  ["(defmulti draw identity)" "(defmethod draw ::square [x] x)"
   "(defmethod draw [::a] [x] x)" "(defmethod draw \"a\" [x] x)"
   "(defmethod draw :a [x] x)" "(defn alpha [] 1)" "(defn beta [] 2)"
   "(defmethod ig/init-key ::db [k v] v)" "(defmethod ig/init-key :cache [k v] v)"])

(defspec ambiguity-candidates-resolve-to-the-form-they-name 100
  ;; Review round 3, item 3 (decision D3): every candidate an ambiguity
  ;; lists, fed back as the anchor, resolves to exactly the form it was
  ;; listed for; a spelling listed under :duplicates refuses again as a
  ;; duplicate. An unambiguous anchor resolves to the very form it was taken
  ;; from.
  (prop/for-all [picked (gen/vector (gen/elements collision-palette) 1 8)
                 which  gen/nat
                 nth-a  gen/nat]
    (let [source  (str "(ns fam.scene)\n" (str/join "\n" picked) "\n")
          entries (forms/addressable-forms source)
          top     (qn/top-level-spans source)
          targets (vec (remove #(= :ns (get-in % [:form :type])) entries))
          target  (targets (mod which (count targets)))
          spells  (vec (sort (map anchor/anchor->string (:anchors target))))
          address (spells (mod nth-a (count spells)))
          result  (qn/resolve-in-forms entries top address)
          again   #(qn/resolve-in-forms entries top %)]
      (if (r/ok? result)
        (= (get-in target [:form :line]) (:line (:ok result)))
        (let [{:keys [type candidates duplicates]} (:error result)
              listed (set (concat (map :line candidates) (mapcat :lines duplicates)))]
          (and (= :carto/anchor-ambiguous type)
               (contains? listed (get-in target [:form :line]))
               (every? (fn [{:keys [anchor line]}]
                         (let [back (again anchor)]
                           (and (r/ok? back) (= line (:line (:ok back))))))
                       candidates)
               (every? (fn [{:keys [anchor lines]}]
                         (let [back (again anchor)]
                           (and (= :carto/anchor-ambiguous (get-in back [:error :type]))
                                (set/subset? (set lines)
                                             (set (mapcat :lines (get-in back [:error :duplicates])))))))
                       duplicates)))))))

(deftrifecta coerce-qn-entities
  hive-carto.cartography.handlers.common/coerce-qn
  {:golden-path "test/golden/cartography/coerce-qn.edn"
   :apply? true
   :cases {:decoded ["app.core/f::[&lt;]" {}]
           :numeric ["app.core/f::[&#x3c;]" {}]
           :amp ["app.core/f::&amp;" {}]
           :short ["defn:alpha" {:allow-short? true}]
           :no-short ["defn:alpha" {}]
           :invalid ["app.core/f::[unbalanced" {}]}
   :xf #(if (r/ok? %) (:ok %) (get-in % [:error :reason]))
   :gen (gen/let [n (gen/elements ["alpha" "beta" "gamma"])
                  dispatch (gen/elements ["" "::[&#x3c;]" "::[&lt;]" "::)"])]
          [(str "generated.scene/" n dispatch) {}])
   :pred #(if (r/ok? %)
            (let [decoded (:ok %)]
              (and (string? decoded)
                   (r/ok? (common/coerce-qn decoded))
                   (= decoded (:ok (common/coerce-qn decoded)))))
            (contains? #{:shape :dispatch :entity}
                       (get-in % [:error :reason])))
   :num-tests 50
   :mutations [["never-decode" (fn [s & _] (r/ok s))]
               ["always-reject" (fn [& _] (r/err {:reason :shape}))]]})
