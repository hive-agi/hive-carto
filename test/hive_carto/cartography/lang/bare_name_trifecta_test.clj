(ns hive-carto.cartography.lang.bare-name-trifecta-test
  "Schema, property and mutation checks for bare-name resolution. The friction:
   Go declarations carry no :line, so a write-form by bare name built a
   positional target with a nil line and died on (dec nil) with
   `Cannot invoke \"Object.getClass()\" because \"x\" is null`."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-schemas.test :as hst]
            [hive-carto.cartography.lang.bare-name :as bare]))

(def ^:private go-parse-dex {:go/kind :go/func :name "ParseDex"})

(def ^:private cases
  [{:decls [{:name "double" :line 6 :end-line 8 :container ""}] :qn "double"}
   {:decls [go-parse-dex] :qn "ParseDex"}
   {:decls [(with-meta {:go/kind :go/func :name "LastChanged"} {:line 3})] :qn "LastChanged"}
   {:decls [(with-meta {:name "M"} {:line 9 :container "T"})
            (with-meta {:name "M"} {:line 14 :container "U"})] :qn "T.M"}
   {:decls [{:name "M" :line 9 :container "T"} {:name "M" :line 14 :container "U"}] :qn "M"}
   {:decls [{:name "a" :line 1}] :qn "nope"}
   {:decls [{:name "f" :line 0}] :qn "f"}])

(def ^:private expected
  [{:line 6} :unpositioned-declaration {:line 3} {:line 9}
   :ambiguous-name :no-such-declaration :unpositioned-declaration])

(def ^:private Case (into [:enum] cases))

(defn- resolve-case [{:keys [decls qn]}] (bare/resolve-bare-name decls qn "/p/f.go"))

(defn- resolution-law
  [c out]
  (let [want (nth expected (.indexOf ^java.util.List cases c))]
    (if (keyword? want) (= want (:reason out)) (= want out))))

(hst/deftrifecta-from-schema resolve-bare-name-contract
  #'resolve-case
  {:in Case
   :out bare/Resolution
   :rel resolution-law
   :contract true
   :num-tests 40
   :seed 0
   :n-cases 7})

(def ^:private gen-decl
  (gen/let [name   (gen/elements ["f" "g" "ParseDex"])
            line   (gen/one-of [(gen/return nil) (gen/choose -2 40)])
            on-meta gen/boolean]
    (if on-meta
      (with-meta {:name name} (when line {:line line}))
      (cond-> {:name name} line (assoc :line line)))))

(defspec a-resolution-never-carries-a-missing-or-non-positive-line 200
  (prop/for-all [decls (gen/vector gen-decl 0 5)
                 qn    (gen/elements ["f" "g" "ParseDex" "T.f"])]
    (let [out (bare/resolve-bare-name decls qn "/p")]
      (or (:error out) (pos-int? (:line out))))))

(deftest split-member-reads-both-separators
  (is (= ["T" "M"] (bare/split-member "T::M")))
  (is (= ["T" "M"] (bare/split-member "T.M")))
  (is (nil? (bare/split-member "M")))
  (is (nil? (bare/split-member "T::"))))
