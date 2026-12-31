(ns hive-carto.artisan.carto.recipes.split-ns-test
  "Regression tests for the split-ns facade emitter.

   Contract under test: the emitted facade source is readable Clojure and the
   ns docstring round-trips through the reader byte-identically, whatever the
   docstring contains."
  (:require [clojure.test :refer [deftest is]]
            [hive-carto.artisan.carto.recipes.split-ns :as split-ns]))

(def ^:private tricky-doc
  "Docstring fixture carrying BOTH a double quote and a backslash."
  "Facade re-exporting \"demo\" - win path C:\\tmp\\x, regex \\d+")

(def ^:private demo-partition
  [{:target-ns "demo.foo" :source-qns ["demo/alpha" "demo/beta"]}
   {:target-ns "demo.bar" :source-qns ["demo/gamma"] :visibility :private}])

(defn- facade
  "Rendered facade source for docstring `doc` over `demo-partition`."
  [doc]
  (split-ns/preview-facade
   {:source-ns     "demo"
    :source-ns-doc doc
    :partition     demo-partition}))

(defn- read-all-forms
  "Every top-level form of `source`, as data. Throws when `source` is not
   readable Clojure."
  [source]
  (binding [*read-eval* false]
    (with-open [rdr (java.io.PushbackReader. (java.io.StringReader. source))]
      (doall (take-while #(not= ::eof %)
                         (repeatedly #(read {:eof ::eof :read-cond :allow} rdr)))))))

(deftest tricky-docstring-round-trips-through-the-reader
  (let [forms   (read-all-forms (facade tricky-doc))
        ns-form (first forms)]
    (is (= 4 (count forms))
        "ns form + one def per re-exported qn — all read back as live forms")
    (is (= 'ns (first ns-form)))
    (is (= 'demo (second ns-form)))
    (is (= tricky-doc (nth ns-form 2))
        "docstring with a double quote and a backslash survives the reader intact")))

(deftest facade-requires-every-target-ns
  (let [ns-form (first (read-all-forms (facade tricky-doc)))
        require-clause (first (filter #(and (seq? %) (= :require (first %)))
                                      (drop 2 ns-form)))]
    (is (= '[[demo.foo :as foo] [demo.bar :as bar]]
           (vec (rest require-clause)))
        "libspecs render as data, one per partition entry, in partition order")))

(deftest facade-re-exports-carry-visibility
  (let [defs (->> (read-all-forms (facade tricky-doc))
                  (filter #(and (seq? %) (= 'def (first %)))))]
    (is (= '[alpha beta gamma] (mapv second defs)))
    (is (= '[foo/alpha foo/beta bar/gamma] (mapv #(nth % 2) defs)))
    (is (= [nil nil true] (mapv #(:private (meta (second %))) defs))
        ":private partition entries emit ^:private re-exports")))

(deftest plain-and-absent-docstrings-still-emit-a-readable-ns
  (let [plain     "Thin facade."
        with-doc  (first (read-all-forms (facade plain)))
        no-doc    (first (read-all-forms (facade nil)))]
    (is (= plain (nth with-doc 2)))
    (is (= :require (first (nth no-doc 2)))
        "a blank/absent docstring emits no doc slot at all")))
