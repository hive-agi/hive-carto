;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.test-scaffold-test
  "scaffold-test: the pure census and renderer, and the handler behind a stub
   create-file port. The acceptance check is that every rendered mode READS
   and COMPILES: each rendered namespace is evaluated in this JVM against a
   real source namespace."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.handlers.test-scaffold :as handler]
            [hive-carto.cartography.test-scaffold :as scaffold]))

(def ^:private sample-source
  "(ns acme.sample)
   (defn one [x] x)
   (defn- hidden [x] x)
   (defn ^:private also-hidden [x] x)
   (defn multi ([a] a) ([a b & more] [a b more]))
   (def not-a-fn 1)
   (defn zero [] :z)")

(deftrifecta public-fn-census
  scaffold/public-fns
  {:cases [[sample-source [{:name "one" :arities [1]}
                            {:name "multi" :arities [1 2]}
                            {:name "zero" :arities [0]}]]
           ["" []]
           [nil []]
           ["(defn broken [x" []]]
   :gen (gen/fmap (fn [n] (str "(ns a.b) (defn f" n " [x] x)"))
                  (gen/choose 0 99))
   :pred (fn [v] (and (= 1 (count v)) (= [1] (:arities (first v)))))
   :num-tests 30
   :mutations [["keeps-private" (fn [_] [{:name "hidden" :arities [1]}])]
               ["drops-all" (fn [_] [])]]
   :assert (fn []
             (is (= ["one" "multi" "zero"] (mapv :name (scaffold/public-fns sample-source))))
             (is (= [1 2] (:arities (second (scaffold/public-fns sample-source)))))
             (is (= [] (scaffold/public-fns "(defn broken [x"))))})

(deftrifecta mode-parsing
  scaffold/parse-mode
  {:cases [[nil :trifecta] ["" :trifecta] ["facets" :facets]
           [":a-la-carte" :a-la-carte] [:trifecta :trifecta] ["bogus" nil]]
   :gen (gen/elements ["trifecta" "facets" "a-la-carte" nil])
   :pred (fn [v] (contains? (set scaffold/modes) v))
   :num-tests 20
   :mutations [["always-default" (fn [_] :trifecta)]
               ["never-parses" (fn [_] nil)]]
   :assert (fn []
             (is (= :facets (scaffold/parse-mode "facets")))
             (is (= :a-la-carte (scaffold/parse-mode ":a-la-carte")))
             (is (nil? (scaffold/parse-mode "bogus"))))})

;; A real source ns for the compile check, so the rendered test namespaces
;; refer to vars that exist. It is a FILE (test/hive_carto/scaffold_fixture.clj):
;; the rendered skeleton `:require`s it, and require loads from the classpath.
(require 'hive-carto.scaffold-fixture)

(def ^:private fixture-fns
  [{:name "one" :arities [1]} {:name "pair" :arities [1 2]} {:name "zero" :arities [0]}])

(defn- read-all
  "Every form of `text`, read with the reader the compiler uses."
  [text]
  (let [r (java.io.PushbackReader. (java.io.StringReader. text))]
    (loop [acc []]
      (let [f (read {:eof ::eof} r)]
        (if (= ::eof f) acc (recur (conj acc f)))))))

(def ^:private forms-per-fn {:trifecta 1 :facets 1 :a-la-carte 3})

(deftest every-mode-renders-a-namespace-that-compiles
  (doseq [mode scaffold/modes
          :let [test-ns (symbol (str "hive-carto.scaffold-fixture-" (name mode) "-test"))
                text    (scaffold/render {:source-ns "hive-carto.scaffold-fixture"
                                          :test-ns   (str test-ns)
                                          :fns       fixture-fns
                                          :mode      mode})]]
    (testing (str mode)
      (let [forms (read-all text)]
        (is (= (list 'ns test-ns) (take 2 (first forms))) "the ns form comes first")
        (is (= (* (forms-per-fn mode) (count fixture-fns)) (count (rest forms)))
            "one test group per public fn")
        (try
          (binding [*ns* *ns*] (doseq [f forms] (eval f)))
          (is (some? (find-ns test-ns)) "evaluating the skeleton defines its ns")
          (is (seq (filter (comp :test meta) (vals (ns-interns test-ns))))
              "and at least one clojure.test var")
          (finally (remove-ns test-ns)))))))

(deftest facets-put-golden-before-mutation
  (let [text (scaffold/render {:source-ns "a.b" :test-ns "a.b-test"
                               :fns [{:name "f" :arities [1]}] :mode :facets})]
    (is (< (str/index-of text ":type :golden") (str/index-of text ":type :mutation")))))

;; =============================================================================
;; Handler, behind the *create-file* port
;; =============================================================================

(defn- payload [res] (common/result-payload res))

(defn- tmp-project []
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                       "scaffold" (make-array java.nio.file.attribute.FileAttribute 0)))
        src  (io/file root "src" "acme" "sample.clj")]
    (io/make-parents src)
    (spit src sample-source)
    (.getAbsolutePath root)))

(defn- stub-port [calls]
  (fn [p] (swap! calls conj p) {:type "text" :text "{}"}))

(deftest handler-preview-writes-nothing
  (let [dir   (tmp-project)
        calls (atom [])]
    (binding [handler/*create-file* (stub-port calls)]
      (let [p (payload (handler/handle-scaffold-test {:ns "acme.sample" :scope dir :preview? true}))]
        (is (= "acme.sample-test" (:test-ns p)))
        (is (str/ends-with? (:test-file p) "/test/acme/sample_test.clj"))
        (is (= ["one" "multi" "zero"] (:fns p)))
        (is (str/includes? (:content p) "(deftrifecta one-trifecta"))
        (is (empty? @calls) "preview never reaches the write port")))))

(deftest handler-writes-through-the-port-and-narrows-by-qn
  (let [dir   (tmp-project)
        calls (atom [])]
    (binding [handler/*create-file* (stub-port calls)]
      (let [p (payload (handler/handle-scaffold-test {:qn "acme.sample/multi" :scope dir
                                                     :mode "a-la-carte"}))]
        (is (= ["multi"] (:fns p)))
        (is (= 1 (count @calls)))
        (is (str/includes? (:content (first @calls)) "(deftest-mutations multi-mutations"))
        (is (= (:test-file p) (:path (first @calls))))))))

(deftest handler-refusals
  (let [dir   (tmp-project)
        err   (fn [params] (:error (payload (handler/handle-scaffold-test (assoc params :scope dir)))))]
    (binding [handler/*create-file* (fn [_] (throw (ex-info "must not write" {})))]
      (is (str/includes? (err {}) "provide :ns"))
      (is (str/includes? (err {:ns "acme.sample" :mode "nope"}) "unknown mode"))
      (is (str/includes? (err {:ns "acme.absent"}) "no source file"))
      (is (str/includes? (err {:qn "acme.sample/hidden"}) "no public fn"))
      (let [t (io/file dir "test" "acme" "sample_test.clj")]
        (io/make-parents t)
        (spit t "(ns acme.sample-test)")
        (is (str/includes? (err {:ns "acme.sample"}) "already exists"))))))
