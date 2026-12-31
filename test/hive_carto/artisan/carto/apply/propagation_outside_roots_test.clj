(ns hive-carto.artisan.carto.apply.propagation-outside-roots-test
  "A foreign write's immediate re-index found zero rows for the written file.
   Two different facts used to arrive as one error:

     - the file lies OUTSIDE every source root of its scope, so no scan ever
       indexes it: the write landed and there is nothing to verify;
     - the file lies inside a root and the scan still produced no row for it:
       a real failure, its declarations are not resolvable by qn.

   an earlier bug report."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.artisan.carto.apply.propagation :as prop]
            [hive-carto.artisan.carto.apply.propagation.source-roots :as roots]
            [hive-carto.cartography.lang.stub-tier :as stub]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private cases
  {"outside"        ["/p/test/resources/probe/typed.py" ["/p/src" "/p/dev"]]
   "inside"         ["/p/src/acme/typed.py" ["/p/src" "/p/dev"]]
   "prefix-sibling" ["/p/srcx/typed.py" ["/p/src"]]
   "root-itself"    ["/p/src" ["/p/src"]]
   "no-roots"       ["/p/src/typed.py" []]
   "nil-roots"      ["/p/src/typed.py" nil]})

(deftrifecta zero-row-reason
  hive-carto.artisan.carto.apply.propagation.source-roots/zero-row-reason
  {:golden-path "test/golden/artisan/carto/apply/propagation/zero-row-reason.edn"
   :cases       cases
   :apply?      true
   :gen         (gen/elements (vals cases))
   :pred        #{:outside-source-roots :no-rows-in-root :roots-unknown}
   :num-tests   50
   :mutations   [["always-error"  (fn [_ _] :no-rows-in-root)]
                 ["string-prefix" (fn [f rs] (cond (empty? rs) :roots-unknown
                                                    (some #(.startsWith (str f) (str %)) rs) :no-rows-in-root
                                                    :else :outside-source-roots))]]})

(defn- project!
  "A scope whose only source root is src/. scratch/ is no root: note that
   test/ would be one (the on-disk src/test/dev fallback adds it)."
  []
  (let [d (str (java.nio.file.Files/createTempDirectory
                "outside-roots" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (.mkdirs (io/file d "src" "acme"))
    (.mkdirs (io/file d "scratch"))
    (spit (io/file d "deps.edn") "{:paths [\"src\"]}")
    d))

(defn- reindex [d file]
  (#'prop/foreign-index-file-now!
   {:tier      (stub/toy-tier)
    :file-path file
    :scope     d
    :scan-fn   (fn [_] {:strategy :cold :indexed? true
                        :report {:provider :toy :files 1 :forms 4 :entries 4
                                 :edges-committed 0 :edges-dropped 0 :warnings []}})
    :count-fn  (fn [_ _] 0)}))

(deftest a-file-outside-every-source-root-is-ok-and-says-so
  (let [d   (project!)
        out (reindex d (str d "/scratch/probe.toy"))]
    (is (true? (:ok? out)) "the write landed; there is nothing a scan could index")
    (is (= :outside-source-roots (:reason out)))
    (is (zero? (:forms-indexed out)))
    (is (false? (:verified? out)))
    (is (nil? (:error out)))
    (is (re-find #"outside every source root" (str (:note out))))))

(deftest a-zero-row-file-inside-a-root-still-errors
  (let [d   (project!)
        out (reindex d (str d "/src/acme/probe.toy"))]
    (is (false? (:ok? out)))
    (is (re-find #"NOT resolvable by qn" (:error out)))
    (is (nil? (:reason out)))))

(deftest roots-are-compared-by-path-segment
  (testing "a sibling directory sharing the root's prefix is outside"
    (is (= :outside-source-roots (roots/zero-row-reason "/p/srcx/a.py" ["/p/src"])))))
