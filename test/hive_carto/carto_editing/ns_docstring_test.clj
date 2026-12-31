(ns hive-carto.carto-editing.ns-docstring-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.carto-editing.ns-docstring :as nsd]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn- plan
  "Run the pure planner and flatten its answer to the facts a caller relies on."
  [{:keys [source body keep]}]
  (let [out (nsd/plan-write source body)
        nc  (:new-content out)]
    {:mode      (:mode out)
     :line      (:line out)
     :end-line  (:end-line out)
     :docstring (some-> nc nsd/describe :docstring)
     :kept?     (boolean (some-> nc (str/includes? (or keep ""))))
     :error?    (contains? out :error)}))

(def ^:private with-doc
  "(ns demo\n  \"old\"\n  (:require [clojure.string :as str]))\n\n(defn f [] 1)\n")

(def ^:private examples
  {:replace      {:source with-doc
                  :body   "\"new\""
                  :keep   "(:require [clojure.string :as str])"}
   :insert       {:source "(ns demo\n  (:require [clojure.string :as str]))\n"
                  :body   "\"Added.\""
                  :keep   "(:require [clojure.string :as str])"}
   :leading-form {:source "(def x 1)\n\n(ns demo\n  \"old\")\n"
                  :body   "\"new\""
                  :keep   "(def x 1)"}
   :whole-form   {:source with-doc
                  :body   "(ns demo \"x\")"
                  :keep   ""}
   :bad-literal  {:source with-doc
                  :body   "\"a\" \"b\""
                  :keep   ""}
   :no-ns        {:source "(def x 1)\n"
                  :body   "\"d\""
                  :keep   ""}
   :blank-body   {:source with-doc
                  :body   "  "
                  :keep   ""}})

(deftrifecta ns-docstring-plan plan
  {:golden-path "test/golden/hive-carto/ns-docstring.edn"
   :cases       examples
   :gen         (gen/elements (vec (vals examples)))
   :num-tests   20
   :pred        (fn [out]
                  (and (map? out)
                       (contains? out :error?)
                       (if (= :docstring (:mode out))
                         (and (string? (:docstring out)) (:kept? out))
                         true)))
   :mutations   [["always-nil" (fn [_] nil)]
                 ["docstring-lost" (fn [_] {:mode :docstring :error? false})]]})

(deftest ns-ref-recognises-only-the-ns-form-qn
  (testing "the exact <ns>/ns shape"
    (is (= "my.ns" (nsd/ns-ref "my.ns/ns")))
    (is (= "demo" (nsd/ns-ref "demo/ns"))))
  (testing "everything else is an ordinary qn"
    (is (nil? (nsd/ns-ref "my.ns/nsx")))
    (is (nil? (nsd/ns-ref "my.ns/foo")))
    (is (nil? (nsd/ns-ref "/ns")))
    (is (nil? (nsd/ns-ref "a/b/ns")))
    (is (nil? (nsd/ns-ref "my.ns/ns::x")))
    (is (nil? (nsd/ns-ref nil)))))

(deftest describe-reports-form-extent-and-docstring
  (let [d (nsd/describe with-doc)]
    (is (= "demo" (:ns-name d)))
    (is (= "old" (:docstring d)))
    (is (= [1 3] [(:line d) (:end-line d)])))
  (is (nil? (:docstring (nsd/describe "(ns demo)\n"))))
  (is (nil? (nsd/describe "(def x 1)\n"))))

(deftest docstring-edit-leaves-the-rest-of-the-file-byte-identical
  (let [src "(ns demo\n  \"old\"\n  ;; keep this comment\n  (:require [clojure.string :as str]))\n\n(defn f [] 1)\n"
        out (:new-content (nsd/plan-write src "\"new\""))]
    (is (= (str/replace src "\"old\"" "\"new\"") out))))
