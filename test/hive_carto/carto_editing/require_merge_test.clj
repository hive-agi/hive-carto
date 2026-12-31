(ns hive-carto.carto-editing.require-merge-test
  "CARTO-TX-SPLICE-REVERT instance 3: add-require on a namespace ALREADY
   required must merge the requested :as, answer an honest no-op when nothing
   is missing, and refuse a conflicting alias -- never a silent skip."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as pa]
            [hive-carto.carto-editing.require-merge :as rm]))

(def ^:private src
  "(ns demo.git\n  (:require [hive-mcp.tools.core :refer [mcp-error]]\n            clojure.set\n            [clojure.walk :as walk :rename {prewalk pw}]))\n\n(defn f [] (mcp-error))\n")

(deftest plan-absent-when-ns-not-required
  (is (= {:action :absent} (rm/plan src {:ns "clojure.data" :as "data"})))
  (is (= {:action :absent} (rm/plan "(defn no-ns [] 1)" {:ns "a.b" :as "ab"}))))

(deftest plan-merges-alias-into-refer-entry
  (let [p (rm/plan src {:ns "hive-mcp.tools.core" :as "core"})]
    (is (= :merge (:action p)))
    (is (= {:as "core"} (:added p)))
    (is (str/includes? (:new-content p) "[hive-mcp.tools.core :as core :refer [mcp-error]]"))
    (is (str/includes? (:new-content p) "(defn f [] (mcp-error))") "rest of file intact")))

(deftest plan-merges-alias-into-bare-symbol-entry
  (let [p (rm/plan src {:ns "clojure.set" :as "set"})]
    (is (= :merge (:action p)))
    (is (str/includes? (:new-content p) "[clojure.set :as set]"))))

(deftest plan-unions-refers
  (let [p (rm/plan src {:ns "hive-mcp.tools.core" :refer ["a" "mcp-error"]})]
    (is (= :merge (:action p)))
    (is (str/includes? (:new-content p) ":refer [mcp-error a]"))))

(deftest plan-noop-when-everything-present
  (testing "same alias"
    (is (= {:action :noop :reason :already-required}
           (rm/plan "(ns x (:require [a.b :as ab]))" {:ns "a.b" :as "ab"}))))
  (testing "nothing requested beyond the ns"
    (is (= :noop (:action (rm/plan src {:ns "clojure.set"})))))
  (testing "refers already there"
    (is (= :noop (:action (rm/plan src {:ns "hive-mcp.tools.core" :refer ["mcp-error"]}))))))

(deftest plan-refuses-conflicting-alias
  (is (= {:action :refuse :reason :alias-conflict :have-as "ab"}
         (rm/plan "(ns x (:require [a.b :as ab]))" {:ns "a.b" :as "zz"}))))

(deftest plan-refuses-lossy-rewrite
  (testing "an entry with options libspec->map does not carry is not rewritten"
    (is (= {:action :refuse :reason :unmergeable-libspec}
           (rm/plan src {:ns "clojure.walk" :refer ["postwalk"]})))))

;; -----------------------------------------------------------------------------
;; apply-patch! level: what the transaction reports and writes
;; -----------------------------------------------------------------------------

(defn- tmp-file [content]
  (let [f (java.io.File/createTempFile "require-merge" ".clj")]
    (.deleteOnExit f)
    (spit f content)
    (.getAbsolutePath f)))

(defn- add-core! [f]
  (pa/apply-patch!
   (patch/carto-patch :patch/add-require {:file f :ns "hive-mcp.tools.core" :as "core"})
   {}))

(deftest apply-merges-alias
  (let [f   (tmp-file src)
        res (add-core! f)]
    (is (r/ok? res) (pr-str res))
    (is (str/includes? (slurp f) "[hive-mcp.tools.core :as core :refer [mcp-error]]"))
    (is (true? (-> res :ok :results first :changed?)))
    (is (true? (-> res :ok :results first :merged?)))))

(deftest apply-reports-noop-when-alias-present
  (let [before (str/replace src "[hive-mcp.tools.core :refer" "[hive-mcp.tools.core :as core :refer")
        f      (tmp-file before)
        res    (add-core! f)]
    (is (r/ok? res) (pr-str res))
    (is (= before (slurp f)))
    (is (false? (-> res :ok :results first :changed?)))
    (is (= :add-require (-> res :ok :results first :op)))))

(deftest apply-refuses-different-alias
  (let [before (str/replace src "[hive-mcp.tools.core :refer" "[hive-mcp.tools.core :as tc :refer")
        f      (tmp-file before)
        res    (add-core! f)]
    (is (r/err? res))
    (is (= :add-require-failed (:reason res)))
    (is (= :alias-conflict (get-in res [:detail :reason])))
    (is (= before (slurp f)) "nothing written")))
