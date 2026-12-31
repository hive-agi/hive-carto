(ns hive-carto.cartography.callers-kondo-parity-test
  "carto_callers and clj-kondo's var-usages are two readings of one source and
   must agree.

   Locks CARTO-CALLERS-ZERO: the carto lab
   saw `carto_callers` answer 0 where `carto_refs` found 4. A scratch tree is
   scanned into a fixture-owned :carto slot, its edges are read back through
   the SAME primitive `carto-callers` uses (`neighbor-rows :in`), and the
   caller set is compared with clj-kondo's usage list for the same files.
   Snippet reads are redef'd so only the edge layer is under test, and the
   kondo set is asserted literally first so an empty-equals-empty run cannot
   pass."
  (:require [clj-kondo.core :as kondo]
            [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.read.edge-helpers :as edges]
            [hive-carto.artisan.carto.read.neighbors :as nb]
            [hive-carto.cartography.test-support.carto-sandbox :as sandbox]))

(def ^:private scope "carto-sandbox")

(def ^:private tree
  {"src/demo/alpha.clj"
   (str "(ns demo.alpha)\n"
        "(defn inc1 [x] (inc x))\n"
        "(defn unused [x] x)\n")
   "src/demo/beta.clj"
   (str "(ns demo.beta (:require [demo.alpha :as a]))\n"
        "(defn twice [x] (a/inc1 (a/inc1 x)))\n"
        "(defn once [x] (a/inc1 x))\n")
   "src/demo/gamma.clj"
   (str "(ns demo.gamma (:require [demo.alpha :as a] [demo.beta :as b]))\n"
        "(defn chain [x] (b/twice (a/inc1 x)))\n")})

(defn- kondo-callers
  "Caller qns clj-kondo reports for `qn` under `root`: one per enclosing var
   that uses it. A usage with no :from-var is an ns-form mention, which this
   tree does not produce (aliases only)."
  [root qn]
  (let [[ns-str name-str] (str/split qn #"/" 2)
        usages (-> (kondo/run! {:lint   [(str root "/src")]
                                :config {:analysis true}})
                   :analysis
                   :var-usages)]
    (->> usages
         (filter #(and (= ns-str (str (:to %)))
                       (= name-str (str (:name %)))
                       (:from-var %)))
         (map #(str (:from %) "/" (:from-var %)))
         set)))

(defn- carto-callers
  "Caller qns the fixture slot answers for `qn`, through the neighbor
   primitive under carto-callers, with the qn resolved from the scan's own id
   map and neighbor ids mapped back through it."
  [{:keys [scan]} qn]
  (let [ids     (:ids scan)
        id->qn  (set/map-invert ids)
        resolve (fn [q _] (when-let [id (get ids q)] {:entry-ids [id]}))]
    (with-redefs [edges/prefetch-entries (constantly {})
                  edges/edge->row        (fn [nid conf _] {:qn nid :id nid :confidence conf})]
      (->> (nb/neighbor-rows :in {:qn qn :scope scope} resolve)
           (map (comp #(get id->qn % %) :id))
           set))))

(deftest callers-agree-with-kondo-var-usages
  (let [result (sandbox/run!
                {:tree tree :scan? true}
                (fn [{:keys [root scan] :as ctx}]
                  {:kondo-inc1   (kondo-callers root "demo.alpha/inc1")
                   :carto-inc1   (carto-callers ctx "demo.alpha/inc1")
                   :kondo-unused (kondo-callers root "demo.alpha/unused")
                   :carto-unused (carto-callers ctx "demo.alpha/unused")
                   :kondo-twice  (kondo-callers root "demo.beta/twice")
                   :carto-twice  (carto-callers ctx "demo.beta/twice")
                   :edges        (get-in scan [:analysis :call-graph])}))
        value  (:value result)]
    (is (= :ok (:status result)) (pr-str result))
    (is (nil? (get-in result [:scan :analysis :error])))
    (is (pos? (:edges value)) "the scan wrote call edges; an empty slot would compare nothing")

    (testing "the oracle has substance before any parity claim"
      (is (= #{"demo.beta/twice" "demo.beta/once" "demo.gamma/chain"} (:kondo-inc1 value)))
      (is (= #{"demo.gamma/chain"} (:kondo-twice value)))
      (is (= #{} (:kondo-unused value))))

    (testing "carto_callers answers the kondo set, per qn"
      (is (= (:kondo-inc1 value) (:carto-inc1 value)))
      (is (= (:kondo-twice value) (:carto-twice value)))
      (is (= (:kondo-unused value) (:carto-unused value))))

    (is (every? true? (vals (:teardown result))))))
