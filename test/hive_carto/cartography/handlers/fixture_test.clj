(ns hive-carto.cartography.handlers.fixture-test
  "The fixture commands at the boundary: the fixture library and the index
   purge are recording doubles bound through the handler's seams, so these
   assert what each port RECEIVED and never touch git or the live index."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.fixture :as fixture]))

(defn- payload [r] (some-> (:text r) (json/read-str :key-fn keyword)))

(defn- stub-api
  "A fixture library double over an in-memory registry. Records every call."
  []
  (let [runs  (atom {})
        calls (atom [])]
    {:calls calls
     :api   {'open!     (fn [{:keys [repo run-id baseline]}]
                          (let [run {:fixture "toy" :repo repo
                                     :baseline (or baseline "baseline")
                                     :baseline-sha "b0" :branch (str "fx-" (or run-id "r1"))
                                     :path "/tmp/hive-fixtures/toy/fx-r1"
                                     :project-id (str "toy@fx-" (or run-id "r1"))
                                     :system ::git}]
                            (swap! calls conj [:open! repo])
                            (swap! runs assoc (:project-id run) run)
                            run))
             'lookup    (fn [pid] (get @runs pid))
             'open-runs (fn [] (mapv #(dissoc % :system) (vals @runs)))
             'drift     (fn [run] (swap! calls conj [:drift (:project-id run)])
                          {:clean? true :head "b0" :files []})
             'reset!    (fn [run] (swap! calls conj [:reset! (:project-id run)]) run)
             'close!    (fn [run {:keys [reap-fn]}]
                          (swap! calls conj [:close! (:project-id run)])
                          (swap! runs dissoc (:project-id run))
                          {:closed? true :project-id (:project-id run)
                           :reaped (reap-fn (:project-id run))})}}))

(defmacro ^:private with-stub
  [[api-sym purged-sym] & body]
  `(let [s# (stub-api)
         ~purged-sym (atom [])
         ~api-sym s#]
     (binding [fixture/*fixture-api* (:api s#)
               fixture/*purge-index* (fn [scope#] (swap! ~purged-sym conj scope#)
                                       {:entries 2 :edges 1})]
       ~@body)))

(deftest open-answers-the-run-scope-and-no-system-handle
  (with-stub [s _purged]
    (let [r (payload (fixture/handle-fixture-open {:directory "/repo/toy" :run-id "r1"}))]
      (is (= "toy@fx-r1" (:scope r)))
      (is (= "/tmp/hive-fixtures/toy/fx-r1" (:path r)))
      (is (nil? (:system r)) "the yggdrasil handle never crosses the wire")
      (is (= ["once per fixture: carto auto :directory /repo/toy"
              "per run, after edits: carto auto :directory /tmp/hive-fixtures/toy/fx-r1"]
             (:next-steps r))
          "the fixture is indexed once; a run indexes only its delta")
      (is (= [[:open! "/repo/toy"]] @(:calls s))))))

(deftest open-needs-a-directory
  (with-stub [_s _purged]
    (is (re-find #":directory" (:text (fixture/handle-fixture-open {}))))))

(deftest reset-purges-the-run-index-then-re-forks
  (with-stub [s purged]
    (fixture/handle-fixture-open {:directory "/repo/toy" :run-id "r1"})
    (let [r (payload (fixture/handle-fixture-reset {:scope "toy@fx-r1"}))]
      (is (= ["toy@fx-r1"] @purged))
      (is (= {:entries 2 :edges 1} (:purged r)))
      (is (some #{[:reset! "toy@fx-r1"]} @(:calls s)))
      (is (true? (get-in r [:drift :clean?]))))))

(deftest close-drops-the-run-and-purges-exactly-its-scope
  (with-stub [s purged]
    (fixture/handle-fixture-open {:directory "/repo/toy" :run-id "r1"})
    (let [r (payload (fixture/handle-fixture-close {:scope "toy@fx-r1"}))]
      (is (true? (:closed? r)))
      (is (= ["toy@fx-r1"] @purged))
      (is (some #{[:close! "toy@fx-r1"]} @(:calls s)))
      (is (empty? (:runs (payload (fixture/handle-fixture-list {}))))))))

(deftest a-scope-the-registry-did-not-mint-is-never-purged
  (with-stub [s purged]
    (fixture/handle-fixture-open {:directory "/repo/toy" :run-id "r1"})
    (doseq [scope ["hive-carto" "toy" "toy@fx-nope" nil]
            handler [fixture/handle-fixture-reset fixture/handle-fixture-close
                     fixture/handle-fixture-drift]]
      (let [r (payload (handler {:scope scope}))]
        (is (re-find #"not an open fixture run" (str (:error r)))
            (str (pr-str scope) " is refused"))))
    (is (empty? @purged) "no purge ever ran")
    (is (= [[:open! "/repo/toy"]] @(:calls s)) "no reset or close reached the library")))

(deftest a-missing-library-names-the-inject-to-run
  (binding [fixture/*fixture-api* {}]
    (doseq [r [(fixture/handle-fixture-open {:directory "/repo/toy"})
               (fixture/handle-fixture-list {})
               (fixture/handle-fixture-close {:scope "toy@fx-r1"})]]
      (is (re-find #"hot.*inject" (str (:error (payload r))))))))
