(ns hive-carto.carto-editing.event-registrar-uniqueness-test
  "Every hive.events event id hive-carto registers must have exactly ONE
   registrar. The event registry is last-writer-wins, so a second
   registration silently replaces the first handler (an earlier bug report; same defect class as 20260919133659-5a120d41)."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.events :as events]))

(def ^:private reg-event-re
  "A registration call with a literal event keyword: (reg-event :x ...),
   (reg-event-fx :x ...), (ev/reg-event-db :x ...), etc."
  #"\((?:[\w.\-]+/)?reg-event(?:-fx|-db)?\s+(:[\w.\-/!?*<>=+]+)")

(defn- registrations
  "[[event-id file] ...] for every literal reg-event* call under `root`."
  [root]
  (for [^java.io.File f (file-seq (io/file root))
        :when (and (.isFile f)
                   (re-find #"\.clj[cs]?$" (.getName f)))
        [_ kw] (re-seq reg-event-re (slurp f))]
    [kw (str f)]))

(deftest each-event-id-has-one-registrar
  (let [regs  (registrations "src")
        dupes (->> regs
                   (group-by first)
                   (keep (fn [[kw rs]] (when (> (count rs) 1) [kw (mapv second rs)])))
                   (into (sorted-map)))]
    (is (seq regs) "scanner found the src registrations")
    (is (empty? dupes)
        (str "event ids registered more than once (last writer wins): "
             (str/join "; " (map (fn [[k fs]] (str k " in " fs)) dupes))))))

(deftest impact-warning-handler-delegates-the-emitted-payload
  (testing "the bus handler forwards the write-diff payload to propagation"
    (let [seen (promise)
          stub (fn [data] (deliver seen data))
          orig @#'events/try-resolve-sym]
      (with-redefs [events/try-resolve-sym
                    (fn [sym]
                      (if (= sym 'hive-carto.artisan.carto.apply.propagation/handle-impact-warning)
                        stub
                        (orig sym)))]
        (events/handle-carto-impact-warning
         {}
         [:carto/impact-warning {:file         "/x/y.clj"
                                 :changed-fns  ["f"]
                                 :caller-count 2
                                 :project-id   "proj"}])
        (let [data (deref seen 5000 ::timeout)]
          (is (not= ::timeout data) "propagation handler was invoked")
          (is (= "/x/y.clj" (:file data)))
          (is (= ["f"] (:changed-fns data)))
          (is (= "proj" (:scope data)) ":project-id becomes the :scope the handler resolves"))))))
