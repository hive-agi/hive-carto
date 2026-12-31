(ns hive-carto.carto-editing.write-seam-test
  "Every carto `dispatch-sync` caller goes through the write-wiring seam, and
   a positional (nameless) write-form reaches the index through :file/write.
   an earlier bug report, hypotheses 20261020185225-69e35ebb and
   20261020185226-7febe580."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.apply.propagation :as propagation]
            [hive-carto.artisan.carto.recipes.tidy :as tidy]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.write-seam :as write-seam]
            [hive-carto.cartography.handlers.comment-ops :as comment-ops]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-carto.cartography.handlers.tx-plan :as tx-plan]
            [hive-dsl.result :as r]))

(defn- temp-clj
  [content]
  (let [f (doto (java.io.File/createTempFile "write-seam-" ".clj") .deleteOnExit)]
    (spit f content)
    (.getPath f)))

(defn- counting-ensure
  "A stub ensure that counts its calls and answers :present."
  [calls]
  (fn [] (swap! calls inc) :present))

(defn- payload [resp]
  (r/rescue {} (json/read-str (or (:text resp) "") :key-fn keyword)))

;; =============================================================================
;; (a) positional write-form dispatches :file/write
;; =============================================================================

(def ^:private contract-src
  (str "(ns scratch.positional (:require [malli.core :as m]))\n"
       "\n"
       "(defn f [x] x)\n"
       "\n"
       "(m/=> f [:=> [:cat :int] :int])\n"))

(defn- recording-dispatch
  "A :file/write dispatcher that records the event and performs the write, the
   way the real handler does."
  [events]
  (fn [[ev params :as event]]
    (swap! events conj event)
    (when (= :file/write ev)
      (spit (:path params) (:content params)))
    {:effects {}}))

(deftest a-positional-write-form-dispatches-file-write
  (let [path   (temp-clj contract-src)
        events (atom [])
        resp   (binding [form-ops/*file-write-dispatch* (recording-dispatch events)]
                 (form-ops/handle-semantic-write-form
                  {:file path :target-line 5
                   :new-body "(m/=> f [:=> [:cat :string] :string])"}))
        writes (filterv #(= :file/write (first %)) @events)]
    (is (not (:isError resp)) (pr-str resp))
    (is (true? (:ok (payload resp))) (pr-str resp))
    (is (= 1 (count writes)) "exactly one :file/write reached the event core")
    (let [[_ params] (first writes)]
      (is (= path (:path params)))
      (is (str/includes? (:content params) "(m/=> f [:=> [:cat :string] :string])"))
      (is (str/includes? (:content params) "(defn f [x] x)") "neighbour kept")
      (is (= (fg/content-hash contract-src) (:expected-hash params))
          "the write is guarded by the hash the splice was computed from"))
    (is (str/includes? (slurp path) "(m/=> f [:=> [:cat :string] :string])"))))

(deftest a-positional-inner-patch-dispatches-file-write
  (let [path   (temp-clj contract-src)
        events (atom [])
        resp   (binding [form-ops/*file-write-dispatch* (recording-dispatch events)]
                 ;; [:cat :int] starts at line 5, col 14
                 (form-ops/handle-semantic-write-form
                  {:file path :target-line 5 :target-col 14
                   :new-body "[:cat :keyword]"}))]
    (is (not (:isError resp)) (pr-str resp))
    (is (= 1 (count (filterv #(= :file/write (first %)) @events))))
    (is (str/includes? (slurp path) "(m/=> f [:=> [:cat :keyword] :int])"))))

(deftest a-positional-preview-dispatches-nothing
  (let [path   (temp-clj contract-src)
        events (atom [])
        resp   (binding [form-ops/*file-write-dispatch* (recording-dispatch events)]
                 (form-ops/handle-semantic-write-form
                  {:file path :target-line 5 :preview? true
                   :new-body "(m/=> f [:=> [:cat :string] :string])"}))]
    (is (not (:isError resp)) (pr-str resp))
    (is (empty? @events))
    (is (= contract-src (slurp path)))))

(deftest a-positional-write-refused-by-the-event-core-is-an-error
  (let [path (temp-clj contract-src)
        resp (binding [form-ops/*file-write-dispatch*
                       (fn [_] {:effects {:carto-conflict {:message "changed on disk"}}})]
               (form-ops/handle-semantic-write-form
                {:file path :target-line 5
                 :new-body "(m/=> f [:=> [:cat :string] :string])"}))]
    (is (= "changed on disk" (:error (payload resp))) (pr-str resp))
    (is (not (:ok (payload resp))))
    (is (= contract-src (slurp path)))))

;; =============================================================================
;; (b) every dispatch-sync caller runs the wiring seam
;; =============================================================================

(deftest form-writes-run-the-seam
  (let [calls (atom 0)
        path  (temp-clj "(ns scratch.seam)\n\n(defn keep-me [] 1)\n")]
    (binding [write-seam/*ensure-write-wiring* (counting-ensure calls)]
      (form-ops/handle-insert-form {:file path :new-body "(defn added [] 2)"
                                    :after "scratch.seam/keep-me"}))
    (is (pos? @calls))))

(deftest tidy-write-runs-the-seam
  (let [calls (atom 0)
        path  (temp-clj "(ns scratch.tidy)\n")]
    (binding [write-seam/*ensure-write-wiring* (counting-ensure calls)]
      (tidy/write-tidy! {:file path :new-content "(ns scratch.tidy)\n\n"}))
    (is (= 1 @calls))))

(deftest comment-delete-write-runs-the-seam
  (let [calls  (atom 0)
        source "(ns scratch.comment)\n;; gone\n"
        path   (temp-clj source)]
    (binding [write-seam/*ensure-write-wiring* (counting-ensure calls)]
      (@#'comment-ops/write-source! path nil (fg/content-hash source)
                                    "(ns scratch.comment)\n"))
    (is (= 1 @calls))
    (is (= "(ns scratch.comment)\n" (slurp path)))))

(deftest tx-plan-emit-runs-the-seam
  (let [calls (atom 0)]
    (binding [write-seam/*ensure-write-wiring* (counting-ensure calls)]
      (tx-plan/emit! :carto.test/write-seam-noop {}))
    (is (= 1 @calls))))

(deftest propagation-dispatch-runs-the-seam
  (let [calls (atom 0)]
    (binding [write-seam/*ensure-write-wiring* (counting-ensure calls)]
      (propagation/dispatch-impact-warning! {:file "/nonexistent/write-seam.clj"
                                             :fn-name "x" :callers []}))
    (is (= 1 @calls))))

(deftest a-throwing-ensure-still-answers-the-dispatcher
  (testing "a broken ensure is logged, never a reason to drop the write"
    (let [d (fn [_] :dispatched)]
      (binding [write-seam/*ensure-write-wiring* (fn [] (throw (ex-info "boom" {})))]
        (is (identical? d (write-seam/ensured d))))))
  (testing "no event core: nothing runs"
    (let [calls (atom 0)]
      (binding [write-seam/*ensure-write-wiring* (counting-ensure calls)]
        (is (nil? (write-seam/ensured nil))))
      (is (zero? @calls)))))
