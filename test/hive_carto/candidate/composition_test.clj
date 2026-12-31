(ns hive-carto.candidate.composition-test
  "The composition root really installs the meter, really demands objective
   keys, and really hands ONE budget to both channels.

   Only the two carto-INDEX lookups are redefined: `ns-file` and `union-graph`
   read a live projection a cold test cannot populate. Everything the test
   asserts on — the observer, the metering decorator, the predictor, the
   registry and the identity guard — is really constructed by the form under
   test."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.candidate.action-source :as action-source]
            [hive-carto.candidate.composition :as composition]
            [hive-carto.candidate.meter :as meter]
            [hive-carto.cartography.handlers.candidate-preview :as handler]
            [hive-dsl.result :as r]
            [hive-shape.fs.source-exts :as ext]
            [clojure.java.io :as io]))

(def ^:private tmp-repo (System/getProperty "java.io.tmpdir"))

(defmacro ^:private with-territory
  "Stub ONLY the index lookups; preview-ports itself runs for real."
  [& body]
  `(with-redefs [composition/ns-file
                 (fn [_# _#] (str tmp-repo "/demo/monolith.clj"))
                 composition/union-graph
                 (fn [_# _#] {:nodes #{"demo.monolith/a" "demo.monolith/b"}
                              :edges #{}})]
     ~@body))

(defn- ports-for
  [extra]
  (composition/preview-ports
   (merge {:scope "composition-test"
           :repository tmp-repo
           :source-ns "demo.monolith"
           :findings []
           :objective-keys [:migration-cost]
           :max-moves 4}
          extra)))

(deftest sibling-namespaces-sees-every-dialect-carto-indexes
  ;; Real files on disk in a temp dir — the filter is the subject, so the
  ;; directory listing must be real. Universe from the registry: measured
  ;; 2026-09-14, the literal #"\.clj[cs]?$" here kept .clj/.cljc/.cljs and
  ;; dropped the other seven, so this answered [] for a cljd or bb namespace
  ;; and move-findings reported no candidates AT ALL rather than refusing.
  ;; 2026-10-08: every dialect still gets
  ;; siblings, but only its OWN dialect plus .cljc, never another target.
  (doseq [own-ext ext/clojure-syntax-exts]
    (let [dir  (io/file (System/getProperty "java.io.tmpdir")
                        (str "sibling-dialects-" (subs own-ext 1) "-"
                             (System/currentTimeMillis)))
          _    (.mkdirs dir)
          own  (io/file dir (str "own" own-ext))
          _    (spit own "(ns own)")
          sibs (doall (for [e ext/clojure-syntax-exts
                            :let [f (io/file dir (str "sib_" (subs e 1) e))]]
                        (do (spit f "(ns sib)") [e (.getAbsolutePath f)])))
          _    (spit (io/file dir "notes.md") "not source")]
      (try
        (with-redefs [composition/ns-file (fn [_ _] (.getAbsolutePath own))]
          (let [got (set (composition/sibling-namespaces "s" "own"))]
            (testing (str own-ext " sees its own dialect and .cljc, nothing else")
              (doseq [[e s] sibs]
                (testing s
                  (is (= (contains? (hash-set own-ext ".cljc") e) (contains? got s))))))
            (testing "the source's own file is never its own sibling"
              (is (not (contains? got (.getAbsolutePath own)))))
            (testing "a non-source file is not a destination"
              (is (not (some #(clojure.string/ends-with? % ".md") got))))))
        (finally
          (doseq [f (.listFiles dir)] (.delete ^java.io.File f))
          (.delete dir))))))

;;; ---------------------------------------------------------------------------
;;; Criterion 3 — the meter is really installed on the real observer
;;; ---------------------------------------------------------------------------

(deftest preview-ports-installs-the-meter-on-the-observers-own-overlay
  (with-territory
    (let [result (ports-for {})
          ports (:ok result)]
      (is (r/ok? result) (pr-str result))
      (let [m (:materialization-meter ports)
            port (:overlay-port (:observer ports))]
        (is (meter/meter? m) "the port set carries a meter at all")
        (is (meter/metered-overlay? port)
            "the observer materializes THROUGH the decorator")
        (is (identical? m (:meter port))
            "and the decorator counts into the meter the ports expose")
        (is (= {:meter/status :measured :meter/value 0} (meter/reading m))
            "a freshly built port set has MEASURED zero, never abstained")))))

(deftest an-observer-that-is-not-metered-is-refused
  (testing "dropping the decorator refuses instead of silently disarming"
    (with-territory
      (with-redefs [meter/metered-overlay (fn [inner _m] (r/ok inner))]
        (let [result (ports-for {})]
          (is (r/err? result))
          (is (= :composition/unmetered-observer (:error result)))))))
  (testing "a decorator counting into a meter the ports do NOT expose is refused"
    (with-territory
      (with-redefs [meter/metered-overlay
                    (fn [inner _m]
                      (r/ok (meter/->MeteredOverlay inner (meter/atom-meter))))]
        (let [result (ports-for {})]
          (is (r/err? result)
              "a meter nobody reads makes the zero-materialization literal inert")
          (is (= :composition/unmetered-observer (:error result)))))))
  (testing "a refusal from the decorator constructor is carried, not swallowed"
    (with-territory
      (with-redefs [meter/metered-overlay
                    (fn [_inner _m] (r/err :meter/invalid-meter {:meter nil}))]
        (let [result (ports-for {})]
          (is (= :composition/unmetered-observer (:error result)))
          (is (= :meter/invalid-meter (get-in result [:cause :error]))
              "the composition root names the cause it refused on"))))))

;;; ---------------------------------------------------------------------------
;;; The move budget always ranks on the predicted delta
;;; ---------------------------------------------------------------------------

(deftest a-port-set-without-objective-keys-is-refused
  (with-territory
    (doseq [ks [[] nil [:ok "not-a-keyword"] :not-a-sequence]]
      (let [result (ports-for {:objective-keys ks})]
        (is (r/err? result) (str "must refuse: " (pr-str ks)))
        (is (= :composition/missing-objective-keys (:error result))
            "hash-order ranking is unreachable, not merely unlikely")))))

(deftest the-declared-objectives-and-budget-reach-the-port-set
  (with-territory
    (let [ports (:ok (ports-for {:objective-keys [:cut-edge-count :coupling]
                                 :max-moves 7}))]
      (is (= [:cut-edge-count :coupling] (:objective-keys ports)))
      (is (= 7 (:max-moves ports)))
      (is (satisfies? action-source/ITargetWorldSource
                      (:target-world-source ports))
          "the observed target world arrives through a port")
      (is (action-source/registry?
                     (:action-registry ports))))))

(deftest an-unresolvable-territory-refuses-before-anything-is-built
  (with-territory
    (is (= :composition/invalid-repository
           (:error (ports-for {:repository "/definitely/not/a/directory"})))))
  (with-redefs [composition/ns-file (fn [_ _] nil)
                composition/union-graph (fn [_ _] {:nodes #{} :edges #{}})]
    (is (= :composition/unresolvable-namespace (:error (ports-for {})))))
  (with-redefs [composition/ns-file (fn [_ _] (str tmp-repo "/x.clj"))
                composition/union-graph (fn [_ _] {:nodes #{} :edges #{}})]
    (is (= :composition/unindexed-namespace (:error (ports-for {}))))))

;;; ---------------------------------------------------------------------------
;;; move-findings no longer caps silently
;;; ---------------------------------------------------------------------------

(deftest move-findings-reports-one-finding-per-qn-and-caps-nothing
  (let [qns (into #{} (map #(str "demo.monolith/f" %)) (range 20))]
    (with-redefs [composition/union-graph (fn [_ _] {:nodes qns :edges #{}})
                  composition/sibling-namespaces
                  (fn [_ _] ["src/demo/left.clj" "src/demo/right.clj"])]
      (let [findings (composition/move-findings {:scope "composition-test"
                                                 :source-ns "demo.monolith"})]
        (is (= 20 (count findings))
            "the silent pre-filter is gone; bounding is the budget's job")
        (is (= (vec (sort qns)) (mapv :finding/qn findings))
            "deterministic, in qn order")
        (is (every? #(= :architecture/move (:finding/kind %)) findings))))
    (testing "a namespace with nowhere to move to finds nothing"
      (with-redefs [composition/union-graph (fn [_ _] {:nodes qns :edges #{}})
                    composition/sibling-namespaces (fn [_ _] [])]
        (is (= [] (composition/move-findings
                   {:scope "composition-test"
                    :source-ns "demo.monolith"})))))))

;;; ---------------------------------------------------------------------------
;;; One budget, both channels
;;; ---------------------------------------------------------------------------

(defrecord CapturingRuntime [seen]
  handler/ICandidatePreviewRuntime
  (run-preview [_ _goal config]
    (swap! seen assoc :config config)
    (r/ok :ran)))

(def ^:private a-goal
  {:preview/hit {:qn "demo.monolith/a"}
   :preview/world {:world/carto {:snapshot/id "composition-test"}
                   :world/source {:snapshot/id "/repo"}}})

(defn- drive-runtime
  [finding-limit config]
  (let [seen (atom {})]
    (with-redefs [composition/preview-ports
                  (fn [args] (swap! seen assoc :ports args) (r/ok {:stub true}))
                  handler/preview-runtime
                  (fn [_ports] (->CapturingRuntime seen))
                  composition/with-projection-coordinates
                  (fn [c _ _ _] c)]
      (let [result (handler/run-preview
                    (composition/->ProductionPreviewRuntime
                     "composition-test" "/repo" finding-limit)
                    a-goal config)]
        (assoc @seen :result result)))))

(deftest the-runtime-hands-one-budget-to-both-channels
  (testing "with no declared budget, finding-limit is BOTH the port and the config"
    (let [{:keys [ports config]} (drive-runtime 8 {})]
      (is (= 8 (:max-moves ports)))
      (is (= 8 (:preview/max-proposals config))
          "so either precedence in the FSM yields the same number")))
  (testing "a declared budget is never silently discarded"
    (let [{:keys [ports config]} (drive-runtime 8 {:preview/max-proposals 64})]
      (is (= 64 (:max-moves ports)))
      (is (= 64 (:preview/max-proposals config))))))

(deftest the-runtime-threads-the-declared-objectives-into-the-ports
  (let [{:keys [ports]} (drive-runtime
                         8 {:preview/search-options
                            {:objective-keys [:cut-edge-count]}})]
    (is (= [:cut-edge-count] (:objective-keys ports))
        "the budget ranks on the same objectives the path search does")))

(deftest config-readers-are-total
  (is (= [:cut-edge-count]
         (composition/config-objective-keys
          {:preview/search-options {:objective-keys [:cut-edge-count]}})))
  (is (= [] (composition/config-objective-keys nil)))
  (is (= [] (composition/config-objective-keys "not-a-map")))
  (is (= [] (composition/config-objective-keys
             {:preview/search-options {:objective-keys ["nope"]}})))
  (is (= {:preview/max-proposals 64}
         (#'composition/with-enumeration-budget {:preview/max-proposals 64} 8))
      "a declared budget is never overwritten")
  (is (= {:preview/max-proposals 8}
         (#'composition/with-enumeration-budget {} 8)))
  (is (= {} (#'composition/with-enumeration-budget {} nil))))
