(ns hive-carto.candidate.transposition-test
  "[CANDIDATE-TRANSPOSITION] the candidate path space is a DAG, not a tree.

   Fixture semantics are REAL ordering semantics, not a stub of the answer: a
   world is the map file -> ordered vector of qns applied to that file, so
   moves in different files commute and moves sharing a file do not. The
   observed target world is derived from that state, never from the key."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.candidate.certified-action :as certified]
            [hive-carto.candidate.chaining :as chaining]
            [hive-carto.candidate.meter :as meter]
            [hive-carto.candidate.pareto :as pareto]
            [hive-carto.candidate.transposition :as tt]
            [hive-contracts.candidate.world :as world]
            [hive-dsl.result :as r]))

;;; ---------------------------------------------------------------------------
;;; Fixture: worlds from ordered per-file state
;;; ---------------------------------------------------------------------------

(defn- snap [system h]
  {:snapshot/system system
   :snapshot/id (str (name system) "-" (subs h 0 12))
   :snapshot/hash h
   :snapshot/lineage "transposition"
   :snapshot/as-of (str (name system) "-as-of-" (subs h 0 12))})

(defn- state-world [state]
  (let [h (world/sha256 (into (sorted-map) state))]
    (:ok (world/seal-world
          {:world/version 1
           :world/source (snap :git h)
           :world/carto (snap :carto h)
           :world/action-algebra (snap :action-algebra h)}))))

(def ^:private metric-source
  {:snapshot/system :carto :snapshot/id "carto-e"
   :snapshot/hash (apply str (repeat 64 "e"))
   :snapshot/lineage "transposition" :snapshot/as-of "carto-as-of-e"})

(def ^:private objectives
  {:cut-edge-count {:metric/value 4 :metric/source metric-source
                    :metric/status :measured}})

(def ^:private proven
  {:tier :structural :verdict :proven :obligations #{}
   :anchors #{"demo/f"} :evidence {:statuses {:structural :ok}}})

(defn- action [{:keys [qn file]}]
  {:adt/type :Action :adt/variant :action/move-form :qn qn :to-file file})

(defn- edge! [source target mv]
  (:ok
   (certified/admit
    {:plan-result
     (r/ok {:action (action mv)
            :law {:ok? true :violations [] :blocking []}
            :patch {:adt/type :CartoPatch :adt/variant :patch/replace-form
                    :qn (:qn mv) :file (:file mv)
                    :new-body "(defn f [] :moved)"}
            :patch-status :compiled
            :consequence {:executable? true :op-count 1
                          :files-touched #{(:file mv)}}
            :reversible? true})
     :certificate proven
     :behavior {:verdict :not-required :required? false}
     :required-tier :structural
     :source-world source
     :target-world target})))

(defn- path-state [moves-by-qn path]
  (reduce (fn [st e]
            (let [mv (moves-by-qn (get-in e [:edge/action :qn]))]
              (update st (:file mv) (fnil conj []) (:qn mv))))
          {} (:path/edges path)))

(defn- root-path []
  (let [w (state-world {})]
    (:ok (pareto/make-candidate-path
          {:source w :target w :edges [] :baseline objectives
           :objectives objectives :migration-cost 1
           :value {:preview/partition-id "layout-1"}}))))

(defn- moves [files]
  (mapv (fn [i f] {:qn (str "demo.n" i "/f") :file f}) (range) files))

(defn- edge-source
  "Next-edge source over `mvs`. Every edge it builds is one CERTIFICATION,
   counted on `m`. With `prune?` the sleep-set rule refuses a transposed
   order before it is certified."
  [mvs m prune? depends? depth]
  (let [by-qn (into {} (map (juxt :qn identity)) mvs)
        footprint (fn [a] (when (by-qn (:qn a)) (tt/action-footprint a)))]
    (:ok
     (chaining/fn-next-edge-source
      (fn [path]
        (let [acted (chaining/edge-qns path)
              st (path-state by-qn path)]
          (r/ok
           (if (>= (count (:path/edges path)) depth)
             []                         ; exhausted at the depth limit
             (into []
                   (comp (remove #(acted (:qn %)))
                         (filter #(or (not prune?)
                                      (tt/canonical-successor?
                                       footprint depends? path (action %))))
                         (map (fn [mv]
                                (meter/record-materialization! m)
                                (edge! (:path/target path)
                                       (state-world
                                        (update st (:file mv) (fnil conj [])
                                                (:qn mv)))
                                       mv))))
                   mvs)))))))))

(defn- run-search
  [mvs {:keys [depth transposition? prune? depends?]}]
  (let [m (meter/atom-meter)
        expansions (atom 0)
        expand (:ok (chaining/path-expander
                     (edge-source mvs m prune? depends? depth)))
        counted (fn [p] (swap! expansions inc) (expand p))
        t0 (System/nanoTime)
        result (pareto/search-candidate-paths
                [(root-path)] counted
                (cond-> {:objective-keys [:cut-edge-count]
                         :max-path-length depth
                         :max-depth (inc depth)
                         :beam-width 100000
                         :max-explored 100000
                         :max-results 100000
                         :transposition? (boolean transposition?)}
                  depends? (assoc :depends? depends?)))
        ms (/ (- (System/nanoTime) t0) 1e6)
        report (:ok result)
        paths (:path-search/results report)]
    {:ok? (r/ok? result)
     :report report
     :paths paths
     :expanded @expansions
     :certified (meter/measured-count (meter/reading m))
     :ms ms
     :destinations (into #{} (map #(get-in % [:path/target :world/hash])) paths)
     :at-depth (frequencies (map #(count (:path/edges %)) paths))}))

(defn- choose2 [n] (/ (* n (dec n)) 2))

;;; ---------------------------------------------------------------------------
;;; Acceptance
;;; ---------------------------------------------------------------------------

(deftest depth-2-over-n-commuting-moves-yields-n-choose-2-destinations
  (doseq [n [3 5 8]]
    (let [mvs (moves (vec (map #(str "src/f" % ".clj") (range n))))
          off (run-search mvs {:depth 2})
          on (run-search mvs {:depth 2 :transposition? true})
          pruned (run-search mvs {:depth 2 :transposition? true :prune? true})]
      (is (:ok? off)) (is (:ok? on)) (is (:ok? pruned))
      (testing (str "n=" n " tree search pays every ordering")
        (is (= (* n (dec n)) (get (:at-depth off) 2))))
      (testing (str "n=" n " transposition table keeps one path per SET")
        (is (= (choose2 n) (get (:at-depth on) 2)))
        (is (= (* n (dec n)) (+ (choose2 n)
                                (:path-search/transpositions (:report on))))
            "every dropped child is counted, never silently absent"))
      (testing (str "n=" n " the same destinations either way")
        (is (= (:destinations off) (:destinations on) (:destinations pruned))))
      (testing (str "n=" n " certification count drops, read off the meter")
        (is (= (+ n (* n (dec n))) (:certified off)))
        (is (= (+ n (choose2 n)) (:certified pruned)))
        (is (< (:certified pruned) (:certified off)))))))

(deftest a-shared-file-pair-is-not-collapsed
  (let [mvs [{:qn "demo.a/f" :file "src/shared.clj"}
             {:qn "demo.b/f" :file "src/shared.clj"}]
        on (run-search mvs {:depth 2 :transposition? true :prune? true})]
    (is (= 2 (get (:at-depth on) 2))
        "A·B and B·A on one file are two worlds and both survive")
    (is (= 0 (:path-search/transpositions (:report on))))
    (is (= 2 (count (filter #(= 2 (count (:path/edges %))) (:paths on)))))
    (is (= 4 (:certified on)) "the sleep-set rule never pruned the pair")))

(deftest a-dependency-edge-pair-is-not-collapsed
  (let [mvs [{:qn "demo.a/f" :file "src/a.clj"}
             {:qn "demo.b/f" :file "src/b.clj"}]
        depends? (fn [x y] (and (= x "demo.b/f") (= y "demo.a/f")))
        on (run-search mvs {:depth 2 :transposition? true :prune? true
                            :depends? depends?})
        free (run-search mvs {:depth 2 :transposition? true :prune? true})]
    (is (= 2 (get (:at-depth on) 2))
        "b calls a: both orders are kept, the test abstains")
    (is (= 4 (:certified on)))
    (is (= 1 (get (:at-depth free) 2)) "without the edge they collapse")
    (is (= 3 (:certified free)))))

(deftest unknown-footprints-never-commute
  (is (false? (tt/footprints-commute? nil nil {:files #{"a"} :qns #{"x"}})))
  (is (nil? (tt/action-footprint {:qn "demo/x"})) "no file -> unknown")
  (is (nil? (tt/patch-footprint nil)))
  (is (false? (tt/footprints-commute? nil
                                      {:files #{"a"} :qns #{"n1/x"} :nss #{"n1"}}
                                      {:files #{"b"} :qns #{"n1/y"} :nss #{"n1"}}))
      "a shared namespace is a shared resource"))

;;; ---------------------------------------------------------------------------
;;; Generative: equal result set, never more work
;;; ---------------------------------------------------------------------------

(def ^:private gen-case
  (gen/let [n (gen/choose 2 6)
            files (gen/choose 1 6)
            assign (gen/vector (gen/choose 0 (dec files)) n)
            depth (gen/choose 1 3)]
    {:mvs (mapv (fn [i f] {:qn (str "demo.n" i "/f") :file (str "src/f" f ".clj")})
                (range n) assign)
     :depth depth}))

(defspec transposition-preserves-the-reachable-destination-set 60
  (prop/for-all [{:keys [mvs depth]} gen-case]
    (let [off (run-search mvs {:depth depth})
          on (run-search mvs {:depth depth :transposition? true})
          pruned (run-search mvs {:depth depth :transposition? true :prune? true})
          dest-by-depth (fn [res]
                          (into #{} (map (juxt #(count (:path/edges %))
                                               #(get-in % [:path/target :world/hash])))
                                (:paths res)))]
      (and (:ok? off) (:ok? on) (:ok? pruned)
           (= (:destinations off) (:destinations on) (:destinations pruned))
           (= (dest-by-depth off) (dest-by-depth on) (dest-by-depth pruned))
           (<= (count (:paths on)) (count (:paths off)))
           (<= (:certified pruned) (:certified off))
           (<= (:expanded on) (:expanded off))))))

;;; ---------------------------------------------------------------------------
;;; Bench (printed, not asserted on time)
;;; ---------------------------------------------------------------------------

(deftest ^:bench bench-n8-depth3
  (let [mvs (moves (mapv #(str "src/f" % ".clj") (range 8)))
        _ (run-search mvs {:depth 3})
        off (run-search mvs {:depth 3})
        on (run-search mvs {:depth 3 :transposition? true})
        pruned (run-search mvs {:depth 3 :transposition? true :prune? true})
        row (fn [k r]
              (println (format "BENCH %-8s paths=%d destinations=%d expanded=%d certified=%d ms=%.1f"
                               k (count (:paths r)) (count (:destinations r))
                               (:expanded r) (:certified r) (double (:ms r)))))]
    (row "tree" off) (row "tt" on) (row "tt+sleep" pruned)
    (is (= (:destinations off) (:destinations on) (:destinations pruned)))
    (is (= (count (:destinations pruned)) (count (:paths pruned)))
        "with transposition every surviving path is a distinct destination")
    (is (< (:certified pruned) (:certified off)))))
