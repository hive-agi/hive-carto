;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.objective-delta
  "Score a single-node move by its DELTA instead of recounting the graph.

   `objective/evaluate` recomputes every graph metric from the whole edge set
   for each candidate layout, O(|E|) per layout. Moving qn v from cluster A to
   B changes the locally decomposable metrics by a quantity that depends only
   on v's neighbourhood, O(deg v) (the Kernighan-Lin / Fiduccia-Mattheyses gain
   computation). `index` pays the one O(|E|) pass and keeps adjacency plus the
   per-cluster aggregates each metric needs; `move-delta` reads only the moved
   node's adjacency and the aggregates of the labels it touches.

   Locally updatable, with the same meaning as the objective vector:
     :cut-edge-count          cross-cluster edges
     :coupling                sum of (out-edges(cluster) - :max-coupling)+
     :api-surface             nodes called from another cluster
     :size                    sum of size-band penalties (qn count or :loc-of)
     :purity                  sum of (distinct effect tags(cluster) - 1)+
     :keystone                pinned qns off their :pinned-of label
     :architecture-direction  strata back-edges; independent of the layout

   Not locally updatable, so they ABSTAIN rather than being approximated:
   :scc-count (a move can merge or split any SCC), :transitive-reach, :churn,
   :ownership and both contract-density components (injected evidence).

   Pure. Self-edges and edges with an endpoint outside the assignment are
   dropped exactly as `solver/cross-edges` drops them."
  (:require [hive-carto.artisan.carto.suggest.solver :as solver]
            [hive-carto.candidate.objective :as objective]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(def ^:private graph-valid? (m/validator objective/Graph))
(def ^:private assignment-valid? (m/validator objective/Assignment))

(def abstaining
  "Objective metrics a single move cannot update locally, with the reason."
  {:scc-count                  :non-local/scc
   :transitive-reach           :non-local/evidence
   :churn                      :non-local/evidence
   :ownership                  :non-local/evidence
   :contract-density/declared  :non-local/evidence
   :contract-density/inferable :non-local/evidence})

;; =============================================================================
;; Per-cluster penalties (the single definition index and move both use)
;; =============================================================================

(defn- coupling-penalty
  "A cluster with no cross out-edge is absent from `solver/cluster-coupling`,
   so it contributes nothing whatever :max-coupling says."
  [max-coupling n]
  (if (zero? n) 0 (max 0 (- n max-coupling))))

(defn- size-penalty
  "An empty cluster does not exist under `solver/invert-assignment`."
  [{:keys [size-lo size-hi]} {:keys [n size]}]
  (if (zero? n) 0 (solver/size-band-penalty-one size size-lo size-hi)))

(defn- purity-penalty
  [tag-counts]
  (max 0 (dec (count tag-counts))))

(defn- size-of
  [{:keys [loc-of]} qn]
  (if loc-of (get loc-of qn 0) 1))

(defn- tags-of
  [{:keys [effects-of]} qn]
  (get effects-of qn #{}))

(defn- add-tags
  [tag-counts tags]
  (reduce (fn [m t] (update m t (fnil inc 0))) (or tag-counts {}) tags))

(defn- remove-tags
  [tag-counts tags]
  (reduce (fn [m t]
            (let [n (dec (get m t 0))]
              (if (pos? n) (assoc m t n) (dissoc m t))))
          tag-counts
          tags))

(defn- keystone-off
  [{:keys [pinned-of]} qn label]
  (let [target (get pinned-of qn ::unpinned)]
    (if (and (not= ::unpinned target) (not= target label)) 1 0)))

;; =============================================================================
;; Index: the one pass over the edge set
;; =============================================================================

(defn- adjacency
  [edges assignment]
  (reduce (fn [acc [u v]]
            (if (and (not= u v)
                     (contains? assignment u)
                     (contains? assignment v))
              (-> acc
                  (update-in [:out u] (fnil conj #{}) v)
                  (update-in [:in v] (fnil conj #{}) u))
              acc))
          {:out {} :in {}}
          edges))

(defn- cross-count
  [assignment nbrs label]
  (count (remove #(= label (get assignment %)) nbrs)))

(defn- totals-of
  [{:keys [opts label-out cross-in clusters cut keystone strata]}]
  {:cut-edge-count         cut
   :coupling               (transduce (map #(coupling-penalty
                                             (:max-coupling opts) %))
                                      + 0 (vals label-out))
   :api-surface            (count (filter pos? (vals cross-in)))
   :size                   (transduce (map #(size-penalty opts %))
                                      + 0 (vals clusters))
   :purity                 (transduce (map (comp purity-penalty :tags))
                                      + 0 (vals clusters))
   :keystone               keystone
   :architecture-direction strata})

(defn- input-error
  [graph assignment]
  (cond
    (not (graph-valid? graph))
    (r/err :objective-delta/invalid-graph
           {:explain (m/explain objective/Graph graph)})

    (not (assignment-valid? assignment))
    (r/err :objective-delta/invalid-assignment {:assignment assignment})

    (not= (:nodes graph) (set (keys assignment)))
    (r/err :objective-delta/incomplete-assignment
           {:expected (:nodes graph) :actual (set (keys assignment))})

    (some nil? (vals assignment))
    (r/err :objective-delta/nil-label
           {:qns (into #{} (keep (fn [[q l]] (when (nil? l) q))) assignment)})

    :else nil))

(defn- build-state
  [graph assignment config]
  (let [opts      (merge solver/default-opts config)
        {:keys [out in]} (adjacency (:edges graph) assignment)
        label-out (reduce-kv (fn [acc u vs]
                               (let [a (get assignment u)
                                     n (cross-count assignment vs a)]
                                 (if (pos? n) (update acc a (fnil + 0) n) acc)))
                             {}
                             out)
        cross-in  (reduce-kv (fn [acc v us]
                               (assoc acc v (cross-count assignment us
                                                         (get assignment v))))
                             {}
                             in)
        clusters  (reduce-kv (fn [acc qn label]
                               (update acc label
                                       (fn [c]
                                         (-> (or c {:n 0 :size 0 :tags {}})
                                             (update :n inc)
                                             (update :size + (size-of opts qn))
                                             (update :tags add-tags
                                                     (tags-of opts qn))))))
                             {}
                             assignment)
        state     {:assignment assignment
                   :out        out
                   :in         in
                   :opts       opts
                   :label-out  label-out
                   :cross-in   cross-in
                   :clusters   clusters
                   :cut        (reduce + 0 (vals label-out))
                   :keystone   (reduce-kv (fn [n qn label]
                                            (+ n (keystone-off opts qn label)))
                                          0
                                          assignment)
                   :strata     (solver/count-strata-violations
                                (:edges graph) (:strata opts))}]
    (assoc state :totals (totals-of state))))

(defn index
  "Build the incremental state for `assignment` over `graph` under `config`
   (the same config `objective/evaluate` takes). The only O(|E|) step.
   Returns a result."
  [graph assignment config]
  (or (input-error graph assignment)
      (r/ok (build-state graph assignment config))))

(defn totals
  "Current value of every locally updatable metric."
  [state]
  (:totals state))

(defn assignment
  [state]
  (:assignment state))

;; =============================================================================
;; Move: O(deg v)
;; =============================================================================

(defn- indicator [b] (if b 1 0))

(defn- label-out-delta
  "Change to each cluster's cross out-edge count when v moves from -> to."
  [label outs ins from to]
  (as-> {} dl
    (reduce (fn [m u]
              (let [l (label u)]
                (-> m
                    (update from (fnil - 0) (indicator (not= l from)))
                    (update to (fnil + 0) (indicator (not= l to))))))
            dl outs)
    (reduce (fn [m u]
              (let [l (label u)]
                (update m l (fnil + 0)
                        (- (indicator (not= l to))
                           (indicator (not= l from))))))
            dl ins)))

(defn- step
  "Delta and successor aggregates for moving `v` to `to`. Reads only v's
   adjacency and the aggregates of the labels and nodes it touches."
  [{:keys [assignment out in opts label-out cross-in clusters]} v to]
  (let [from     (get assignment v)
        outs     (get out v #{})
        ins      (get in v #{})
        label    #(get assignment %)
        dl-out   (label-out-delta label outs ins from to)
        new-lout (reduce-kv (fn [m l d]
                              (let [n (+ (get m l 0) d)]
                                (if (zero? n) (dissoc m l) (assoc m l n))))
                            label-out dl-out)
        mc       (:max-coupling opts)
        dcoup    (reduce (fn [s l]
                           (+ s (- (coupling-penalty mc (get new-lout l 0))
                                   (coupling-penalty mc (get label-out l 0)))))
                         0 (keys dl-out))
        new-cin  (reduce (fn [m w]
                           (update m w (fnil + 0)
                                   (- (indicator (not= (label w) to))
                                      (indicator (not= (label w) from)))))
                         (if (seq ins)
                           (assoc cross-in v (cross-count assignment ins to))
                           cross-in)
                         outs)
        dapi     (reduce (fn [s w]
                           (+ s (- (indicator (pos? (get new-cin w 0)))
                                   (indicator (pos? (get cross-in w 0))))))
                         0 (conj outs v))
        sz       (size-of opts v)
        tg       (tags-of opts v)
        empty-c  {:n 0 :size 0 :tags {}}
        old-from (get clusters from empty-c)
        old-to   (get clusters to empty-c)
        new-from (-> old-from (update :n dec) (update :size - sz)
                     (update :tags remove-tags tg))
        new-to   (-> old-to (update :n inc) (update :size + sz)
                     (update :tags add-tags tg))
        dsize    (+ (- (size-penalty opts new-from) (size-penalty opts old-from))
                    (- (size-penalty opts new-to) (size-penalty opts old-to)))
        dpurity  (+ (- (purity-penalty (:tags new-from))
                       (purity-penalty (:tags old-from)))
                    (- (purity-penalty (:tags new-to))
                       (purity-penalty (:tags old-to))))]
    {:metrics {:cut-edge-count         (reduce + 0 (vals dl-out))
               :coupling               dcoup
               :api-surface            dapi
               :size                   dsize
               :purity                 dpurity
               :keystone               (- (keystone-off opts v to)
                                          (keystone-off opts v from))
               :architecture-direction 0}
     :next    {:label-out new-lout
               :cross-in  new-cin
               :clusters  (cond-> (assoc clusters from new-from to new-to)
                            (zero? (:n new-from)) (dissoc from))}}))

(defn- move-error
  [state v to]
  (cond
    (not (contains? (:assignment state) v))
    (r/err :objective-delta/unknown-qn {:qn v})

    (nil? to)
    (r/err :objective-delta/nil-label {:qn v})

    :else nil))

(defn move-delta
  "Result of the change to each locally updatable metric if `v` moves to
   label `to`, plus the metrics that abstain:
     {:delta/metrics {metric number} :delta/abstain {metric reason}}
   Moving v to its current label is the zero delta."
  [state v to]
  (or (move-error state v to)
      (r/ok {:delta/metrics (if (= to (get-in state [:assignment v]))
                              (zipmap (keys (:totals state)) (repeat 0))
                              (:metrics (step state v to)))
             :delta/abstain abstaining})))

(defn apply-move
  "Result of the successor state after moving `v` to `to`, in O(deg v)."
  [state v to]
  (or (move-error state v to)
      (r/ok
       (if (= to (get-in state [:assignment v]))
         state
         (let [{:keys [metrics next]} (step state v to)]
           (-> state
               (merge next)
               (assoc-in [:assignment v] to)
               (update :cut + (:cut-edge-count metrics))
               (update :keystone + (:keystone metrics))
               (update :totals #(merge-with + % metrics))))))))
