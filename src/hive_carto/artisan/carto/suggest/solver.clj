;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.solver
  "U5.1 Constraint-Solver Layout — MaxSAT-style namespace partitioner.

   Given a directed call-graph plus a vocabulary of HARD and SOFT
   constraints, propose an assignment `qn → cluster-label` that
   minimizes the total constraint-violation energy.

   No external solver dependency. The implementation is a pure-Clojure
   simulated annealing pass with a Metropolis acceptance rule and
   geometric cooling. SA is sufficient because typical inputs are
   small (≤ a few hundred qns per overgrown ns) and the energy fn is
   cheap (O(|edges| + |clusters|) per evaluation, with delta-eval
   shortcuts for single-node moves).

   ## Why SA / not choco-solver / Z3

   - Pure Clojure → no JNI, no platform-specific JARs, hot-reloadable.
   - Energy fn is plain data → trivially testable + tunable knobs.
   - For ns-decomposition the search space is small enough that any
     metaheuristic converges; a heavyweight CP/SMT engine is overkill.
   - choco-solver and Z3 add ~5MB transitive deps + a steep API;
     adopting either requires a separate wave (deps audit, version
     compat, JNI shim).

   ## Energy decomposition

   For an assignment `a : qn → label`:

       E(a) = Σ_k w_k · v_k(a)

   where v_k is one violation count and w_k is the weight under
   `:weights` (defaults below). Hard constraints get astronomical
   weights; the SA loop will never accept a worsening hard violation
   in practice once the initial assignment is feasible.

   Default weights (override via `:weights` in opts):

     :cycle        1000.0   ; HARD — induced ns-cycle
     :unresolved      0.0   ; HARD — placeholder; reserved for future
     :coupling        5.0   ; cross-cluster edges in excess of :max-coupling
     :public          3.0   ; public-surface in excess of :max-public
     :size            1.0   ; LOC band [size-lo, size-hi] miss
     :strata          2.0   ; back-edge against a strata layering
     :keystone      100.0   ; keystone qn moved off its source label
     :purity          4.0   ; effect-tag mixing inside one cluster

   Hard constraints are weighted, not absolute, so a knob caller can
   trade them off (e.g. if the input graph already contains cycles
   the solver still produces a partition rather than crashing).

   ## Move neighborhood

   One iteration picks a random non-pinned qn and moves it to either
     (a) a uniformly-chosen existing cluster label, or
     (b) a fresh singleton label.

   `pinned-qns` (typically the keystone set) are never moved.

   Acceptance rule (Metropolis):
     ΔE ≤ 0 → always accept
     ΔE > 0 → accept with probability exp(-ΔE / T)

   Temperature schedule: geometric cooling T ← T·α each iteration,
   floored at :temperature/:min.

   ## Determinism

   The solver consumes a `java.util.Random` instance seeded from
   `:seed` (default 42). Same seed + same inputs → bit-identical
   output, which keeps tests stable and makes regression debugging
   tractable.

   ## API

   `(solve graph opts)` returns
     {:assignment {qn → label}
      :clusters   {label → #{qn}}
      :energy     double
      :history    [{:iter int :T double :E double :accepted? bool} ...]
                  ; history only retained when `:trace?` true}}"
  (:require [hive-carto.cartography.detectors.cycle-detect :as cyc]
            [malli.core :as m]))

;; =============================================================================
;; Defaults
;; =============================================================================

(def default-weights
  "Default penalty weights. See ns docstring for rationale."
  {:cycle      1000.0
   :unresolved 1000.0
   :coupling      5.0
   :public        3.0
   :size          1.0
   :strata        2.0
   :keystone    100.0
   :purity        4.0})

(def default-opts
  "Default tunable knobs. Caller-supplied opts deep-merge over these."
  {:max-coupling   5
   :max-public    12
   :size-lo      100
   :size-hi      200
   :weights      default-weights
   :iterations  2000
   :seed          42
   :temperature  {:t0 1.0 :alpha 0.95 :min 1.0e-3}
   :trace?     false})

(def Qn
  "A graph vertex. The solver never inspects it, so any hashable label the
   caller's graph carries is a vertex: a qn string in carto's own graphs, or
   whatever label a smaller test graph uses. Generated from a SMALL pool so
   generated edges and assignments actually share vertices: a free string
   generator almost never repeats one, and every relation would be vacuous."
  [:or {:gen/elements ["a" "b" "c" "d" "e" :f]} [:string {:min 1}] :keyword])

(def ClusterLabel
  "A cluster label. `:initial` and `:pinned-of` hand one in; otherwise the
   solver mints them itself, either the singleton qn or `<qn>::split::<n>`.
   Generated from a small pool so generated assignments put several qns in
   one cluster."
  [:or {:gen/elements [:p :q :r "s"]} [:string {:min 1}] :keyword])

(def Assignment
  "The decision variable: `qn -> cluster-label`, total over the graph's
   `:nodes` once the search terminates."
  [:map-of Qn ClusterLabel])

(def Edge
  "One call edge, as `[caller callee]`."
  [:tuple Qn Qn])

(def Edges
  "Call edges. A set is what the graph builder hands over; the scorers accept
   any seqable, so a vector is a legal input too."
  [:or [:set Edge] [:sequential Edge]])

(def Graph
  "The `IGraphClusterer` input: the vertices, and the edges among them."
  [:map
   [:nodes [:or [:set Qn] [:sequential Qn]]]
   [:edges Edges]])

(def Count
  "A violation count. Every scorer answers a non-negative integer."
  [:int {:min 0}])

(def Knob
  "A size or threshold knob (`:max-coupling`, `:max-public`, `:size-lo`,
   `:size-hi`, a LOC count). They are counts, so the domain is non-negative;
   the scorers subtract and sum them with overflow-checked longs, and a
   generated knob near Long/MIN_VALUE overflowed them. `:gen/max` sizes the
   generator only: it is not a bound on the domain."
  [:int {:min 0 :gen/max 1000}])

(def EffectTags
  "The effect tags one qn carries, from the purity vocabulary."
  [:set :keyword])

(def SizeOpts
  "The knobs `count-size-violations` reads: the band, and the optional
   LOC-weighted sizes."
  [:map
   [:size-lo Knob]
   [:size-hi Knob]
   [:loc-of {:optional true} [:maybe [:map-of Qn Knob]]]])

(def SolverOpts
  "The solver's tunables: `default-opts`, plus the caller-supplied constraint
   inputs (`:pinned-of`, `:strata`, `:effects-of`, `:loc-of`, `:initial`).
   OPEN on purpose - the constraint-solver adapter merges its whole
   constructor config here, including knobs this namespace never reads."
  [:map
   [:max-coupling {:optional true} Knob]
   [:max-public {:optional true} Knob]
   [:size-lo {:optional true} Knob]
   [:size-hi {:optional true} Knob]
   [:loc-of {:optional true} [:map-of Qn Knob]]
   [:weights {:optional true} [:map-of :keyword [:or :int :double]]]
   [:iterations {:optional true} [:int {:min 0}]]
   [:seed {:optional true} :int]
   [:temperature {:optional true} [:map
                                   [:t0 {:optional true} :double]
                                   [:alpha {:optional true} :double]
                                   [:min {:optional true} :double]]]
   [:trace? {:optional true} :boolean]
   [:pinned-of {:optional true} [:map-of Qn ClusterLabel]]
   [:strata {:optional true} [:map-of Qn :int]]
   [:effects-of {:optional true} [:map-of Qn EffectTags]]
   [:initial {:optional true} Assignment]])

(def ScoringOpts
  "What `breakdown` and `energy` need: `SolverOpts` with the four threshold
   knobs PRESENT. Their scorers do arithmetic on them, so a missing one is a
   NullPointerException, not a default. Every caller supplies them by merging
   over `default-opts` (`solve` does, `candidate.objective` does)."
  [:map
   [:max-coupling Knob]
   [:max-public Knob]
   [:size-lo Knob]
   [:size-hi Knob]
   [:loc-of {:optional true} [:map-of Qn Knob]]
   [:weights {:optional true} [:map-of :keyword [:or :int :double]]]
   [:pinned-of {:optional true} [:map-of Qn ClusterLabel]]
   [:strata {:optional true} [:map-of Qn :int]]
   [:effects-of {:optional true} [:map-of Qn EffectTags]]])

(def Breakdown
  "One raw violation count per constraint family, keyed exactly as
   `breakdown` answers them."
  [:map
   [:cycle Count]
   [:unresolved Count]
   [:coupling Count]
   [:public Count]
   [:size Count]
   [:strata Count]
   [:keystone Count]
   [:purity Count]])

(def SolveResult
  "What `solve` answers: the best assignment found, its cluster inversion, the
   energy it scores, the iterations actually run, and the annealing trace when
   `:trace?` asked for one."
  [:map
   [:assignment Assignment]
   [:clusters [:map-of ClusterLabel [:set Qn]]]
   [:energy :double]
   [:iterations [:int {:min 0}]]
   [:history [:maybe [:sequential
                      [:map
                       [:iter [:int {:min 0}]]
                       [:T :double]
                       [:E :double]
                       [:accepted? :boolean]]]]]])

(def ClustersOpts
  "Post-processing knobs for `solution->clusters`: the size band, and the
   pinned-source bucket to drop."
  [:map
   [:min-size {:optional true} [:int {:min 0}]]
   [:max-size {:optional true} [:int {:min 0}]]
   [:pinned-source {:optional true} [:maybe ClusterLabel]]])

(def Rng
  "A `java.util.Random`, mutated in place by the move proposer: a unit of
   state, not data. Deliberately carries no `:gen/gen` - a generator property
   would need test.check on the LIBRARY classpath - so the property test in
   `solver_test` seeds its own; validation (what instrumentation needs) is
   unaffected."
  [:fn #(instance? java.util.Random %)])

;; =============================================================================
;; Pure helpers — graph derivatives
;; =============================================================================

(defn invert-assignment
  "Map `{qn → label}` → `{label → #{qn}}`."
  [assignment]
  (reduce-kv (fn [acc qn lbl]
               (update acc lbl (fnil conj #{}) qn))
             {}
             assignment))

(m/=> invert-assignment [:=> [:cat Assignment] [:map-of ClusterLabel [:set Qn]]])

(defn cross-edges
  "Edges whose endpoints sit in different clusters under `assignment`.

   Self-edges (recursive defns) and edges with either endpoint absent
   from `assignment` are dropped — they are noise for cluster cohesion."
  [edges assignment]
  (->> edges
       (filter (fn [[u v]]
                 (let [a (get assignment u)
                       b (get assignment v)]
                   (and a b (not= a b)))))))

(m/=> cross-edges [:=> [:cat Edges Assignment] [:sequential Edge]])

(defn cluster-coupling
  "Map `label → #{[from to]}` of OUT-edges from each cluster to other
   clusters. Used to score the :max-coupling soft constraint."
  [edges assignment]
  (reduce
   (fn [acc [u v]]
     (let [a (get assignment u)
           b (get assignment v)]
       (if (and a b (not= a b))
         (update acc a (fnil conj #{}) [u v])
         acc)))
   {}
   edges))

(m/=> cluster-coupling [:=> [:cat Edges Assignment] [:map-of ClusterLabel [:set Edge]]])

(defn cluster-public-surface
  "Map `label → #{qn}` for nodes inside the cluster that are CALLED
   from another cluster. Approximates the public API surface that
   would be exported under the partition."
  [edges assignment]
  (reduce
   (fn [acc [u v]]
     (let [a (get assignment u)
           b (get assignment v)]
       (if (and a b (not= a b))
         ;; v is consumed from cluster a — public for cluster b
         (update acc b (fnil conj #{}) v)
         acc)))
   {}
   edges))

(m/=> cluster-public-surface [:=> [:cat Edges Assignment] [:map-of ClusterLabel [:set Qn]]])

(defn induced-ns-adjacency
  "Build weighted ns-adjacency `{from-label {to-label edge-count}}` from
   `edges` under `assignment`. Self-loops dropped (cycle detector
   already drops them too). Mirrors the projection used by
   `cycle-detect/build-ns-adjacency` so we can re-use its SCC machinery."
  [edges assignment]
  (reduce
   (fn [acc [u v]]
     (let [a (get assignment u)
           b (get assignment v)]
       (cond
         (or (nil? a) (nil? b)) acc
         (= a b) acc
         :else (update-in acc [a b] (fnil inc 0)))))
   {}
   edges))

(m/=> induced-ns-adjacency [:=> [:cat Edges Assignment] [:map-of ClusterLabel [:map-of ClusterLabel [:int {:min 0}]]]])

;; =============================================================================
;; Per-violation scorers
;; =============================================================================

(defn count-cycles
  "Number of multi-node SCCs in the cluster-induced ns graph. A clean
   acyclic partition returns 0. Wraps `cycle-detect/find-sccs` so the
   detector is the single source of truth on SCC semantics."
  [edges assignment]
  (let [w-adj      (induced-ns-adjacency edges assignment)
        unweighted (into {} (map (fn [[k v]] [k (vec (keys v))])) w-adj)
        sccs       (cyc/find-sccs unweighted)]
    (count (filter (fn [scc] (>= (count scc) 2)) sccs))))

(m/=> count-cycles [:=> [:cat Edges Assignment] Count])

(defn count-coupling-violations
  "Sum of `(coupling - max-coupling)+` across every cluster. Each unit
   of overage contributes one to the total; the energy fn applies the
   weight."
  [edges assignment max-coupling]
  (let [coup (cluster-coupling edges assignment)]
    (reduce-kv
     (fn [tot _label outs]
       (+ tot (max 0 (- (count outs) max-coupling))))
     0
     coup)))

(m/=> count-coupling-violations [:=> [:cat Edges Assignment Knob] Count])

(defn count-public-violations
  "Sum of `(public-surface - max-public)+` across every cluster."
  [edges assignment max-public]
  (let [pub (cluster-public-surface edges assignment)]
    (reduce-kv
     (fn [tot _label nodes]
       (+ tot (max 0 (- (count nodes) max-public))))
     0
     pub)))

(m/=> count-public-violations [:=> [:cat Edges Assignment Knob] Count])

(defn size-band-penalty-one
  "Penalty for a single cluster falling outside `[lo, hi]` size band.
   `:size` here is *node count* — caller can substitute LOC-weighted
   sizes by providing pre-aggregated counts via `:loc-of`. Linear
   penalty: 1 unit per node missing-from / overflowing the band."
  [n lo hi]
  (cond
    (< n lo) (- lo n)
    (> n hi) (- n hi)
    :else 0))

(m/=> size-band-penalty-one [:=> [:cat Knob Knob Knob] Count])

(defn count-size-violations
  "Sum of size-band penalties across every cluster. When `:loc-of` is
   provided as `{qn → loc-int}` the cluster size is the LOC sum;
   otherwise it is the qn count."
  [assignment {:keys [size-lo size-hi loc-of]}]
  (let [clusters (invert-assignment assignment)
        size-of  (fn [qns]
                   (if loc-of
                     (transduce (map #(get loc-of % 0)) + 0 qns)
                     (count qns)))]
    (reduce-kv
     (fn [tot _label qns]
       (+ tot (size-band-penalty-one (size-of qns) size-lo size-hi)))
     0
     clusters)))

(m/=> count-size-violations [:=> [:cat Assignment SizeOpts] Count])

(defn count-strata-violations
  "Number of edges that traverse strata in the wrong direction.

   `strata` is `{qn → layer-int}` where higher layer means closer to
   the application surface (lower layer = foundation). Edges should
   flow from higher → lower (apps depend on libs, not vice versa).
   Each `(layer u) < (layer v)` edge is one violation. Cross-layer
   edges where either endpoint is unstratified are ignored."
  [edges strata]
  (if-not (seq strata)
    0
    (reduce
     (fn [tot [u v]]
       (let [lu (get strata u)
             lv (get strata v)]
         (if (and lu lv (< lu lv))
           (inc tot)
           tot)))
     0
     edges)))

(m/=> count-strata-violations [:=> [:cat Edges [:maybe [:map-of Qn :int]]] Count])

(defn count-keystone-moves
  "Number of pinned-keystone qns whose assigned cluster differs from
   the label they were anchored to via `:pinned-of` (qn → label).
   Returns 0 when `pinned-of` is empty."
  [assignment pinned-of]
  (if-not (seq pinned-of)
    0
    (reduce-kv
     (fn [tot qn target]
       (if (and (contains? assignment qn)
                (not= (get assignment qn) target))
         (inc tot)
         tot))
     0
     pinned-of)))

(m/=> count-keystone-moves [:=> [:cat Assignment [:maybe [:map-of Qn ClusterLabel]]] Count])

(defn count-purity-mixing
  "Sum of distinct-effect-pair counts inside each cluster.

   `effects-of` is `{qn → #{:io :state :clock :network ...}}`. For a
   cluster whose union of effect-tags is `T`, the penalty is
   `max(0, |T| - 1)` — a clean cluster has at most one tag (or
   none). Untagged qns contribute nothing. Encourages effect-discipline
   without forbidding mixed clusters outright (still tunable via
   `:weights/:purity`)."
  [assignment effects-of]
  (if-not (seq effects-of)
    0
    (let [clusters (invert-assignment assignment)]
      (reduce-kv
       (fn [tot _label qns]
         (let [tags (reduce (fn [s qn]
                              (into s (get effects-of qn #{})))
                            #{}
                            qns)]
           (+ tot (max 0 (- (count tags) 1)))))
       0
       clusters))))

(m/=> count-purity-mixing [:=> [:cat Assignment [:maybe [:map-of Qn EffectTags]]] Count])

;; =============================================================================
;; Energy fn
;; =============================================================================

(defn breakdown
  "Return `{:cycle :coupling :public :size :strata :keystone :purity
   :unresolved}` raw violation counts for `assignment` under `opts`.
   Pure — no Random use; safe to call repeatedly for reporting."
  [{:keys [_nodes edges] :as _graph} assignment opts]
  (let [{:keys [max-coupling max-public pinned-of strata effects-of]} opts]
    {:cycle      (count-cycles edges assignment)
     :unresolved 0  ; reserved — symbol-resolution is upstream of solver
     :coupling   (count-coupling-violations edges assignment max-coupling)
     :public     (count-public-violations   edges assignment max-public)
     :size       (count-size-violations     assignment opts)
     :strata     (count-strata-violations   edges strata)
     :keystone   (count-keystone-moves      assignment pinned-of)
     :purity     (count-purity-mixing       assignment effects-of)}))

(m/=> breakdown [:=> [:cat Graph Assignment ScoringOpts] Breakdown])

(defn energy
  "Weighted sum of the breakdown. Always returns a double."
  [graph assignment opts]
  (let [b  (breakdown graph assignment opts)
        ws (or (:weights opts) default-weights)]
    (reduce-kv
     (fn [tot k v] (+ tot (* (double (get ws k 0.0)) v)))
     0.0
     b)))

(m/=> energy [:=> [:cat Graph Assignment ScoringOpts] :double])

;; =============================================================================
;; Initial assignment
;; =============================================================================

(defn- ->random
  ^java.util.Random [seed]
  (java.util.Random. (long (or seed 42))))

(defn initial-assignment
  "Build a deterministic starting assignment.

   Strategy: every node starts in its own singleton cluster (label =
   the qn itself). This is unbiased — the solver discovers structure
   via SA rather than inheriting a heuristic from the seed.

   Override precedence:
     1. `:initial` — full warm-start, takes precedence over everything.
     2. `:pinned-of` — pinned qns get their pin label (so the pin is
        respected from iteration 0; otherwise the pinned qn would
        stay frozen at the default `qn` label and the keystone
        constraint could never be satisfied).
     3. Default singleton (qn → qn)."
  [{:keys [nodes]} {:keys [initial pinned-of]}]
  (or initial
      (let [base (into {} (map (fn [n] [n n])) nodes)]
        (reduce-kv (fn [acc qn lbl]
                     (if (contains? acc qn)
                       (assoc acc qn lbl)
                       acc))
                   base
                   (or pinned-of {})))))

(m/=> initial-assignment [:=> [:cat Graph SolverOpts] Assignment])

;; =============================================================================
;; Move proposer
;; =============================================================================

(defn- pinned?
  [pinned-set qn]
  (contains? (or pinned-set #{}) qn))

(defn- existing-labels
  "All cluster labels currently in use, as a vector."
  [assignment]
  (->> assignment vals distinct vec))

(defn propose-move
  "Pick a random non-pinned qn and propose moving it to either an
   existing label or a fresh singleton.

   Returns `{:qn qn :from label :to label}` or nil when every node is
   pinned (degenerate input — caller treats nil as 'nothing left to
   explore'). A no-op pick (random target == current label) is
   silently retried inside this fn — callers SHOULD treat nil as a
   terminal signal, not as 'noisy iteration'."
  [^java.util.Random rng assignment pinned-set]
  (let [movable (->> (keys assignment)
                     (remove #(pinned? pinned-set %))
                     vec)]
    (when (seq movable)
      (loop [tries 16]
        (if (zero? tries)
          ;; gave up after several no-op retries — caller should keep
          ;; iterating with a fresh attempt rather than terminate
          {:qn (nth movable 0) :from (get assignment (nth movable 0))
           :to (str (nth movable 0) "::split::" (.nextInt rng Integer/MAX_VALUE))}
          (let [qn   (nth movable (.nextInt rng (count movable)))
                from (get assignment qn)
                labs (existing-labels assignment)
                n    (count labs)
                r    (.nextInt rng (inc n))
                to   (if (= r n)
                       (str qn "::split::" (.nextInt rng Integer/MAX_VALUE))
                       (nth labs r))]
            (if (not= from to)
              {:qn qn :from from :to to}
              (recur (dec tries)))))))))

(m/=> propose-move [:=> [:cat Rng Assignment [:maybe [:or [:set Qn] [:map-of Qn ClusterLabel]]]]
                   [:maybe [:map [:qn Qn] [:from ClusterLabel] [:to ClusterLabel]]]])

;; =============================================================================
;; Simulated annealing
;; =============================================================================

(defn- accept?
  [delta T ^java.util.Random rng]
  (cond
    (<= delta 0.0) true
    (<= T 0.0)    false
    :else
    (< (.nextDouble rng) (Math/exp (- (/ delta T))))))

(defn- apply-move
  [assignment {:keys [qn to]}]
  (assoc assignment qn to))

(defn solve
  "Run the SA loop. Returns `{:assignment :clusters :energy :history?}`.

   `graph` is `{:nodes #{qn} :edges #{[from to]}}` (matching the
   IGraphClusterer contract). `opts` accepts every key in
   `default-opts` plus:

     :pinned-of    {qn → label}   — keystone anchors
     :strata       {qn → int}     — layering input
     :effects-of   {qn → #{tag}}  — purity-taint input
     :loc-of       {qn → loc-int} — LOC-weighted size band
     :initial      {qn → label}   — warm-start assignment

   `:pinned-of` doubles as the move filter: any qn appearing as a key
   in `pinned-of` is excluded from move proposals (its label is
   immutable for the duration of the search)."
  [graph opts]
  (let [opts'   (merge-with (fn [a b] (if (map? a) (merge a b) b))
                            default-opts opts)
        {:keys [iterations seed temperature trace? pinned-of]} opts'
        ;; Destructure into `t-min` (not `min`) so we don't shadow
        ;; `clojure.core/min` inside the SA loop body.
        {:keys [t0 alpha t-min]
         :or   {t0 1.0 alpha 0.95 t-min 1.0e-3}} temperature
        ;; Back-compat: caller-facing key is :min in :temperature.
        t-min   (or (:min temperature) t-min)
        rng     (->random seed)
        a0      (initial-assignment graph opts')
        e0      (energy graph a0 opts')]
    (loop [iter      0
           T         (double t0)
           cur-asg   a0
           cur-E     e0
           best-asg  a0
           best-E    e0
           hist      (transient [])]
      (if (>= iter iterations)
        {:assignment best-asg
         :clusters   (invert-assignment best-asg)
         :energy     best-E
         :iterations iter
         :history    (when trace? (persistent! hist))}
        (let [move    (propose-move rng cur-asg pinned-of)]
          (if (nil? move)
            ;; everything pinned — terminate early
            {:assignment cur-asg
             :clusters   (invert-assignment cur-asg)
             :energy     cur-E
             :iterations iter
             :history    (when trace? (persistent! hist))}
            (let [next-asg (apply-move cur-asg move)
                  next-E   (energy graph next-asg opts')
                  delta    (- next-E cur-E)
                  ok?      (accept? delta T rng)
                  next-T   (max (double t-min) (* (double T) (double alpha)))
                  hist'    (if trace?
                             (conj! hist {:iter iter :T T :E next-E :accepted? ok?})
                             hist)]
              (if ok?
                (recur (inc iter)
                       next-T
                       next-asg
                       next-E
                       (if (< next-E best-E) next-asg best-asg)
                       (min next-E best-E)
                       hist')
                (recur (inc iter)
                       next-T
                       cur-asg
                       cur-E
                       best-asg
                       best-E
                       hist')))))))))

(m/=> solve [:=> [:cat Graph SolverOpts] SolveResult])

;; =============================================================================
;; Cluster post-processing
;; =============================================================================

(defn solution->clusters
  "Map the solver result to the seq-of-#{qn} shape expected by
   `IGraphClusterer/cluster`. Filters by `[min-size, max-size]` and
   drops the pinned-source cluster (every qn pinned to the same
   source-ns label is the 'stay-put' bucket — not a candidate for
   extraction).

   `pinned-source` is the source-ns label most pinned qns share, if
   any; usually the namespace being decomposed. Pass nil to skip the
   stay-bucket filter."
  [{:keys [clusters]} {:keys [min-size max-size pinned-source]
                       :or   {min-size 1 max-size 10000}}]
  (->> clusters
       ((fn [m]
          (if pinned-source
            (dissoc m pinned-source)
            m)))
       vals
       (filter (fn [s] (<= min-size (count s) max-size)))))

(m/=> solution->clusters [:=> [:cat [:map [:clusters [:map-of ClusterLabel [:set Qn]]]] ClustersOpts]
                          [:sequential [:set Qn]]])
