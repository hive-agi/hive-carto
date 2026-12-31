;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.contract-density
  "The abstention map: which forms in a scope cannot yet state their own
   contract, ranked by how much proving power each absence costs.

   A transition is behaviourally verifiable exactly where a function schema
   exists to sample from, so the set of provable refactors is a function of how
   many forms carry `m/=>`. The forms that carry none are what the search must
   abstain on, and this ns computes that queue.

   A row records the PROVENANCE of its contract, not a boolean: a contract the
   algebra inferred is machine-checkable but is not a human's word, so the two
   are kept apart all the way to the objective. Provenance is read from the
   malli properties the installer writes, through
   `action-algebra.contract`, so there is one definition of :declared.

   Stratified: `blocking-score`, `rank` and `summarize` are PURE over observed
   rows; `fn-defs`, `contract-provenance` and `contract-subjects` are pure over
   source text; only `scan-file`, `scan-paths` and `abstention-map` touch the
   filesystem."
  (:require [clojure.string :as str]
            [hive-carto.artisan.action-algebra.contract :as contract]
            [hive-carto.carto-editing.attached-schema :as aschema]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [rewrite-clj.zip :as z]
            [hive-carto.candidate.source-tree :as source-tree]))

(def provenance-values
  "Closed set of contract provenances a row may record: written by hand
   (:declared), provided by a contract provider (:inferred), or absent
   (:none)."
  #{:declared :inferred :none})

(def Provenance
  "How a form's contract was obtained."
  (into [:enum] (sort provenance-values)))

(def Row
  "One observed form, how its contract was obtained, and what its absence
   costs. A nil `:density/caller-count` means the caller layer was NOT
   observed and a nil `:density/inferable?` means inferability was NOT
   observed; neither nil is a negative observation.

   `:density/saturation` is OPTIONAL, and its absence carries the same meaning
   as its nil: the contract's shape was not measured. A producer that predates
   the measure therefore still yields a valid row."
  [:map {:closed false}
   [:density/qn [:string {:min 1}]]
   [:density/file [:string {:min 1}]]
   [:density/provenance Provenance]
   [:density/caller-count [:maybe [:int {:min 0}]]]
   [:density/inferable? [:maybe :boolean]]
   [:density/saturation {:optional true} [:maybe [:double {:min 0.0 :max 1.0}]]]])

(def Summary
  "How much of an observed set carries a machine-checkable contract, split by
   the provenance that produced it and by whether its shape pins any input."
  [:map {:closed true}
   [:density/forms [:int {:min 0}]]
   [:density/contracted [:int {:min 0}]]
   [:density/uncontracted [:int {:min 0}]]
   [:density/declared [:int {:min 0}]]
   [:density/inferred [:int {:min 0}]]
   [:density/stub [:int {:min 0}]]
   [:density/pinned [:int {:min 0}]]
   [:density/ratio [:double {:min 0.0 :max 1.0}]]
   [:density/ratio-declared [:double {:min 0.0 :max 1.0}]]
   [:density/ratio-pinned [:double {:min 0.0 :max 1.0}]]])

(def ^:private fn-heads
  "Def heads that produce a callable var, and so can carry a function schema."
  #{"defn" "defn-"})

(defn- top-level-locs
  [source]
  (when (and (string? source) (not (str/blank? source)))
    (when-let [z0 (r/rescue nil (z/of-string source))]
      (->> z0 (iterate z/right) (take-while some?)))))

(defn fn-defs
  "Names of top-level `defn`/`defn-` forms in `source`, in source order."
  [source]
  (into []
        (keep (fn [loc]
                (when (= :list (r/rescue nil (z/tag loc)))
                  (let [head (r/rescue nil (z/sexpr (z/down loc)))]
                    (when (and (symbol? head) (fn-heads (name head)))
                      (let [nm (r/rescue nil (z/sexpr (z/right (z/down loc))))]
                        (when (symbol? nm) (name nm))))))))
        (top-level-locs source)))

(defn- props->provenance
  "Density provenance of a function schema carrying malli properties `props`.
   Properties recording no kind at all are a contract nobody generated, which
   is :declared; properties that STATE a kind are classified by the action
   algebra, so an unrecognised kind reads as the weakest evidence, never as a
   human declaration."
  [props]
  (if (contains? props :provenance/kind)
    (if (= :declared (contract/kind-of props)) :declared :inferred)
    :declared))

(defn- schemas->provenance
  "`contract-provenance` over already-parsed satellites (`aschema/all-schemas`)."
  [schemas]
  (reduce (fn [acc {:keys [subject subject-qn props]}]
            (let [p         (props->provenance props)
                  strongest (fn [m k]
                              (if (or (nil? k) (= :declared (get m k)))
                                m
                                (assoc m k p)))]
              (-> acc (strongest subject) (strongest subject-qn))))
          {}
          schemas))

(declare satellite-schema)

(defn- schemas->saturation
  "`contract-saturation` over already-parsed satellites (`aschema/all-schemas`)."
  [schemas]
  (reduce (fn [acc {:keys [subject subject-qn text]}]
            (if-let [s (some-> (satellite-schema text) contract/argument-saturation)]
              (let [lowest (fn [m k]
                             (if (nil? k) m (assoc m k (min s (get m k 1.0)))))]
                (-> acc (lowest subject) (lowest subject-qn)))
              acc))
          {}
          schemas))

(defn contract-provenance
  "Subject -> contract provenance for every function-schema satellite in
   `source`. A subject carrying several satellites keeps the strongest: one
   declared contract is not weakened by an inferred one beside it.

   Keyed by BOTH the bare subject name and the qualified name the subject
   resolves to, because a satellite in this file may bind a fn in another
   namespace: the bare key serves this file's own defs, the qualified key lets
   a caller holding only a qn find the same provenance."
  [source]
  (schemas->provenance (aschema/all-schemas source)))

(defn- satellite-schema
  "The schema form a satellite's source `text` declares, or nil when the text
   does not read as a three-element `(=> subject schema)` form. Parsed through
   the zipper, so nothing in the source is evaluated."
  [text]
  (r/rescue nil
    (let [form (some-> text z/of-string z/sexpr)]
      (when (and (seq? form) (= 3 (count form)))
        (nth form 2)))))

(defn contract-saturation
  "Subject -> argument saturation in [0.0 1.0] for every MEASURABLE
   function-schema satellite in `source`, keyed like `contract-provenance`.

   A subject carrying several satellites keeps the LOWEST: one pinned contract
   is not made a stub by a loose one beside it. A subject whose satellite does
   not parse, or whose schema has no argument position, is ABSENT from the map
   rather than present with a value — an unmeasured contract is never reported
   as a stub."
  [source]
  (schemas->saturation (aschema/all-schemas source)))

(defn provenance
  "Contract provenance recorded on `row`. Anything absent or unrecognised reads
   as :none — an unstated contract is never assumed to exist."
  [row]
  (let [p (:density/provenance row)]
    (if (contains? provenance-values p) p :none)))

(defn declared?
  "True when `row` carries a contract a human declared. An inferred contract is
   NOT declared: counting it would let the search inflate its own score by
   guessing."
  [row]
  (= :declared (provenance row)))

(defn contracted?
  "True when `row` carries a machine-checkable contract at all, however it was
   obtained."
  [row]
  (not= :none (provenance row)))

(defn contract-subjects
  "Subject NAMES in `source` that already carry a function-schema satellite,
   whatever its provenance.

   Read off the satellites directly rather than off `contract-provenance`'s
   keys: that map is deliberately keyed by the qualified name as well, and a
   qualified name is not a subject name."
  [source]
  (into #{} (keep :subject) (aschema/all-schemas source)))

(defn source-rows
  "Rows for one file's `source`.

   `caller-count-fn` maps a qn to its caller count; `inferable-fn` maps a qn to
   whether a contract could be inferred for it (a mallify dry-run). For either,
   nil or a throw records an UNOBSERVED layer, never a zero and never a false.

   `caller-count-fn` is NOT consulted for a row carrying a HAND-DECLARED
   contract: the caller layer feeds `blocking-score`, which `rank` computes
   only for rows that still owe one, and no rank predicate counts a declared
   contract as owing (`contracted?` and `declared?` both accept it). Each
   lookup is a KG round-trip, so asking for a declared row was an N+1 whose
   answer nothing read; such a row keeps an unobserved (nil) caller count.
   :none and :inferred rows are still scored — a `declared?`-ranked queue
   keeps inferred rows as owing.

   `contract-fn` maps a qn to a contract provenance held OUTSIDE this file —
   the `:has-schema` graph, where a satellite written in another file already
   links to this fn. It is consulted only when the file's own text declares no
   contract for that name, so a same-file satellite still decides its own
   subject, and the source stratum stays pure: the graph arrives as an injected
   fn, never as a query in here. A value outside `provenance-values` is
   discarded rather than trusted — an unrecognised answer is not evidence.

   `:density/saturation` is measured only for a satellite in THIS file, so a
   contract reached through the graph leaves it nil — unobserved, not pinned."
  ([file source caller-count-fn]
   (source-rows file source caller-count-fn (constantly nil) (constantly nil)))
  ([file source caller-count-fn inferable-fn]
   (source-rows file source caller-count-fn inferable-fn (constantly nil)))
  ([file source caller-count-fn inferable-fn contract-fn]
   (let [ns-name    (aschema/source-ns source)
         ;; ONE satellite parse feeds both maps: it is the dominant cost of a
         ;; file (measured 3.4 s of a 9 s sweep over 796 files, paid twice).
         schemas    (aschema/all-schemas source)
         by-subject (schemas->provenance schemas)
         by-satur   (schemas->saturation schemas)]
     (if-not (and ns-name (seq ns-name))
       []
       (into []
             (map (fn [nm]
                    (let [qn        (str ns-name "/" nm)
                          remote    (when-not (contains? by-subject nm)
                                      (r/rescue nil (contract-fn qn)))
                          prov      (or (get by-subject nm)
                                        (when (contains? provenance-values remote) remote)
                                        :none)
                          counted   (when-not (= :declared prov)
                                      (r/rescue nil (caller-count-fn qn)))
                          inferable (r/rescue nil (inferable-fn qn))]
                      {:density/qn qn
                       :density/file file
                       :density/provenance prov
                       :density/caller-count
                       (when (number? counted) (max 0 (long counted)))
                       :density/inferable?
                       (when (boolean? inferable) inferable)
                       :density/saturation (get by-satur nm)})))
             (fn-defs source))))))

(defn blocking-score
  "Anchor positions a missing contract leaves unsamplable: the form itself, plus
   every caller whose own transitions name it. nil when the caller layer was not
   observed for `row`."
  [row]
  (when-let [callers (:density/caller-count row)]
    (inc (max 0 (long callers)))))

(defn rank
  "Rows that still owe a contract, strongest blocker first. Deterministic:
   score descending, then qn ascending, so two scans of one world agree. Rows
   whose caller layer was not observed carry a nil `:density/blocking-score`
   and sort after every scored row rather than being ordered by a number that
   was never measured.

   `contracted-pred` decides what already counts as a contract; by default any
   provenance but :none does, so the queue is the forms carrying none."
  ([rows] (rank rows contracted?))
  ([rows contracted-pred]
   (let [scored (into []
                      (comp (remove contracted-pred)
                            (map #(assoc % :density/blocking-score
                                         (blocking-score %))))
                      rows)]
     (vec (sort-by (juxt #(if-let [s (:density/blocking-score %)] (- (long s)) 1)
                         :density/qn)
                   scored)))))

(defn blocking-weight
  "Total anchor positions `rows` leave unsamplable: the sum of every still-owing
   row's blocking score. Rows `contracted-pred` accepts contribute nothing. nil
   when any owing row's caller layer was not observed."
  ([rows] (blocking-weight rows contracted?))
  ([rows contracted-pred]
   (let [ranked (rank rows contracted-pred)]
     (when (every? :density/blocking-score ranked)
       (transduce (map :density/blocking-score) + 0 ranked)))))

(defn inferable-blocking-weight
  "Total anchor positions `rows` leave unsamplable EVEN AFTER inference: the
   blocking weight of the forms that carry no contract and cannot have one
   inferred. A row a dry-run reached is as good as contracted here.

   nil when any uncontracted row's inferability was not observed — an
   unobserved cell is not a negative observation, so it abstains rather than
   counting as un-inferable."
  [rows]
  (when (every? #(or (contracted? %) (some? (:density/inferable? %))) rows)
    (blocking-weight rows #(or (contracted? %) (true? (:density/inferable? %))))))

(defn summarize
  "Contract density of `rows`, stratified twice: by the PROVENANCE each
   contract was obtained under, and by whether its shape pins any input.

   `:density/ratio` counts every contract however obtained. `:density/ratio-declared`
   counts only the ones a human wrote; the two differ by exactly `:density/inferred`.
   `:density/ratio-pinned` counts only contracts MEASURED to constrain an
   argument, so it is the share that can actually steer a generator.

   `:density/stub` + `:density/pinned` need not reach `:density/contracted`:
   a contract whose shape was never measured is counted in neither, because an
   unmeasured contract is not evidence of a stub OR of a pin."
  [rows]
  (let [total     (count rows)
        contracted-rows (filter contracted? rows)
        yes       (count contracted-rows)
        declared  (count (filter declared? rows))
        saturation (keep :density/saturation contracted-rows)
        stub      (count (filter #(= 1.0 %) saturation))
        pinned    (count (filter #(< % 1.0) saturation))
        ratio     (fn [n] (if (pos? total) (double (/ n total)) 0.0))]
    {:density/forms total
     :density/contracted yes
     :density/uncontracted (- total yes)
     :density/declared declared
     :density/inferred (- yes declared)
     :density/stub stub
     :density/pinned pinned
     :density/ratio (ratio yes)
     :density/ratio-declared (ratio declared)
     :density/ratio-pinned (ratio pinned)}))

(defn clj-file?
  [^java.io.File f]
  (and (.isFile f)
       (let [n (.getName f)]
         (or (str/ends-with? n ".clj") (str/ends-with? n ".cljc")))))

(defn clj-files
  "Clojure source files under `dir`, sorted by path. [] when unreadable.

   The walk is `source-tree/files`, pruned at clj-kondo configuration dirs, so
   a hook file never enters the abstention queue mallify draws targets from."
  [dir]
  (or (r/rescue nil
        (->> (source-tree/files dir) (filter clj-file?)
             (map #(.getPath ^java.io.File %)) sort vec))
      []))

(defn scan-file
  "Rows for one file on disk. [] when it cannot be read."
  ([file caller-count-fn]
   (scan-file file caller-count-fn (constantly nil)))
  ([file caller-count-fn inferable-fn]
   (if-let [source (r/rescue nil (slurp file))]
     (source-rows file source caller-count-fn inferable-fn)
     [])))

(defn scan-paths
  "Rows for every Clojure file under each of `dirs`."
  ([dirs caller-count-fn]
   (scan-paths dirs caller-count-fn (constantly nil)))
  ([dirs caller-count-fn inferable-fn]
   (into []
         (comp (mapcat clj-files)
               (mapcat #(scan-file % caller-count-fn inferable-fn)))
         dirs)))

(def default-caller-batch-size
  "qns per caller-count batch: the batch port is asked ceil(owing / this) times."
  1000)

(defn- planned-files
  "[[dir file] ...] for every Clojure file under each of `dirs`, in scan order."
  [dirs]
  (into [] (mapcat (fn [d] (map (fn [f] [d f]) (clj-files d)))) dirs))

(defn- bounded-scan
  "Scan `planned` ([dir file] pairs) in order with no caller layer, stopping
   BEFORE a file once `max-files` files were scanned or `budget-ms` elapsed on
   `now-fn`. -> {:rows :scanned n :stopped-by nil|:max-files|:budget-ms}."
  [planned inferable-fn {:keys [max-files budget-ms now-fn]}]
  (let [now-fn (or now-fn #(System/currentTimeMillis))
        t0     (when (pos-int? budget-ms) (now-fn))]
    (loop [todo planned, rows (transient []), n 0]
      (if-let [[_ file] (first todo)]
        (let [stop (cond
                     (and (pos-int? max-files) (>= n max-files))           :max-files
                     (and t0 (>= (- (long (now-fn)) (long t0)) budget-ms)) :budget-ms)]
          (if stop
            {:rows (persistent! rows) :scanned n :stopped-by stop}
            (recur (rest todo)
                   (reduce conj! rows (scan-file file (constantly nil) inferable-fn))
                   (inc n))))
        {:rows (persistent! rows) :scanned n :stopped-by nil}))))

(defn remaining-paths
  "The fewest paths naming exactly the files of `planned` ([dir file] pairs)
   that are NOT in `scanned-files`: a file is replaced by its highest ancestor
   (up to its scan dir) under which no listed file was scanned. Scan order is
   kept, so the result is a valid `:dirs` (or MCP `paths`) for the rest."
  [planned scanned-files]
  (let [scanned (set scanned-files)
        dirty   (into #{}
                      (mapcat (fn [[d f]]
                                (let [root (.getPath (java.io.File. ^String d))]
                                  (->> (.getParentFile (java.io.File. ^String f))
                                       (iterate #(some-> ^java.io.File % .getParentFile))
                                       (take-while some?)
                                       (map #(.getPath ^java.io.File %))
                                       (reduce (fn [acc p] (if (= p root) (reduced (conj acc p)) (conj acc p)))
                                               [])))))
                      (filter (fn [[_ f]] (scanned f)) planned))]
    (into []
          (comp (remove (fn [[_ f]] (scanned f)))
                (map (fn [[d f]]
                       (let [root (.getPath (java.io.File. ^String d))]
                         ;; a scan root that is itself a file names only itself
                         (if (= root (.getPath (java.io.File. ^String f)))
                           f
                           (loop [best f, ^java.io.File p (.getParentFile (java.io.File. ^String f))]
                             (if (or (nil? p) (dirty (.getPath p)))
                               best
                               (let [pp (.getPath p)]
                                 (if (= pp root) pp (recur pp (.getParentFile p))))))))))
                (distinct))
          planned)))

(defn- fill-caller-counts
  "Rows with :density/caller-count filled from `caller-counts-fn` (qns ->
   {qn count}, or nil when the batch could not be read), asked once per
   `batch-size` qns of the rows that are not :declared. A batch answering nil
   or throwing leaves its rows UNOBSERVED (nil), never zero; a qn missing from
   an answer likewise. -> {:rows :lookups n :failed n}."
  [rows caller-counts-fn batch-size]
  (let [qns     (into [] (comp (remove declared?) (map :density/qn) (distinct)) rows)
        batches (partition-all (max 1 (long batch-size)) qns)
        answers (mapv #(r/rescue nil (caller-counts-fn (vec %))) batches)
        counts  (into {} (comp (filter map?) cat) answers)]
    {:rows    (mapv (fn [row]
                      (let [c (when-not (declared? row) (get counts (:density/qn row)))]
                        (assoc row :density/caller-count
                               (when (number? c) (max 0 (long c))))))
                    rows)
     :lookups (count batches)
     :failed  (count (remove map? answers))}))

(defn abstention-map
  "The work queue for `dirs`: the density summary plus the forms owing a
   contract, ranked by what each one blocks.

   Caller layer. `caller-counts-fn` is the BATCH port: qns -> {qn count}, nil
   when it could not read. It is asked once per `caller-batch-size` (default
   1000) owing qns, so a scan of V owing vars costs ceil(V / batch) lookups.
   The ranking orders EVERY owing row by score, so every owing row needs its
   count: `limit` cannot cut lookups below one batch, and is applied after the
   rank as before. `caller-count-fn` (qn -> count) is the legacy per-var port,
   adapted into a batch that still makes one call per qn. Omitting both records
   an unobserved caller layer on every row, which propagates to a nil
   `blocking-weight` and an abstaining objective. `inferable-fn` maps a qn to
   whether a mallify dry-run could infer a contract for it; omitting it records
   an unobserved inferability layer, which is NOT the same as observing that
   nothing is inferable.

   Bound. `max-files` and `budget-ms` (elapsed on `now-fn`, default the wall
   clock) stop the source scan before the next file. The answer is then
   `:density/partial? true` with `:density/coverage` naming the files scanned,
   the total, what stopped it, and `:remaining-paths`: passing those as `dirs`
   scans exactly the files left. Summary and queue cover the scanned files only."
  [{:keys [dirs caller-count-fn caller-counts-fn caller-batch-size inferable-fn limit
           max-files budget-ms now-fn]
    :or {inferable-fn (constantly nil)
         caller-batch-size default-caller-batch-size}}]
  (let [planned  (planned-files dirs)
        scan     (bounded-scan planned inferable-fn
                               {:max-files max-files :budget-ms budget-ms :now-fn now-fn})
        port     (or caller-counts-fn
                     (when caller-count-fn
                       (fn [qns] (into {} (map (fn [qn] [qn (caller-count-fn qn)])) qns))))
        filled   (if port
                   (fill-caller-counts (:rows scan) port caller-batch-size)
                   {:rows (:rows scan) :lookups 0 :failed 0})
        rows     (:rows filled)
        ranked   (rank rows)
        partial? (some? (:stopped-by scan))]
    (cond-> {:density/summary (summarize rows)
             :density/queue (if (pos-int? limit) (vec (take limit ranked)) ranked)
             :density/queue-size (count ranked)
             :density/truncated? (boolean (and (pos-int? limit) (> (count ranked) limit)))
             :density/caller-lookups (:lookups filled)
             :density/partial? partial?}
      (pos? (:failed filled)) (assoc :density/caller-lookups-failed (:failed filled))
      partial? (assoc :density/coverage
                      {:files-total     (count planned)
                       :files-scanned   (:scanned scan)
                       :stopped-by      (:stopped-by scan)
                       :max-files       max-files
                       :budget-ms       budget-ms
                       :remaining-paths (remaining-paths
                                         planned
                                         (map second (take (:scanned scan) planned)))}))))

(m/=> fn-defs [:=> [:cat [:maybe :string]] [:vector :string]])
(m/=> contract-provenance
      [:=> [:cat [:maybe :string]] [:map-of :string Provenance]])
(m/=> contract-subjects [:=> [:cat [:maybe :string]] [:set :string]])
(m/=> provenance [:=> [:cat :map] Provenance])
(m/=> declared? [:=> [:cat :map] :boolean])
(m/=> contracted? [:=> [:cat :map] :boolean])
(m/=> blocking-score [:=> [:cat :map] [:maybe [:int {:min 1}]]])
(m/=> rank
      [:function
       [:=> [:cat [:sequential :map]] [:vector :map]]
       [:=> [:cat [:sequential :map] ifn?] [:vector :map]]])
(m/=> blocking-weight
      [:function
       [:=> [:cat [:sequential :map]] [:maybe [:int {:min 0}]]]
       [:=> [:cat [:sequential :map] ifn?] [:maybe [:int {:min 0}]]]])
(m/=> inferable-blocking-weight
      [:=> [:cat [:sequential :map]] [:maybe [:int {:min 0}]]])
(m/=> summarize [:=> [:cat [:sequential :map]] Summary])
(m/=> clj-files [:=> [:cat :any] [:vector :string]])
