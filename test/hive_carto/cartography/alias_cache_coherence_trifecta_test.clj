;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.alias-cache-coherence-trifecta-test
  "Trifecta regression lock for the carto edge silent-zero on freshly-scanned
   scopes.

   The read-path buckets a query scope through `scope/alias-set`, which caches
   the bucket per project-id (cache warmed on miss — the Pull half). A scan
   then writes edges under new :kg-edge/scope values (a path/alias form for the
   same project). With no Push-side invalidation, a bucket warmed BEFORE the
   scan is stale: it omits the freshly-written scope values, so the datalog
   `[?scope ...]` filter misses every new edge and carto_callers/implements/
   caller-count silently return 0.

   Subject: `run-coherence-contract` — models a post-scan read.
     warm bucket over `before` -> grow universe to `after` (the scan) ->
     `scope/invalidate-on-scan!` -> re-read. The Push hook MUST make the
     post-scan bucket equal a fresh bucket computed over `after`.

   Facets:
   - golden: pinned {:bucket :fresh :coherent?} per representative growth class
   - property: coherence invariant — post-scan bucket == fresh(after) for any
     after ⊇ before (invalidation reconciles the cache with the new universe)
   - mutation: the un-wired-scan defects (skip invalidation, read both reads
     pre-scan, drop pid) MUST be caught — each leaves a stale/wrong bucket."
  (:require [clojure.test :refer [is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.scope :as scope]
            [hive-carto.runtime.ports :as ports]))

;; ---------------------------------------------------------------------------
;; Deterministic fixture: a fixed scope universe, two projects + one alias.
;; alpha owns: "alpha", "/x/alpha/y" (path), "a-alias" (alias).  beta is the
;; disjoint project used to assert no cross-project leak into alpha's bucket.
;; ---------------------------------------------------------------------------

(defn- fixture-infer
  "Pure stand-in for the :kg/infer-scope runtime port over the fixture universe."
  [p]
  (cond
    (and (string? p) (.contains ^String p "alpha")) "alpha"
    (and (string? p) (.contains ^String p "beta"))  "beta"
    :else                                            nil))

(defn- fixture-resolve
  "Pure stand-in for :kg/resolve-project-id: only 'a-alias' is an alias."
  [pid]
  (if (= pid "a-alias") "alpha" pid))

(defmacro ^:private with-fixture-deps
  "Run body with pure canonicalization ports installed so the
   bucket is a deterministic function of the live-scopes universe alone."
  [& body]
  `(ports/with-ports {:kg/infer-scope        fixture-infer
                      :kg/resolve-project-id fixture-resolve}
     ~@body))

;; ---------------------------------------------------------------------------
;; Bucket reads against a controllable scope universe.
;; ---------------------------------------------------------------------------

(defn- fresh-read
  "Bucket for `pid` computed from a cleared cache over `universe`."
  [pid universe]
  (with-fixture-deps
    (with-redefs [scope/live-scopes (fn [] (vec universe))]
      (scope/clear-alias-cache!)
      (vec (sort (scope/alias-set pid))))))

(defn- post-scan-read
  "Model a post-scan read. Warm the bucket over `before`, grow the universe to
   `after` (the scan wrote new scope values), optionally fire the scan
   completion hook, then re-read the bucket."
  [pid before after invalidate?]
  (with-fixture-deps
    (let [live (atom (vec before))]
      (with-redefs [scope/live-scopes (fn [] @live)]
        (scope/clear-alias-cache!)
        (scope/alias-set pid)            ; Pull: warm over `before`
        (reset! live (vec after))        ; the scan added scope values
        (when invalidate?
          (scope/invalidate-on-scan!))   ; Push: the fix under test
        (vec (sort (scope/alias-set pid)))))))

;; ---------------------------------------------------------------------------
;; Subject + mutant model.
;; ---------------------------------------------------------------------------

(defn run-coherence-contract
  "Post-scan read coherence projection for one growth case
   `{:pid :before :after}`. `:bucket` is the post-scan read (Push fired);
   `:fresh` is the ground-truth bucket over `after`; `:coherent?` is their
   equality — the locked invariant."
  [{:keys [pid before after]}]
  (let [bucket (post-scan-read pid before after true)
        fresh  (fresh-read pid after)]
    {:pid pid :bucket bucket :fresh fresh :coherent? (= bucket fresh)}))

(defn- mutant
  "Build a broken contract impl from a buggy post-scan-read variant, so the
   golden/coherence comparison catches it."
  [bucket-fn]
  (fn [{:keys [pid before after]}]
    (let [bucket (bucket-fn pid before after)
          fresh  (fresh-read pid after)]
      {:pid pid :bucket bucket :fresh fresh :coherent? (= bucket fresh)})))

;; ---------------------------------------------------------------------------
;; Cases — one per growth class. before always = [pid] (cold cache warmed
;; against the minimal pre-scan universe), after grows with new scope tags.
;; ---------------------------------------------------------------------------

(def ^:private cases
  {:grow-path  {:pid "alpha" :before ["alpha"] :after ["alpha" "/x/alpha/y"]}
   :grow-alias {:pid "alpha" :before ["alpha"] :after ["alpha" "a-alias"]}
   :grow-both  {:pid "alpha" :before ["alpha"]
                :after ["alpha" "/x/alpha/y" "a-alias" "beta" "/x/beta/z"]}
   :no-growth  {:pid "alpha" :before ["alpha"] :after ["alpha"]}
   :novel-pid  {:pid "gamma" :before ["gamma"] :after ["gamma" "/x/alpha/y"]}})

;; ---------------------------------------------------------------------------
;; Property generator: after ⊇ before, pid always present in both.
;; ---------------------------------------------------------------------------

(def ^:private pids ["alpha" "beta" "gamma"])
(def ^:private extra-scopes ["/x/alpha/y" "a-alias" "/x/beta/z" "beta" "alpha"])

(def ^:private gen-case
  (gen/let [pid    (gen/elements pids)
            seed   (gen/vector (gen/elements extra-scopes) 0 4)
            added  (gen/vector (gen/elements extra-scopes) 0 4)]
    (let [before (vec (distinct (cons pid seed)))]
      {:pid    pid
       :before before
       :after  (vec (distinct (concat before added)))})))

(defn- coherent? [out] (true? (:coherent? out)))

(defn- assert-coherence-cases
  []
  ;; THE invariant: a post-scan read reconciles with the freshly-written
  ;; scope universe — the bucket gains every new scope value resolving to pid.
  (let [grow (run-coherence-contract (:grow-path cases))]
    (is (:coherent? grow) "post-scan bucket == fresh bucket over `after`")
    (is (some #{"/x/alpha/y"} (:bucket grow))
        "freshly-scanned path scope present in the post-scan bucket")
    (is (contains? (set (:bucket grow)) "alpha") "bucket always contains pid"))
  ;; Completeness: alpha's grown bucket holds pid + path + alias, NO beta leak.
  (let [{:keys [bucket]} (run-coherence-contract (:grow-both cases))]
    (is (= ["/x/alpha/y" "a-alias" "alpha"] bucket) "alpha bucket, sorted")
    (is (not (some #{"beta" "/x/beta/z"} bucket)) "no cross-project leak"))
  ;; Without growth the bucket is stable; novel pid is a singleton on itself.
  (is (= ["alpha"] (:bucket (run-coherence-contract (:no-growth cases)))))
  (is (= ["gamma"] (:bucket (run-coherence-contract (:novel-pid cases))))
      "novel pid: path resolving to alpha does NOT enter gamma's bucket")
  ;; THE bug, asserted directly: a scan with NO invalidation leaves a stale
  ;; bucket that omits the freshly-written scope value (the silent-zero).
  (is (= ["alpha"] (post-scan-read "alpha" ["alpha"] ["alpha" "/x/alpha/y"] false))
      "stale: no-invalidate bucket misses the new scan scope")
  (is (not= (post-scan-read "alpha" ["alpha"] ["alpha" "/x/alpha/y"] false)
            (post-scan-read "alpha" ["alpha"] ["alpha" "/x/alpha/y"] true))
      "invalidation changes the post-scan bucket"))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta coherence-contract
  hive-carto.cartography.alias-cache-coherence-trifecta-test/run-coherence-contract
  {:golden-path "test/golden/cartography/scope/alias-cache-coherence.edn"
   :cases       cases
   :gen         gen-case
   :pred        coherent?
   :property-type :pred
   :num-tests   200
   :mutations
   ;; Each mutant models a way the Push hook can be wrong; every one must be
   ;; caught (differs from the golden / breaks coherence) on >=1 case.
   [["no-invalidate"   (mutant (fn [pid before after]
                                  (post-scan-read pid before after false)))]
    ["both-pre-scan"   (mutant (fn [pid before _after]
                                 ;; reads the bucket as if the scan never grew
                                 ;; the universe — fresh also over `before`.
                                 (fresh-read pid before)))]
    ["drop-pid"        (mutant (fn [pid before after]
                                 (vec (remove #{pid} (post-scan-read pid before after true)))))]]
   :assert assert-coherence-cases})

(comment
  (clojure.test/run-tests 'hive-carto.cartography.alias-cache-coherence-trifecta-test))
