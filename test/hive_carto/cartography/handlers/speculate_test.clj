(ns hive-carto.cartography.handlers.speculate-test
  "Trifecta tests for U2.1 — handle-speculate-branches.

   AXIOM:    snapshot/rollback isolation — branch B sees clean baseline
             unaffected by branch A's mutations; final filesystem state
             matches the pre-speculation baseline (unless :apply? + winner).
   HAPPY:    preview path returns evaluations + winner without committing;
             :apply? true commits the winner via apply-patch! and writes
             land on disk; the winner's :total-score >= every loser.
   SAD:      a branch whose ops fail mid-application is :disqualified?,
             never wins, leaves the filesystem unchanged (rollback ok).
   EVIL:     bad input shape — empty branches, missing :id, missing :ops,
             unknown :op, duplicate :id — early reject with :error.

   Builds on the same JSON-decode helper as refactor-tx-test."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.handlers.speculate :as h]
            [hive-carto.carto-editing.speculate :as spec]
            [hive-carto.carto-editing.behavior-iso :as bi]
            [hive-carto.carto-editing.patch :as patch]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(def ^:private src-alpha
  (str "(ns my.app.core)\n\n"
       "(defn alpha [x] (inc x))\n"))

(defn- temp-clj
  "Write `content` to a fresh temp .clj file inside its OWN temp directory.
   Returns the absolute path.

   The directory doubles as the write scope: carto contains every patch path to
   its scope's canonical root and refuses escapees as :patch/outside-scope
   (879f7e4), so an APPLY against a bare /tmp file is refused before any
   effect. Pair with `scope-of` on any :apply? true call."
  ([] (temp-clj src-alpha))
  ([content]
   (let [dir (java.nio.file.Files/createTempDirectory
              "speculate-" (make-array java.nio.file.attribute.FileAttribute 0))
         d   (doto (.toFile dir) .deleteOnExit)
         f   (doto (java.io.File. d "core.clj") .deleteOnExit)]
     (spit f content)
     (.getAbsolutePath f))))

(defn- scope-of
  "The write scope for a fixture produced by `temp-clj`: its parent directory."
  [path]
  (.getParent (java.io.File. ^String path)))

(defn- decode
  [result]
  (let [text (or (:text result) (pr-str result))]
    (try
      (let [parsed (json/read-str text :key-fn keyword)]
        (if (map? parsed) parsed {:text text}))
      (catch Exception _ {:text text}))))

;; =============================================================================
;; AXIOM — engine-level invariants on speculate!
;; =============================================================================

(deftest axiom-rollback-restores-baseline
  (testing "every branch fully rolls back regardless of probe outcome"
    (let [path (temp-clj)
          orig (slurp path)
          br-1 {:id "tweak-alpha"
                :patch (patch/carto-patch :patch/replace-form
                                          {:qn  "my.app.core/alpha"
                                           :file path
                                           :new-body "(defn alpha [x] (* x 2))"})}
          br-2 {:id "tweak-alpha-add"
                :patch (patch/carto-patch :patch/replace-form
                                          {:qn  "my.app.core/alpha"
                                           :file path
                                           :new-body "(defn alpha [x] (+ x 100))"})}
          ;; explicit small probe set — we only care about probe::syntax-ok
          ;; here so the test is offline (no scope, no kg-iso).
          res  (spec/speculate! [br-1 br-2]
                                {:probes [:probe/syntax-ok :probe/lines-delta]
                                 :select :all
                                 :apply? false})
          data (:ok res)]
      (is (= orig (slurp path))
          "filesystem matches baseline after speculation with apply?=false")
      (is (= 2 (count (:evaluations data))))
      (is (every? :rollback-ok? (:evaluations data))
          "every branch reports successful rollback")
      (is (some? (:winner-id data)) "a winner is picked"))))

(deftest axiom-branch-isolation
  (testing "branch B sees pristine baseline — not branch A's residue"
    (let [path (temp-clj)
          orig (slurp path)
          ;; Branch A replaces alpha with a 5-line body. If isolation is
          ;; broken, branch B's pre-snapshot would already contain branch
          ;; A's mutation, so branch B's :probe/lines-delta would be 0
          ;; (no further change). We assert both branches see the SAME
          ;; non-zero lines-delta against the baseline.
          br-1 {:id "br-a"
                :patch (patch/carto-patch :patch/replace-form
                                          {:qn  "my.app.core/alpha"
                                           :file path
                                           :new-body "(defn alpha [x]\n  (let [a 1\n        b 2\n        c 3]\n    (+ a b c x)))"})}
          br-2 {:id "br-b"
                :patch (patch/carto-patch :patch/replace-form
                                          {:qn  "my.app.core/alpha"
                                           :file path
                                           :new-body "(defn alpha [x]\n  (let [a 1\n        b 2\n        c 3]\n    (+ a b c x)))"})}
          res  (spec/speculate! [br-1 br-2]
                                {:probes [:probe/lines-delta]
                                 :apply? false})
          evals (:evaluations (:ok res))
          deltas (mapv (comp :detail :probe/lines-delta :probes) evals)]
      (is (= orig (slurp path)))
      (is (= 2 (count deltas)))
      ;; Both branches mutated alpha to the SAME 5-line body, so both
      ;; should report identical line-deltas if (and only if) they each
      ;; saw the original 3-line baseline.
      (is (= (first deltas) (second deltas))
          "both branches report identical lines-delta against baseline"))))

;; =============================================================================
;; EVIL — input validation via the MCP handler facade
;; =============================================================================

(deftest evil-empty-branches
  (let [r (h/handle-speculate-branches {:branches []})
        d (decode r)]
    (is (some? (:error d)))
    (is (str/includes? (str (:error d)) "empty"))))

(deftest evil-missing-branches
  (let [r (h/handle-speculate-branches {})
        d (decode r)]
    (is (some? (:error d)))
    (is (str/includes? (str (:error d)) "required"))))

(deftest evil-non-sequential-branches
  (let [r (h/handle-speculate-branches {:branches {:not "a vec"}})
        d (decode r)]
    (is (some? (:error d)))))

(deftest evil-branch-without-id
  (let [r (h/handle-speculate-branches
           {:branches [{:ops [{:op :write-form
                               :qn "ns/x" :new-body "(defn x [])"}]}]})
        d (decode r)]
    (is (some? (:error d)))
    (is (str/includes? (str (:error d)) "id"))))

(deftest evil-branch-with-empty-ops
  (let [r (h/handle-speculate-branches
           {:branches [{:id "a" :ops []}]})
        d (decode r)]
    (is (some? (:error d)))
    (is (str/includes? (str (:error d)) "empty"))))

(deftest evil-unknown-op-inside-branch
  (let [r (h/handle-speculate-branches
           {:branches [{:id "a" :ops [{:op :nope :file "/tmp/x"}]}]})
        d (decode r)]
    (is (some? (:error d)))
    (is (str/includes? (str (:error d)) "unknown"))
    (is (str/includes? (str (:error d)) "branch 'a'"))))

(deftest evil-duplicate-branch-ids
  (let [path (temp-clj)
        op   {:op :replace-form :qn "my.app.core/alpha" :file path
              :new-body "(defn alpha [x] x)"}
        r (h/handle-speculate-branches
           {:branches [{:id "dup" :ops [op]}
                       {:id "dup" :ops [op]}]})
        d (decode r)]
    (is (some? (:error d)))
    (is (str/includes? (str/lower-case (str (:error d))) "unique"))))

;; =============================================================================
;; HAPPY — preview never writes, winner has highest score
;; =============================================================================

(deftest happy-preview-no-disk-writes
  (testing "preview path returns evaluations + winner without committing"
    (let [path (temp-clj)
          orig (slurp path)
          r    (h/handle-speculate-branches
                {:branches
                 [{:id "small"
                   :label "minimal change"
                   :ops [{:op :replace-form :qn "my.app.core/alpha"
                          :file path
                          :new-body "(defn alpha [x] x)"}]}
                  {:id "large"
                   :label "noisier rewrite"
                   :ops [{:op :replace-form :qn "my.app.core/alpha"
                          :file path
                          :new-body "(defn alpha [x]\n  (let [y 1\n        z 2]\n    (+ x y z)))"}]}]
                 :probes [:probe/syntax-ok :probe/lines-delta]
                 :preview? true})
          d (decode r)]
      (is (= orig (slurp path)) "preview never writes")
      (is (= "speculate-branches" (:command d)))
      (is (= 2 (:branches-evaluated d)))
      (is (false? (:applied? d)))
      (is (true?  (:preview? d)))
      (is (some? (:winner-id d)))
      (let [evals (:evaluations d)
            winner (some #(when (= (:branch-id %) (:winner-id d)) %) evals)
            losers (remove #(= (:branch-id %) (:winner-id d)) evals)]
        (is (every? #(<= (:total-score %) (:total-score winner)) losers)
            "winner score >= every loser score")))))

(deftest happy-winner-is-smaller-blast-radius
  (testing "lines-delta probe ranks the surgical branch above the noisy one"
    (let [path (temp-clj)
          r    (h/handle-speculate-branches
                {:branches
                 [{:id "small"
                   :ops [{:op :replace-form :qn "my.app.core/alpha"
                          :file path
                          :new-body "(defn alpha [x] x)"}]}
                  {:id "large"
                   :ops [{:op :replace-form :qn "my.app.core/alpha"
                          :file path
                          :new-body "(defn alpha [x]\n  (let [y 1\n        z 2\n        w 3\n        v 4]\n    (+ x y z w v)))"}]}]
                 :probes [:probe/lines-delta]
                 :preview? true})
          d (decode r)]
      (is (= "small" (:winner-id d))
          "lines-delta favors the smaller change"))))

;; =============================================================================
;; SAD — branch ops fail → disqualified, never wins, no disk side-effects
;; =============================================================================

(deftest sad-failing-branch-disqualified
  (testing "a branch whose op targets a non-existent file is disqualified"
    (let [path (temp-clj)
          orig (slurp path)
          r    (h/handle-speculate-branches
                {:branches
                 [{:id "good"
                   :ops [{:op :replace-form :qn "my.app.core/alpha"
                          :file path
                          :new-body "(defn alpha [x] x)"}]}
                  {:id "bad"
                   :ops [{:op :replace-form :qn "my.app.core/alpha"
                          :file "/this/does/not/exist.clj"
                          :new-body "(defn alpha [x] x)"}]}]
                 :probes [:probe/syntax-ok]
                 :preview? true})
          d (decode r)
          evals (:evaluations d)
          bad   (some #(when (= (:branch-id %) "bad") %) evals)]
      (is (= orig (slurp path)) "no writes leak from the failing branch")
      (is (true? (:disqualified? bad))
          "the bad branch is marked disqualified")
      (is (not= "bad" (:winner-id d))
          "a disqualified branch never wins")
      (is (= "good" (:winner-id d))))))

(deftest sad-no-winner-when-all-disqualified
  (testing "all branches fail → no winner, no apply, baseline preserved"
    (let [orig-paths-r (h/handle-speculate-branches
                       {:branches
                        [{:id "x"
                          :ops [{:op :replace-form :qn "x/y"
                                 :file "/nope/a.clj" :new-body "(def y 1)"}]}
                         {:id "z"
                          :ops [{:op :replace-form :qn "x/y"
                                 :file "/nope/b.clj" :new-body "(def y 1)"}]}]
                        :probes [:probe/syntax-ok]
                        :preview? true})
          d (decode orig-paths-r)]
      (is (nil? (:winner-id d)))
      (is (false? (:applied? d)))
      (is (every? :disqualified? (:evaluations d))))))

;; =============================================================================
;; APPLY — :apply? true commits the winner atomically
;; =============================================================================

(deftest apply-commits-winner-only
  (testing ":apply? true writes the winning patch to disk"
    (let [path (temp-clj)
          orig (slurp path)
          r    (h/handle-speculate-branches
                {:scope (scope-of path)
                 :branches
                 [{:id "small"
                   :ops [{:op :replace-form :qn "my.app.core/alpha"
                          :file path
                          :new-body "(defn alpha [x] x)"}]}
                  {:id "large"
                   :ops [{:op :replace-form :qn "my.app.core/alpha"
                          :file path
                          :new-body "(defn alpha [x]\n  (let [y 1\n        z 2]\n    (+ x y z)))"}]}]
                 :probes  [:probe/lines-delta]
                 :apply?  true})
          d (decode r)
          after (slurp path)]
      (is (true? (:applied? d)))
      (is (= "small" (:winner-id d)))
      (is (not= orig after) "winner's patch landed on disk")
      (is (str/includes? after "(defn alpha [x] x)")
          "post-state matches the winner's body, not any loser's"))))

;; =============================================================================
;; B1 — :probe/behavior-iso probe
;; =============================================================================

(deftest behavior-iso-probe-passes-when-equivalent
  (testing "probe gets pre-bindings + samples via ctx; equivalent → 1.0 :ok? true"
    (let [pre {"speculate-test/f" inc}
          ctx {:pre-bindings  pre
               :samples-by-qn {"speculate-test/f" [[1] [2] [3]]}
               :epsilon       nil
               :skip-qns      nil}
          ;; verify-behavior with pre = inc and post resolved from current
          ;; classpath would fail (no real var) — so we monkey-patch
          ;; snapshot-bindings to mirror pre, simulating a no-op refactor.
          res (with-redefs [bi/snapshot-bindings
                            (constantly pre)]
                (#'spec/behavior-iso-probe ctx))]
      (is (= 1.0 (:score res)))
      (is (true? (:ok? res)))
      (is (= :equivalent (:detail res))))))

(deftest behavior-iso-probe-fails-on-divergence
  (testing "probe surfaces divergence — 0.0 :ok? false :detail = err"
    (let [pre {"speculate-test/g" inc}
          ctx {:pre-bindings  pre
               :samples-by-qn {"speculate-test/g" [[1]]}}
          res (with-redefs [bi/snapshot-bindings
                            (constantly {"speculate-test/g" dec})]
                (#'spec/behavior-iso-probe ctx))]
      (is (= 0.0 (:score res)))
      (is (false? (:ok? res))))))

(deftest behavior-iso-probe-skips-without-samples
  (testing "no samples-by-qn → graceful skip (1.0 :ok? :no-samples)"
    (let [res (#'spec/behavior-iso-probe {:pre-bindings  nil
                                          :samples-by-qn nil})]
      (is (= 1.0 (:score res)))
      (is (true? (:ok? res)))
      (is (= :no-samples (:detail res))))))

(deftest preserve-return-shape-probe-flags-leaked-keys
  (let [res (#'spec/preserve-return-shape-probe
             {:return-shape {:before #{:job :rendered}
                             :after  #{:job :rendered :tmp}}})]
    (is (= 0.0 (:score res)))
    (is (false? (:ok? res)))
    (is (= #{:tmp} (get-in res [:detail :leaked])))))
