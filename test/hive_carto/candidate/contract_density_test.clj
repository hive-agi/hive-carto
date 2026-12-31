;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.contract-density-test
  "The abstention map — what a codebase cannot yet say about itself, ranked,
   and WHOSE word each contract is."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.candidate.contract-density :as cd]
            [malli.core :as m]))

(def source
  (str "(ns demo.density\n"
       "  (:require [malli.core :as m]))\n\n"
       "(def not-a-fn 1)\n\n"
       "(defn contracted [x] x)\n\n"
       "(defn- bare-private [x] x)\n\n"
       "(defn bare-public [x] x)\n\n"
       "(defn guessed [x] x)\n\n"
       "(defmulti a-multi :kind)\n\n"
       "(m/=> contracted [:=> [:cat :int] :int])\n"
       "(m/=> guessed [:=> {:provenance/kind :inferred-runtime\n"
       "                    :provenance/samples 8}\n"
       "               [:cat :int] :int])\n"))

(deftest only-callable-defs-are-counted
  (testing "a def or defmulti cannot carry a function schema, so it is not a debt"
    (is (= ["contracted" "bare-private" "bare-public" "guessed"]
           (cd/fn-defs source)))))

(deftest a-contract-is-read-with-the-provenance-it-was-installed-under
  (testing "a satellite carrying no malli properties is a human's word"
    (is (= :declared (get (cd/contract-provenance source) "contracted"))))
  (testing "a satellite whose properties record an inferred kind is NOT declared"
    (is (= :inferred (get (cd/contract-provenance source) "guessed"))))
  (testing "an uncontracted subject appears nowhere in the map"
    (is (nil? (get (cd/contract-provenance source) "bare-public"))))
  (testing "subjects are still enumerable regardless of provenance"
    (is (= #{"contracted" "guessed"} (cd/contract-subjects source)))))

(deftest rows-report-what-each-form-can-say-for-itself
  (let [rows (cd/source-rows "demo.clj" source (constantly 0))
        by-qn (into {} (map (juxt :density/qn identity)) rows)]
    (is (= 4 (count rows)))
    (is (= {"demo.density/contracted" :declared
            "demo.density/guessed" :inferred
            "demo.density/bare-private" :none
            "demo.density/bare-public" :none}
           (update-vals by-qn :density/provenance)))
    (testing "every scanned row satisfies the Row contract"
      (is (every? #(m/validate cd/Row %) rows)
          (pr-str (remove #(m/validate cd/Row %) rows))))
    (testing "an inferred contract is a contract, but it is not declared"
      (let [guessed (by-qn "demo.density/guessed")]
        (is (cd/contracted? guessed))
        (is (not (cd/declared? guessed)))))
    (testing "with no inferability layer wired, no row claims to be uninferable"
      (is (every? #(nil? (:density/inferable? %)) rows)))))

(deftest inferability-is-observed-or-absent-never-assumed-false
  (testing "a wired dry-run records what it actually found, true AND false"
    (let [rows (cd/source-rows "demo.clj" source (constantly 0)
                               {"demo.density/bare-public" true
                                "demo.density/bare-private" false})]
      (is (= {"demo.density/bare-public" true
              "demo.density/bare-private" false
              "demo.density/contracted" nil
              "demo.density/guessed" nil}
             (update-vals (into {} (map (juxt :density/qn identity)) rows)
                          :density/inferable?)))))
  (testing "a dry-run that throws leaves the cell UNOBSERVED, not false"
    (let [rows (cd/source-rows "demo.clj" source (constantly 0)
                               (fn [_] (throw (ex-info "mallify blew up" {}))))]
      (is (every? #(nil? (:density/inferable? %)) rows))
      (is (not-any? #(false? (:density/inferable? %)) rows)))))

(deftest a-file-without-a-namespace-yields-nothing
  (is (= [] (cd/source-rows "x.clj" "(defn orphan [x] x)\n" (constantly 0))))
  (is (= [] (cd/source-rows "x.clj" nil (constantly 0)))))

(deftest the-queue-ranks-by-what-each-absence-blocks
  (let [rows [{:density/qn "a/one" :density/file "f" :density/provenance :none
               :density/caller-count 9 :density/inferable? nil}
              {:density/qn "a/two" :density/file "f" :density/provenance :none
               :density/caller-count 1 :density/inferable? nil}
              {:density/qn "a/three" :density/file "f"
               :density/provenance :declared
               :density/caller-count 99 :density/inferable? nil}
              {:density/qn "a/four" :density/file "f"
               :density/provenance :inferred
               :density/caller-count 4 :density/inferable? nil}]
        ranked (cd/rank rows)]
    (is (= ["a/one" "a/two"] (map :density/qn ranked))
        "a form that carries a contract is not in the mallify queue however
         central it is, and an inferred contract is still a contract")
    (is (= [10 2] (map :density/blocking-score ranked))
        "the form itself plus every caller whose transitions name it")
    (testing "counting only DECLARED contracts puts the guessed form back on the hook"
      (is (= ["a/one" "a/four" "a/two"]
             (map :density/qn (cd/rank rows cd/declared?)))))))

(deftest ranking-is-deterministic
  (let [rows [{:density/qn "a/z" :density/provenance :none :density/caller-count 3}
              {:density/qn "a/a" :density/provenance :none :density/caller-count 3}]]
    (is (= ["a/a" "a/z"] (map :density/qn (cd/rank rows))))
    (is (= (cd/rank rows) (cd/rank (reverse rows)))
        "two scans of one world must agree")))

(deftest summary-measures-how-much-of-the-code-speaks-for-itself
  (let [rows [{:density/provenance :declared} {:density/provenance :none}
              {:density/provenance :none} {:density/provenance :none}]
        s    (cd/summarize rows)]
    (is (= 4 (:density/forms s)))
    (is (= 1 (:density/contracted s)))
    (is (= 3 (:density/uncontracted s)))
    (is (= 0.25 (:density/ratio s))))
  (testing "an inferred contract counts as speaking, however weakly"
    (is (= 1 (:density/contracted (cd/summarize [{:density/provenance :inferred}])))))
  (testing "a row that states no provenance is uncontracted, never contracted"
    (is (= 0 (:density/contracted (cd/summarize [{:density/qn "a/b"}])))))
  (testing "an empty observation is 0.0, never a division by zero"
    (is (= 0.0 (:density/ratio (cd/summarize []))))))

(def saturated-source
  (str "(ns demo.satur\n"
       "  (:require [malli.core :as m]))\n\n"
       "(defn stubbed [x] x)\n\n"
       "(defn pinned [x] x)\n\n"
       "(defn bare [x] x)\n\n"
       "(m/=> stubbed [:=> [:cat :any] :boolean])\n"
       "(m/=> pinned [:=> [:cat :string] :int])\n"))

(deftest saturation-separates-a-spine-from-a-stub
  (let [by-subject (cd/contract-saturation saturated-source)]
    (testing "a contract is measured on how much of its argument list it pins"
      (is (= 1.0 (get by-subject "stubbed")))
      (is (= 0.0 (get by-subject "pinned"))))
    (testing "keyed by qualified name too, exactly like contract-provenance"
      (is (= 1.0 (get by-subject "demo.satur/stubbed")))
      (is (= 0.0 (get by-subject "demo.satur/pinned"))))
    (testing "a fn with no satellite is ABSENT, never present as 0.0 — an
              unmeasured contract is not evidence of a pin"
      (is (not (contains? by-subject "bare"))))))

(deftest rows-carry-the-shape-of-the-contract-they-found
  (let [rows (cd/source-rows "f.clj" saturated-source (constantly nil))
        by-qn (into {} (map (juxt :density/qn identity)) rows)]
    (is (= 1.0 (get-in by-qn ["demo.satur/stubbed" :density/saturation])))
    (is (= 0.0 (get-in by-qn ["demo.satur/pinned" :density/saturation])))
    (testing "an uncontracted form has no shape to measure, so it stays nil"
      (is (nil? (get-in by-qn ["demo.satur/bare" :density/saturation]))))
    (testing "both contracts are :declared — provenance and saturation are
              INDEPENDENT: a hand-written contract can still be a stub"
      (is (= :declared (get-in by-qn ["demo.satur/stubbed" :density/provenance])))
      (is (= :declared (get-in by-qn ["demo.satur/pinned" :density/provenance]))))))

(deftest summary-counts-stubs-apart-from-pins
  (let [s (cd/summarize (cd/source-rows "f.clj" saturated-source (constantly nil)))]
    (is (= 3 (:density/forms s)))
    (is (= 2 (:density/contracted s)))
    (testing "the headline ratio counts both; only ratio-pinned counts the spine"
      (is (= 2 (:density/declared s)))
      (is (= 1 (:density/stub s)))
      (is (= 1 (:density/pinned s)))
      (is (< (:density/ratio-pinned s) (:density/ratio-declared s))
          "a declared stub inflates ratio-declared but not ratio-pinned"))
    (testing "a contracted row whose shape was never measured counts as neither
              a stub nor a pin, so the two never sum past :contracted"
      (let [u (cd/summarize [{:density/provenance :declared}
                             {:density/provenance :declared
                              :density/saturation 1.0}])]
        (is (= 2 (:density/contracted u)))
        (is (= 1 (:density/stub u)))
        (is (= 0 (:density/pinned u)))))))

(deftest a-row-without-a-measured-shape-is-still-a-row
  ;; :density/saturation arrived after the other producers of a Row. Requiring
  ;; it would have made every pre-existing producer emit an INVALID row, and
  ;; the objective reads row validity as a licence to score — so the whole
  ;; metric would have silently abstained rather than failed loudly.
  (let [valid? (m/validator cd/Row)
        without {:density/qn "a/b"
                 :density/file "f.clj"
                 :density/provenance :declared
                 :density/caller-count nil
                 :density/inferable? nil}]
    (testing "a producer that never heard of saturation still yields a valid row"
      (is (true? (valid? without))))
    (testing "and so does one that reports the shape as unmeasured"
      (is (true? (valid? (assoc without :density/saturation nil)))))
    (testing "a measured shape validates, and an out-of-range one does not"
      (is (true? (valid? (assoc without :density/saturation 1.0))))
      (is (true? (valid? (assoc without :density/saturation 0.0))))
      (is (false? (valid? (assoc without :density/saturation 1.5))))
      (is (false? (valid? (assoc without :density/saturation "1.0")))))))

(defn- row
  [qn provenance caller-count inferable?]
  {:density/qn qn
   :density/file "f"
   :density/provenance provenance
   :density/caller-count caller-count
   :density/inferable? inferable?})

(deftest declared-weight-and-inferable-weight-are-different-questions
  (let [rows [(row "a/declared" :declared 3 nil)
              (row "a/guessed" :inferred 2 nil)
              (row "a/reachable" :none 1 true)
              (row "a/hopeless" :none 0 false)]]
    (testing "the default weight asks who carries any contract at all"
      (is (= 3 (cd/blocking-weight rows))
          "2 for the reachable form, 1 for the hopeless one"))
    (testing "the declared weight puts the inferred contract back on the hook"
      (is (= 6 (cd/blocking-weight rows cd/declared?))
          "3 for the guessed form on top of the 3 already owed"))
    (testing "the inferable weight counts only what inference cannot reach"
      (is (= 1 (cd/inferable-blocking-weight rows))
          "the hopeless form alone; a dry-run answers for the reachable one"))
    (testing "the two components move in opposite directions"
      (let [declared-instead (assoc-in rows [1 :density/provenance] :declared)]
        (is (< (cd/blocking-weight declared-instead cd/declared?)
               (cd/blocking-weight rows cd/declared?)))
        (is (= (cd/inferable-blocking-weight declared-instead)
               (cd/inferable-blocking-weight rows))
            "declaring a contract does not change what inference could reach")))))

(deftest an-unobserved-cell-abstains-rather-than-scoring-as-a-negative
  (testing "an unobserved caller layer abstains the weight"
    (is (nil? (cd/blocking-weight [(row "a/x" :none nil true)])))
    (is (nil? (cd/inferable-blocking-weight [(row "a/x" :none nil false)]))))
  (testing "an unobserved inferability abstains the inferable weight ONLY"
    (let [rows [(row "a/x" :none 0 nil)]]
      (is (= 1 (cd/blocking-weight rows)))
      (is (nil? (cd/inferable-blocking-weight rows))
          "an unobserved cell is not a negative observation")))
  (testing "inferability need not be observed for a form already contracted"
    (is (= 0 (cd/inferable-blocking-weight [(row "a/x" :declared 4 nil)]))))
  (testing "an observed false and an unobserved nil are different answers"
    (is (not= (cd/inferable-blocking-weight [(row "a/x" :none 0 false)])
              (cd/inferable-blocking-weight [(row "a/x" :none 0 nil)])))))

(deftest an-unrecognised-provenance-kind-is-never-read-as-declared
  (testing "props stating an out-of-set kind read as the WEAKEST evidence"
    ;; contract/provenance-props answers nil for a kind outside evidence-kinds,
    ;; so classifying on its result alone routes an unknown kind into the
    ;; :declared arm — the strongest reading, and score inflation by guessing.
    ;; A declared contract is written with NO props at all, so props stating
    ;; any kind already prove the contract is not a human declaration.
    (is (= :inferred (#'cd/props->provenance {:provenance/kind :human}))
        "an out-of-set kind must not count as a human declaration")
    (is (= :inferred (#'cd/props->provenance {:provenance/kind :inferred-runtime})))
    (is (= :inferred (#'cd/props->provenance {:provenance/kind :inferred-static})))
    (is (= :declared (#'cd/props->provenance {:provenance/kind :declared})))
    (is (= :declared (#'cd/props->provenance {}))
        "no kind recorded at all is a contract nobody generated")))

(deftest scanning-a-directory-produces-the-work-queue
  (let [dir  (str (java.nio.file.Files/createTempDirectory
                   "density" (make-array java.nio.file.attribute.FileAttribute 0)))
        file (str dir "/demo.clj")]
    (io/make-parents file)
    (spit file source)
    (let [out (cd/abstention-map {:dirs [dir]})]
      (is (= 4 (:density/forms (:density/summary out))))
      (is (= 2 (:density/contracted (:density/summary out))))
      (is (= 2 (:density/queue-size out)))
      (is (false? (:density/truncated? out)))
      (testing "the queue is the forms carrying NO contract at all"
        (is (= ["demo.density/bare-private" "demo.density/bare-public"]
               (sort (map :density/qn (:density/queue out)))))))
    (testing "an unwired dry-run leaves inferability unobserved on every row"
      (is (every? #(nil? (:density/inferable? %))
                  (:density/queue (cd/abstention-map {:dirs [dir]})))))
    (testing "a wired dry-run reaches the scan"
      (is (= [true true]
             (map :density/inferable?
                  (:density/queue
                   (cd/abstention-map {:dirs [dir]
                                       :inferable-fn (constantly true)}))))))
    (testing "a limit truncates LOUDLY"
      (let [out (cd/abstention-map {:dirs [dir] :limit 1})]
        (is (= 1 (count (:density/queue out))))
        (is (= 2 (:density/queue-size out)))
        (is (true? (:density/truncated? out)))))))

;; ---------------------------------------------------------------------------
;; Cost shape: caller counts are fetched in
;; batches, not one KG round trip per owing var, and the scan is bounded.
;; ---------------------------------------------------------------------------

(defn- owing-source
  "ns `t.n<i>` with `n` bare defns and one contracted defn."
  [i n]
  (str "(ns t.n" i " (:require [malli.core :as m]))\n"
       (apply str (for [k (range n)] (str "(defn owe" k " [x] x)\n")))
       "(defn ok [x] x)\n(m/=> ok [:=> [:cat :int] :int])\n"))

(defn- owing-tree!
  "A temp dir of `files` files, two per subdir, with `per-file` owing defns
   and one contracted defn each."
  [files per-file]
  (let [dir (str (java.nio.file.Files/createTempDirectory
                  "density-cost" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (doseq [i (range files)]
      (let [f (io/file dir (str "sub" (quot i 2)) (str "n" i ".clj"))]
        (io/make-parents f)
        (spit f (owing-source i per-file))))
    dir))

(defn- stub-count [qn] (mod (hash qn) 7))

(defn- counting-batch
  "A caller-counts port stub: qns -> {qn count}, recording each call's qns."
  [calls]
  (fn [qns] (swap! calls conj (vec qns))
    (into {} (map (juxt identity stub-count)) qns)))

(deftest caller-counts-are-fetched-in-one-batch-not-one-per-var
  (let [dir   (owing-tree! 4 6)       ; 24 owing vars, 4 contracted
        calls (atom [])
        out   (cd/abstention-map {:dirs [dir] :limit 3
                                  :caller-counts-fn (counting-batch calls)})]
    (testing "ONE lookup for 24 owing vars (the per-var layer made 24)"
      (is (= 1 (count @calls)))
      (is (= 24 (count (first @calls))))
      (is (= 1 (:density/caller-lookups out))))
    (testing "declared rows are never asked for"
      (is (not-any? #(re-find #"/ok$" %) (first @calls))))
    (testing "the ordering contract holds: score desc, then qn asc, then limit"
      (let [expected (->> (first @calls)
                          (sort-by (juxt #(- (inc (stub-count %))) identity))
                          (take 3))]
        (is (= expected (map :density/qn (:density/queue out))))
        (is (= 24 (:density/queue-size out)))
        (is (true? (:density/truncated? out)))
        (is (every? :density/blocking-score (:density/queue out)))))
    (testing "a bounded batch size gives ceil(vars / batch) lookups"
      (let [calls (atom [])
            out   (cd/abstention-map {:dirs [dir] :caller-batch-size 10
                                      :caller-counts-fn (counting-batch calls)})]
        (is (= [10 10 4] (mapv count @calls)))
        (is (= 3 (:density/caller-lookups out)))))
    (testing "a failing batch leaves its rows UNOBSERVED (nil), never zero"
      (let [out (cd/abstention-map {:dirs [dir] :caller-counts-fn (fn [_] nil)})]
        (is (every? #(nil? (:density/blocking-score %)) (:density/queue out)))
        (is (= 1 (:density/caller-lookups-failed out)))))))

(deftest a-scan-past-its-budget-answers-partial-with-the-paths-that-complete-it
  (let [dir (owing-tree! 6 2)]          ; sub0/{n0,n1} sub1/{n2,n3} sub2/{n4,n5}
    (testing "within budget the answer is complete"
      (let [out (cd/abstention-map {:dirs [dir] :max-files 100})]
        (is (false? (:density/partial? out)))
        (is (nil? (:density/coverage out)))))
    (testing "max-files stops the scan, marks it partial and names what is left"
      (let [out (cd/abstention-map {:dirs [dir] :max-files 3})
            cov (:density/coverage out)]
        (is (true? (:density/partial? out)))
        (is (= {:files-total 6 :files-scanned 3 :stopped-by :max-files}
               (select-keys cov [:files-total :files-scanned :stopped-by])))
        (is (= [(str dir "/sub1/n3.clj") (str dir "/sub2")]
               (:remaining-paths cov))
            "the fewest paths naming exactly the files not scanned")
        (is (= 6 (:density/queue-size out)) "only scanned files are ranked")
        (testing "re-running over remaining-paths covers exactly the rest"
          (let [rest-out (cd/abstention-map {:dirs (:remaining-paths cov)})]
            (is (false? (:density/partial? rest-out)))
            (is (= 18 (+ (:density/forms (:density/summary out))
                         (:density/forms (:density/summary rest-out)))))))))
    (testing "an elapsed budget stops the scan the same way (injected clock)"
      (let [t   (atom 0)
            out (cd/abstention-map {:dirs [dir] :budget-ms 25
                                    :now-fn #(swap! t + 10)})]
        (is (true? (:density/partial? out)))
        (is (= :budget-ms (get-in out [:density/coverage :stopped-by])))
        (is (= 2 (get-in out [:density/coverage :files-scanned])))))))

(deftest an-unreadable-path-degrades-to-empty-not-to-a-throw
  (is (= [] (cd/clj-files "/nonexistent/path/xyz")))
  (is (= [] (cd/scan-file "/nonexistent/path/xyz.clj" (constantly 0)))))
