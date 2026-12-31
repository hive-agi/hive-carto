(ns hive-carto.cartography.verify.typed-coverage-test
  "Regression pins for Typed Clojure over macro-heavy defadt code.

   Every test is conditional on the checker being present (-M:test:typed).
   Without it each one SKIPS by name through carto-isolation/skip-note!, so the
   degradation is printed and countable — CI reads ^SKIP lines. The previous
   `(when (checker-available?) ...)` guard emitted nothing at all, which is
   indistinguishable from coverage."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.test-support.carto-isolation :as iso]
            [hive-carto.cartography.verify.port :as port]
            [hive-carto.cartography.verify.rungs :as rungs]
            [hive-carto.cartography.verify.typed :as vtyped]))

(defn- checker-available?
  "Delegates to the canonical probe rather than asking the verifier. Asking the
   verifier is what made every deftest here skip while the checker was loaded:
   its probe named a namespace that does not exist, so the skip note blamed the
   classpath. `rung-availability-agrees-with-the-checker-probe` now pins the two
   together."
  []
  (vtyped/checker-available?))

(defn- when-checker
  "Run `f` when the Typed Clojure checker is on the classpath, else SKIP naming
   `t`. typed.clj.checker lives only in the :typed alias, so under CI's plain
   `-M:test` every deftest here degrades — and it must degrade VISIBLY, because
   a `when` guard with no else emits nothing at all and reads as coverage."
  [t f]
  (if (checker-available?)
    (f)
    (iso/skip-note! t "typed.clj.checker is not on this classpath (needs -M:test:typed)")))

(deftest rung-availability-agrees-with-the-checker-probe
  ;; Runs on EVERY classpath, with or without the checker — that is the point.
  ;; Both assertions below hold whether or not typed.clojure is present, so
  ;; neither can be satisfied by the rung quietly declaring itself unavailable.
  ;; Their absence is exactly why the :typed rung skipped indefinitely while
  ;; reporting "not on this classpath" with the checker loaded.
  (let [rep (port/report (rungs/->TypedClojureVerifier {}))]
    (testing "the rung declares the SAME symbol the probe resolves — two
              spellings of one capability is the defect, not a duplication"
      (is (= #{vtyped/checker-probe-sym} (:requires rep))))
    (testing "and the verifier's availability matches verify.typed's, so the two
              can never again answer differently in the same JVM"
      (is (= (vtyped/checker-available?) (:available rep))))))

(deftest defadt-untyped-catalogue-is-stable
  (when-checker "defadt-untyped-catalogue-is-stable"
    (fn []
      (let [rep (port/verify (rungs/->TypedClojureVerifier {})
                             {:ns 'hive-carto.cartography.typed-adt-stress})]
        (testing "bare defadt consumption FAILS typed — structured errors, no crash"
          (is (= :fail (:status rep)))
          (is (nil? (get-in rep [:details :error]))
              "a thrown checker would land in :error — these must be type-errors")
          (is (pos? (get-in rep [:details :errors]))))
        (testing "the unannotated-var gap CLASS is present"
          ;; Matches the class, not one var. This asserted
          ;; `hive-dsl.adt/type-variants` and went red once the expansion stopped
          ;; naming that var — measured 2026-08-29, the errors are
          ;; `hive-dsl.adt/register-type!` plus the two StressShape/StressMode
          ;; descriptor vars. The BEHAVIOUR being pinned is "calling an
          ;; unannotated hive-dsl.adt var from checked code errors"; which var
          ;; the macro happens to emit is incidental to that.
          (let [msgs (map :message (get-in rep [:details :type-errors]))]
            (is (some #(re-find #"Unannotated var hive-dsl\.adt/" %) msgs)
                "calling an unannotated hive-dsl.adt var from checked code errors")))

        (testing "and payload-access errors are MASKED here, never reached"
          ;; This ns previously asserted `could not be applied` was present.
          ;; Measured: it is not, and cannot be. The stress ns errors on
          ;; unannotated vars BEFORE the checker reaches payload access, so the
          ;; payload gap is unobservable from here. That masking is itself the
          ;; behaviour worth pinning — if it ever stops masking, the gap class
          ;; becomes reachable and this assertion says so.
          ;;
          ;; The payload gap IS observable in typed-adt-green, where it surfaces
          ;; as `contains?` applied to t/Nothing from adt-case's default branch
          ;; driving a local to bottom — pinned by
          ;; defadt-with-annotation-seam-type-checks, which is legitimately RED
          ;; until hive-dsl's adt-case expansion changes. See an earlier bug report.
          (let [msgs (map :message (get-in rep [:details :type-errors]))]
            (is (not-any? #(re-find #"could not be applied" %) msgs)
                "payload access is masked by unannotated-var errors in this ns")))))))

(deftest defadt-with-annotation-seam-type-checks
  (when-checker "defadt-with-annotation-seam-type-checks"
    (fn []
      (testing "t/ann on register-type! + per-variant HMap union → rung 3 :ok;
              adt-case refines the union per branch, rescue composes"
        (let [rep (port/verify (rungs/->TypedClojureVerifier {})
                               {:ns 'hive-carto.cartography.typed-adt-green})]
          (is (= :ok (:status rep)) (pr-str (:details rep))))))))

(deftest ann-nses-seam-lifts-production-code-to-rung-3
  (when-checker "ann-nses-seam-lifts-production-code-to-rung-3"
    (fn []
      (testing "production certificate-algebra calls type-check under the
              annotations-as-data seam — the first real rung-3 :ok on src code"
        (let [rep (port/verify (rungs/->TypedClojureVerifier
                                {:ann-nses '[hive-carto.cartography.typed-anns]})
                               {:ns 'hive-carto.cartography.certificate-typed-demo})]
          (is (= :ok (:status rep)) (pr-str (:details rep)))))
      (testing "an unresolvable ann-ns is swallowed, never crashes the rung"
        (let [rep (port/verify (rungs/->TypedClojureVerifier
                                {:ann-nses '[no.such.anns-ns]})
                               {:ns 'hive-carto.cartography.typed-adt-green})]
          (is (contains? #{:ok :fail} (:status rep))))))))

(deftest run-ladder-threads-verifier-config-to-typed-rung
  (when-checker "run-ladder-threads-verifier-config-to-typed-rung"
    (fn []
      (testing "run-ladder {:verifier-config {:typed {:ann-nses [...]}}} reaches
              the TypedClojureVerifier - without it the opted-in demo ns
              would :fail on unannotated certificate vars"
        (let [ladder (rungs/run-ladder
                      {:ns 'hive-carto.cartography.certificate-typed-demo}
                      {:rungs #{:typed}
                       :verifier-config
                       {:typed {:ann-nses '[hive-carto.cartography.typed-anns]}}})
              rep (first (:reports ladder))]
          (is (= :ok (:status rep)) (pr-str (:details rep)))
          (is (= 3 (:highest-ok ladder))))))))
