(ns hive-carto.cartography.staleness.watch-test
  "The staleness projection, held to the one thing it must never do: invent a
   `:stale? false`.

   Every collaborator is injected, so no test here needs a running file
   watcher, a real scan, or `with-redefs`. Events go through the REAL
   `hive.events` bus rather than a hand-called observer, because the seam
   under test is the observer registration, not the function behind it."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-carto.cartography.staleness :as st]
            [hive-carto.cartography.staleness.watch :as w]
            [hive.events :as ev]))

(def ^:private root
  "The checkout under test: the suite runs from the project root, which is the
   directory the scope `hive-carto` resolves to from this JVM."
  (.getCanonicalPath (java.io.File. (System/getProperty "user.dir"))))

(defn- times
  "A scan-times stub: started/finished as offsets from `t0`."
  [t0 started finished]
  (fn [_] {:started-at (+ t0 started) :finished-at (+ t0 finished)}))

(defn- since-start
  "A scan-times stub: started/finished as offsets from the moment the observer
   last (re)started, read from the projection on every call."
  [started finished]
  (fn [_]
    (let [t0 (:observing-since (w/snapshot))]
      {:started-at (+ t0 started) :finished-at (+ t0 finished)})))

(defn- observing-since
  "The projection's observing-since stamp."
  []
  (:observing-since (w/snapshot)))

(defn- probe-over
  "A probe whose coverage answer is fixed, so the test states coverage rather
   than depending on which dirs a watcher happens to be on."
  [scan-times covered?]
  (w/->WatchedStalenessProbe w/snapshot scan-times (constantly covered?)))

(defn- changed!
  [file at]
  (ev/dispatch-sync [:file/changed {:file file :type :modify :timestamp at}]))

(use-fixtures :each (fn [f] (try (f) (finally (w/stop!) (w/reset-projection!)))))

;; =============================================================================
;; The completeness proof: every hole answers UNKNOWN, never "fresh"
;; =============================================================================

(deftest an-unobserved-projection-answers-unknown
  (w/reset-projection!)
  (is (nil? (st/-report (probe-over (times 0 10 20) true) "hive-carto"))
      "with no observer registered there is no evidence of freshness, and
       nil (defer) is the only honest answer"))

(deftest an-uncovered-scope-answers-unknown
  (let [t0 (System/currentTimeMillis)]
    (w/start! (times t0 10 20))
    (is (nil? (st/-report (probe-over (times t0 10 20) false) "hive-carto"))
        "the watcher does not cover this scope, so its dirty set says nothing
         about it -- this is the check whose removal would report every
         unwatched scope on the machine as permanently clean")))

(deftest observing-that-began-after-the-scan-started-answers-unknown
  (let [t0 (System/currentTimeMillis)]
    (w/start! (times t0 -1000 -900))
    (is (nil? (st/-report (probe-over (times t0 -1000 -900) true) "hive-carto"))
        "a scan that started before the observer did leaves a window nobody
         watched, so the projection cannot prove it caught everything")))

;; =============================================================================
;; What it reports once it CAN prove itself
;; =============================================================================

(deftest a-complete-projection-with-no-events-is-fresh
  (let [st-fn (since-start 10 20)]
    (w/start! st-fn)
    (let [t0 (observing-since)
          r (st/-report (probe-over st-fn true) "hive-carto")]
      (is (false? (:stale? r)))
      (is (zero? (:files-changed r)))
      (is (= (+ t0 20) (:last-scan r)) "last-scan is the scan's finish, not now"))))

(deftest an-observed-change-makes-the-scope-stale
  (let [st-fn (since-start 10 20)]
    (w/start! st-fn)
    (changed! (str root "/src/hive_carto/cartography/query.clj") (+ (observing-since) 50))
    (let [r (st/-report (probe-over st-fn true) "hive-carto")]
      (is (true? (:stale? r)))
      (is (= 1 (:files-changed r)))
      (is (= 1 (count (:stale-files r)))))))

(deftest a-change-outside-the-scope-does-not-dirty-it
  (let [st-fn (since-start 10 20)]
    (w/start! st-fn)
    (changed! "/home/charlie/PP/hive/hive-dsl/src/hive_dsl/result.clj" (+ (observing-since) 50))
    (is (false? (:stale? (st/-report (probe-over st-fn true) "hive-carto")))
        "the dirty set is global; the scope filter is what makes it per-scope")))

;; =============================================================================
;; Coverage: the predicate that decides whether the projection may speak
;; =============================================================================

(deftest coverage-requires-every-tracked-file-to-be-watched
  (let [dirs ["/repo/src"]]
    (testing "all tracked files under the watched dir"
      (is (true? (w/paths-covered? dirs ["/repo/src/a.clj" "/repo/src/b/c.clj"]))))

    (testing "ONE tracked file outside it is enough to lose coverage"
      ;; The regression, measured 2026-09-06: the watcher covered hive-carto/src
      ;; while 801 of 1282 tracked files sat under test/, and the projection
      ;; reported the scope clean while the hashing probe reported it stale.
      (is (false? (w/paths-covered? dirs ["/repo/src/a.clj" "/repo/test/b_test.clj"]))
          "containing a watched dir is not the same as being covered by one")
      (is (false? (w/paths-covered? dirs ["/repo/.clj-kondo/imports/x/config.edn"]))))

    (testing "nothing proven is not the same as nothing to prove"
      (is (false? (w/paths-covered? dirs [])) "no tracked files proves nothing")
      (is (false? (w/paths-covered? [] ["/repo/src/a.clj"])) "no watcher is no evidence"))))

(deftest an-uncovered-scope-is-not-reported-fresh-even-when-the-dirty-set-is-empty
  (let [t0 (System/currentTimeMillis)
        st-fn (times t0 10 20)]
    (w/start! {:scan-times-fn st-fn
               :tracked-paths-fn (constantly ["/repo/test/outside.clj"])})
    (ev/dispatch-sync [:carto/scan-finished {:project-id "hive-carto" :root root}])
    (is (false? (w/cached-covered? "hive-carto"))
        "the scan recorded a NEGATIVE coverage verdict")
    (is (nil? (st/-report (w/watched-probe) "hive-carto"))
        "and an empty dirty set must not be dressed up as freshness")))

(deftest coverage-is-decided-at-scan-time-and-cached
  (let [t0 (System/currentTimeMillis)
        calls (atom 0)]
    (w/start! {:scan-times-fn (times t0 10 20)
               :tracked-paths-fn (fn [_] (swap! calls inc) [(str root "/src/a.clj")])})
    (is (nil? (w/cached-covered? "hive-carto")) "no verdict before any scan is observed")
    (ev/dispatch-sync [:carto/scan-finished {:project-id "hive-carto" :root root}])
    (is (some? (w/cached-covered? "hive-carto")))
    (is (= 1 @calls)
        "the tracked set is read ONCE per scan, never per query: that read is
         the dominant cost of the probe this projection replaces")
    (dotimes [_ 5] (st/-report (w/watched-probe) "hive-carto"))
    (is (= 1 @calls) "five queries later, still once")))

(deftest a-restart-drops-cached-coverage
  (let [t0 (System/currentTimeMillis)
        deps {:scan-times-fn (times t0 10 20)
              :tracked-paths-fn (constantly [(str root "/src/a.clj")])}]
    (w/start! deps)
    (ev/dispatch-sync [:carto/scan-finished {:project-id "hive-carto" :root root}])
    (is (some? (w/cached-covered? "hive-carto")))
    (w/start! deps)
    (is (nil? (w/cached-covered? "hive-carto"))
        "a verdict recorded before a gap proves nothing about the gap")))

;; =============================================================================
;; Pruning: the mid-scan race is the whole reason it keys on :started-at
;; =============================================================================

(deftest a-scan-prunes-what-it-covered-and-keeps-what-it-may-have-missed
  (let [st-fn (since-start 100 200)]
    (w/start! st-fn)
    (let [t0 (observing-since)]
      (changed! (str root "/src/hive_carto/cartography/query.clj") (+ t0 50))
      (changed! (str root "/src/hive_carto/cartography/scan.clj") (+ t0 150)))
    (is (= 2 (:files-changed (st/-report (probe-over st-fn true) "hive-carto"))))
    (ev/dispatch-sync [:carto/scan-finished {:project-id "hive-carto" :root root}])
    (let [r (st/-report (probe-over st-fn true) "hive-carto")]
      (is (= 1 (:files-changed r))
          "the pre-scan change is reconciled and dropped")
      (is (some->> (:stale-files r) first :file (re-find #"scan\.clj$"))
          "the change made WHILE the scan ran survives: that scan may never
           have read it, and a wasted rescan beats a wrong `fresh`"))))

;; =============================================================================
;; Restart is a gap
;; =============================================================================

(deftest restarting-the-observer-discards-the-previous-window
  (let [st-fn (since-start 10 20)]
    (w/start! st-fn)
    (changed! (str root "/src/hive_carto/cartography/query.clj") (+ (observing-since) 50))
    (is (true? (:stale? (st/-report (probe-over st-fn true) "hive-carto"))))
    (w/start! st-fn)
    (let [r (st/-report (probe-over st-fn true) "hive-carto")]
      (is (some? r) "the restarted observer can prove itself for a scan that began after it")
      (is (= 0 (:files-changed r))
          "a restart cannot inherit the old dirty set: whatever happened while
           the observer was down was not seen, so the window starts empty"))))

;; =============================================================================
;; The fallback: identical answers wherever the projection cannot speak
;; =============================================================================

(defrecord StubProbe [answer]
  st/StalenessProbe
  (-report [_ _scope] answer))

(deftest the-fallback-defers-to-the-next-probe-on-unknown
  (let [fallback (w/->FallbackStalenessProbe
                  [(->StubProbe nil) (->StubProbe {:stale? true :files-changed 7})])]
    (is (= 7 (:files-changed (st/-report fallback "anything")))
        "a probe that cannot answer must not shadow one that can")))

(deftest the-fallback-prefers-the-first-probe-that-answers
  (let [fallback (w/->FallbackStalenessProbe
                  [(->StubProbe {:stale? false :files-changed 0})
                   (->StubProbe {:stale? true :files-changed 99})])]
    (is (zero? (:files-changed (st/-report fallback "anything")))))

  (testing "a throwing probe is skipped rather than taking the answer down"
    (let [boom (reify st/StalenessProbe
                 (-report [_ _] (throw (ex-info "probe on fire" {}))))
          fallback (w/->FallbackStalenessProbe [boom (->StubProbe {:stale? false})])]
      (is (false? (:stale? (st/-report fallback "anything")))))))

;; =============================================================================
;; Watch roots (CARTO-STALENESS-WATCH-ROOTS): carto registers the roots it
;; tracks -- test/, resources/, .clj-kondo/, deps.edn -- as EMIT-ONLY watch
;; paths, and coverage becomes reachable.
;; =============================================================================

(defn- fixture-scope!
  "A temp scope with src/, test/, .clj-kondo/ and a root-level deps.edn.
   Returns [root tracked-paths]."
  []
  (let [root (.getCanonicalPath
              (.toFile (java.nio.file.Files/createTempDirectory
                        "carto-watch-roots" (into-array java.nio.file.attribute.FileAttribute []))))
        files ["src/a/core.clj" "test/a/core_test.clj" ".clj-kondo/config.edn" "deps.edn"]]
    (doseq [f files]
      (let [file (java.io.File. root ^String f)]
        (.mkdirs (.getParentFile file))
        (spit file "{}")))
    [root (mapv #(str root "/" %) files)]))

(defn- delete-tree! [root]
  (doseq [f (reverse (file-seq (java.io.File. ^String root)))] (.delete ^java.io.File f)))

(deftest tracked-roots-are-top-level-dirs-and-root-files
  (let [[root paths] (fixture-scope!)]
    (try
      (is (= [(str root "/.clj-kondo") (str root "/deps.edn") (str root "/src") (str root "/test")]
             (vec (w/tracked-roots root paths)))
          "a nested file contributes its top-level dir; a root file contributes itself, never the root")
      (is (empty? (w/tracked-roots root ["/elsewhere/x.clj"]))
          "a tracked path outside the root contributes nothing")
      (finally (delete-tree! root)))))

(deftest a-scope-tracking-test-and-deps-edn-is-covered-by-its-tracked-roots
  (let [[root paths] (fixture-scope!)]
    (try
      (is (true? (w/paths-covered? (vec (w/tracked-roots root paths)) paths))
          "watching the tracked roots covers every tracked file, deps.edn included")
      (is (false? (w/paths-covered? [(str root "/src")] paths))
          "the reload-only set (src) does not: the bug this card is about")
      (is (false? (w/paths-covered? [(str root "/deps.edn")] [(str root "/deps.edn.bak")]))
          "a watched FILE covers itself, not a sibling sharing its prefix")
      (finally (delete-tree! root)))))

(deftest a-scan-registers-the-roots-and-the-NEXT-scan-may-speak
  (let [[root paths] (fixture-scope!)
        watched  (atom [(str root "/src")])         ; the reload dirs only
        started  (atom (System/currentTimeMillis))
        st-fn    (fn [_] {:started-at @started :finished-at (inc @started)})
        scan!    #(ev/dispatch-sync [:carto/scan-finished {:project-id "fixture" :root root}])]
    (try
      (w/start! {:scan-times-fn    st-fn
                 :tracked-paths-fn (constantly paths)
                 :watched-dirs-fn  #(deref watched)
                 :watch-roots-fn   (fn [roots] (swap! watched into roots))})
      ;; the scan started BEFORE anything was registered with the watcher
      (swap! started - 50)
      (scan!)
      (is (false? (w/cached-covered? st-fn "fixture"))
          "first scan: src-only watcher does not cover test/ or deps.edn")
      (is (= (set (w/tracked-roots root paths)) (set (rest @watched)))
          "and the scan asked the watcher to emit for exactly the tracked roots")
      (scan!)
      (is (false? (w/cached-covered? st-fn "fixture"))
          "a scan that STARTED before the roots were registered still defers")
      (Thread/sleep 2)
      (reset! started (System/currentTimeMillis))
      (is (true? (w/cached-covered? st-fn "fixture"))
          "a scan started after registration is covered: the projection may speak")
      (finally (delete-tree! root)))))
