;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-carto.cartography.handlers.test-ops-test
  "Regressions for the carto `run-tests` verb.

   RUN-TESTS-HARDEN (4e27df39): the runner must count via its own report
   binding, immune to a stray global (defmethod clojure.test/report ...) that
   would otherwise swallow failures.

   CARTO-TEST-RELOAD (2faf86cd): a hot run must not report green for source
   that has changed under it. Changed source deps are reloaded dependencies
   first; the ones that cannot be reloaded without orphaning live instances are
   named in :loader-stale, and that forces :passed? false."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing] :as t]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.test-ops :as test-ops]))

(deftest counting-report-tallies-independently
  (testing "counting-report counts pass/fail/error and collects failure detail"
    (let [counters (atom {:test 0 :pass 0 :fail 0 :error 0})
          failures (atom [])
          report   (#'test-ops/counting-report counters failures)]
      (report {:type :begin-test-var})
      (report {:type :pass})
      (report {:type :fail :file "x.clj" :line 1 :expected '(= 1 2) :actual '(not (= 1 2))})
      (report {:type :error :file "y.clj" :line 2 :actual "boom"})
      (report {:type :summary})            ; non-counting event, ignored
      (is (= {:test 1 :pass 1 :fail 1 :error 1} @counters))
      (is (= 2 (count @failures))))))

(deftest run-one-immune-to-global-report-override
  (let [saved (get-method t/report :fail)
        res   (try
                (defmethod t/report :fail [_] nil)   ; contaminate: swallow failures
                (#'test-ops/run-one 'hive-carto.cartography.handlers.fixtures.seeded-failing)
                (finally
                  (remove-method t/report :fail)
                  (when saved (.addMethod ^clojure.lang.MultiFn t/report :fail saved))))]
    (testing "run-one reports the real failure despite a global report :fail that swallows it"
      (is (= false (:passed? res)))
      (is (= 1 (get-in res [:summary :fail])))
      (is (= 1 (get-in res [:summary :pass])))
      (is (= 1 (count (:failures res)))))))

(defn- private-var
  "The var behind a test-ops private seam, or a loud failure if it moved."
  [sym]
  (or (ns-resolve 'hive-carto.cartography.handlers.test-ops sym)
      (throw (ex-info "missing test-ops private seam" {:symbol sym}))))

(defn- json-body [response]
  (json/read-str (:text response) :key-fn keyword))

(deftest ns-form-deps-expand-every-libspec-shape
  (let [ns-decl-deps (private-var 'ns-decl-deps)]
    (testing "prefix lists, vectors, bare symbols, reader conditionals and :use"
      (let [f (doto (java.io.File/createTempFile "carto-nsdeps" ".clj") .deleteOnExit)]
        (spit f (str "(ns probe.one\n"
                     "  (:require [a.b :as b]\n"
                     "            c.d\n"
                     "            (e.f [g :as g] h)\n"
                     "            #?(:clj [i.j :as j] :cljs [k.l :as l]))\n"
                     "  (:import java.io.File)\n"
                     "  (:use [m.n :only [o]]))\n"
                     "(defn x [] 1)\n"))
        (is (= '#{a.b c.d e.f.g e.f.h i.j m.n} (set (ns-decl-deps f)))
            "a prefix list names e.f.g and e.f.h, and :import is not a dependency")))
    (testing "a file with no readable ns form THROWS instead of reporting zero deps"
      (let [f (doto (java.io.File/createTempFile "carto-nsdeps" ".clj") .deleteOnExit)]
        (spit f "(defn no-ns-form [] 1)\n")
        (is (thrown? Exception (ns-decl-deps f))
            "zero deps would forge evidence that nothing under it can be stale")))))

(deftest freshness-gate-never-reads-an-unknown-baseline-as-fresh
  (let [source-stale? (private-var 'source-stale?)
        mtimes        (private-var 'source-mtimes)
        f             (doto (java.io.File/createTempFile "carto-freshness" ".clj") .deleteOnExit)
        p             (.getAbsolutePath f)
        future-ms     (+ (System/currentTimeMillis) 60000)]
    (try
      (is (.setLastModified f future-ms)
          "this pin needs a filesystem that honours setLastModified")

      (testing "an UNLOADED namespace is never stale: requiring it loads it fresh"
        (is (false? (source-stale? 'no.such.namespace.pinned f))))

      (testing "a loaded namespace whose file postdates this JVM is stale"
        (is (true? (source-stale? 'clojure.string f))))

      (testing "a loaded namespace whose file predates this JVM is fresh"
        (.setLastModified f 1000)
        (is (false? (source-stale? 'clojure.string f))))

      (testing "once this JVM has loaded the file, its own record is the baseline"
        (.setLastModified f future-ms)
        (swap! @mtimes assoc p future-ms)
        (is (false? (source-stale? 'clojure.string f)))
        (swap! @mtimes assoc p (dec future-ms))
        (is (true? (source-stale? 'clojure.string f))))

      (testing "no baseline at all reads as STALE, never as fresh"
        (swap! @mtimes dissoc p)
        (.setLastModified f 1000)
        (with-redefs-fn {(private-var 'jvm-start-ms) (delay nil)}
          (fn []
            (is (true? (source-stale? 'clojure.string f))
                "an unknown load time is not evidence that the image is current"))))
      (finally
        (swap! @mtimes dissoc p)
        (.delete f)))))

(deftest orphaning-reload-refuses-protocol-and-record-namespaces
  (let [orphaning-reload? (private-var 'orphaning-reload?)]
    (testing "a namespace owning a record class must never be auto-reloaded"
      (is (true? (orphaning-reload? 'hive-carto.cartography.handlers.test-ops-test))
          "PinnedRecord's class is live here; reloading its ns orphans instances"))
    (testing "a namespace interning a protocol must never be auto-reloaded"
      (is (true? (orphaning-reload? 'clojure.core.protocols))
          "reloading a defprotocol rebinds the protocol var and orphans live impls"))
    (testing "a plain function namespace is reloadable"
      (is (false? (orphaning-reload? 'clojure.string))))
    (testing "an unloaded namespace has nothing live to orphan"
      (is (false? (orphaning-reload? 'no.such.namespace.pinned))))))

(deftest a-loader-stale-run-never-reads-as-a-clean-green
  (let [run-one-fresh (private-var 'run-one-fresh)]
    (testing "every assertion passing is NOT a green when a dep was left stale"
      (with-redefs-fn
        {(private-var 'refresh-source-deps!)
         (constantly {:reloaded ["proj.pure"] :loader-stale ["proj.protocols"] :reload-errors {}})
         (private-var 'run-one)
         (constantly {:namespace "proj.thing-test"
                      :summary   {:test 1 :pass 1 :fail 0 :error 0}
                      :passed?   true})}
        (fn []
          (let [res (run-one-fresh 'proj.thing-test)]
            (is (false? (:passed? res))
                ":passed? must not survive a dep this runner refused to reload")
            (is (true? (:tests-passed? res))
                "the raw assertion tally is preserved under its own key")
            (is (= ["proj.protocols"] (:loader-stale res)))
            (is (= ["proj.pure"] (:reloaded res)))
            (is (re-find #"(?i)fresh\s+JVM" (str (:hint res)))
                "the hint must name a fresh JVM as the remedy")))))
    (testing "nothing stale leaves the verdict exactly as run-one gave it"
      (with-redefs-fn
        {(private-var 'refresh-source-deps!)
         (constantly {:reloaded [] :loader-stale [] :reload-errors {}})
         (private-var 'run-one)
         (constantly {:namespace "proj.thing-test" :passed? true})}
        (fn []
          (let [res (run-one-fresh 'proj.thing-test)]
            (is (true? (:passed? res)))
            (is (nil? (:loader-stale res)))
            (is (nil? (:hint res)))
            (is (nil? (:tests-passed? res)))))))))

(deftest dir-run-aggregates-loader-stale-and-refuses-the-green
  (testing "one stale dependency poisons the whole directory verdict"
    (with-redefs-fn
      {#'config/resolve-scope-or-pwd identity
       #'config/scope->project-dir   (constantly "/fixture/project")
       #'test-ops/inject-test-deps!  (constantly {:added [] :present [] :failed {}})
       #'test-ops/inject-test-paths! (constantly {:injected [] :already [] :loader "test"})
       (private-var 'test-nses-in-dir) (fn [_ _] ['fixture.a-test 'fixture.b-test])
       (private-var 'run-one-fresh)
       (fn [ns-sym]
         (cond-> {:namespace (str ns-sym)
                  :summary   {:test 1 :pass 1 :fail 0 :error 0}
                  :passed?   true}
           (= 'fixture.b-test ns-sym)
           (assoc :passed?       false
                  :tests-passed? true
                  :loader-stale  ["fixture.records"]
                  :hint          "stale")))}
      (fn []
        (let [res (json-body (test-ops/handle-run-tests {:scope "/fixture/project"
                                                         :dir   "test"}))]
          (is (= ["fixture.records"] (:loader-stale res))
              "the directory verdict must republish what was left stale")
          (is (false? (:passed? res))
              "a directory run with a stale dependency is not a green run")
          (is (true? (:tests-passed? res))
              "the assertion tally survives under its own key")
          (is (string? (:hint res))))))))

(deftest paths-are-injected-before-the-run-not-after-it
  (testing "the freshness walk resolves source files off the classpath"
    (let [events (atom [])]
      (with-redefs-fn
        {#'config/resolve-scope-or-pwd identity
         #'config/scope->project-dir   (constantly "/fixture/project")
         #'test-ops/inject-test-deps!  (fn [_] (swap! events conj :deps)
                                         {:added [] :present [] :failed {}})
         #'test-ops/inject-test-paths! (fn [_] (swap! events conj :paths)
                                         {:injected [] :already [] :loader "test"})
         (private-var 'run-one-fresh)  (fn [ns-sym]
                                         (swap! events conj :run)
                                         {:namespace (str ns-sym)
                                          :summary   {:test 1 :pass 1 :fail 0 :error 0}
                                          :passed?   true})}
        (fn []
          (test-ops/handle-run-tests {:namespace "fixture.focused-test"
                                      :scope     "/fixture/project"})
          (is (= [:paths :deps :run] @events)
              "injecting after the run would make the freshness walk see nothing"))))))

(deftest macro-bearing-sees-what-a-reload-would-leave-behind
  (let [macro-bearing? (private-var 'macro-bearing?)]
    (testing "a namespace interning macros has callers carrying inlined expansions"
      (is (true? (macro-bearing? 'clojure.core))))
    (testing "a function-only namespace has none"
      (is (false? (macro-bearing? 'clojure.string))))
    (testing "an unloaded namespace has no caller that could hold an old expansion"
      (is (false? (macro-bearing? 'no.such.namespace.pinned))))))

(deftest a-reloaded-macro-namespace-drags-its-dependents-or-reports-them
  (let [refresh! (private-var 'refresh-source-deps!)
        mtimes   (private-var 'source-mtimes)
        f        (doto (java.io.File/createTempFile "carto-macroprop" ".clj") .deleteOnExit)
        plan     {:order      ['pin.macros 'pin.user]
                  :files      {'pin.macros f 'pin.user f}
                  :deps       {'pin.macros [] 'pin.user ['pin.macros]}
                  :unreadable #{}}]
    (try
      (testing "an UNCHANGED dependent of a reloaded macro ns is reloaded too"
        (let [calls (atom [])]
          (with-redefs-fn
            {(private-var 'source-dep-plan)   (constantly plan)
             (private-var 'source-stale?)     (fn [n _] (= 'pin.macros n))
             (private-var 'orphaning-reload?) (constantly false)
             (private-var 'macro-bearing?)    (fn [n] (= 'pin.macros n))
             (private-var 'reload-ns!)        (fn [n] (swap! calls conj n) nil)}
            (fn []
              (let [res (refresh! 'pin.thing-test)]
                (is (= ['pin.macros 'pin.user] @calls)
                    "dependencies first, and the dependent still holds the old expansion")
                (is (= ["pin.macros" "pin.user"] (:reloaded res)))
                (is (empty? (:loader-stale res))))))))

      (testing "a dependent that cannot be reloaded is REPORTED, never dropped"
        (let [calls (atom [])]
          (with-redefs-fn
            {(private-var 'source-dep-plan)   (constantly plan)
             (private-var 'source-stale?)     (fn [n _] (= 'pin.macros n))
             (private-var 'orphaning-reload?) (fn [n] (= 'pin.user n))
             (private-var 'macro-bearing?)    (fn [n] (= 'pin.macros n))
             (private-var 'reload-ns!)        (fn [n] (swap! calls conj n) nil)}
            (fn []
              (let [res (refresh! 'pin.thing-test)]
                (is (= ['pin.macros] @calls)
                    "a protocol/record bearer is never auto-reloaded")
                (is (= ["pin.user"] (:loader-stale res))
                    "and it surfaces as loader-stale instead of being silently skipped"))))))

      (testing "a reload that THREW does not drag dependents: the image kept the old copy"
        (let [calls (atom [])]
          (with-redefs-fn
            {(private-var 'source-dep-plan)   (constantly plan)
             (private-var 'source-stale?)     (fn [n _] (= 'pin.macros n))
             (private-var 'orphaning-reload?) (constantly false)
             (private-var 'macro-bearing?)    (fn [n] (= 'pin.macros n))
             (private-var 'reload-ns!)        (fn [n] (swap! calls conj n)
                                                (throw (ex-info "boom" {})))}
            (fn []
              (let [res (refresh! 'pin.thing-test)]
                (is (= ['pin.macros] @calls))
                (is (= ["pin.macros"] (:loader-stale res))
                    "the namespace that would not reload is the stale one")
                (is (contains? (:reload-errors res) "pin.macros")))))))
      (finally
        (swap! @mtimes dissoc (.getAbsolutePath f))
        (.delete f)))))

(defrecord PinnedRecord [x])
