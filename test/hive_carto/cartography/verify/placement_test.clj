(ns hive-carto.cartography.verify.placement-test
  "[PERF-SPLIT] 20260807163914-5285d8be: the verify ladder's heavy rungs run
   behind the ICompileVerifier port either here or in a worker JVM, and the
   ladder dispatches on static identity, never on a classpath probe.

   Remote adapters take their evaluator as an argument; these tests inject a
   recording fake. No var is redefined."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.verify.placement :as placement]
            [hive-carto.cartography.verify.port :as port]
            [hive-carto.cartography.verify.rungs :as rungs]
            [hive-carto.runtime.ports :as ports]))

(defn- temp-project []
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                      "carto-placement" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (spit (io/file dir "deps.edn") "{:paths [\"src\"] :aliases {:typed {}}}")
    (io/make-parents (io/file dir "src/demo/core.clj"))
    (spit (io/file dir "src/demo/core.clj") "(ns demo.core)\n(defn f [x] x)\n")
    (.getAbsolutePath dir)))

(defn- recorder
  "A fake eval! answering `answer`, recording every call into `calls`."
  [calls answer]
  (fn [dir form opts]
    (swap! calls conj {:dir dir :form form :opts opts})
    (if (fn? answer) (answer form) answer)))

(defrecord ProbeCountingVerifier [probes]
  port/IVerifierIdentity
  (identity-info [_] {:rung 3 :key :typed :label "probe" :requires #{}})
  port/ICompileVerifier
  (report [_] (swap! probes inc) {:rung 3 :key :typed :label "probe" :available true :requires #{}})
  (verify [_ t] {:rung 3 :key :typed :status :ok :target t :details {}}))

(deftest the-ladder-never-probes-availability-to-dispatch
  (let [probes (atom 0)
        v      (->ProbeCountingVerifier probes)]
    (rungs/run-ladder {:ns 'x} {:verifiers [v] :rungs #{:typed}
                                :verifier-config {:typed {:a 1}}})
    (rungs/run-ladder {:ns 'x} {:verifiers [v] :rungs #{:malli}})
    (is (zero? @probes) "report (the probe) is never called by dispatch")
    (testing "every default rung declares a static identity equal to its report's"
      (doseq [d rungs/default-verifiers]
        (is (satisfies? port/IVerifierIdentity d))
        (is (= (port/identity-info d) (dissoc (port/report d) :available)))))))

(deftest out-of-process-ladder-keeps-the-key-set
  (let [calls (atom [])
        vs    (placement/verifiers-for :out-of-process {:eval! (recorder calls {:value nil})
                                                        :carto-dir "/nowhere"})]
    (is (= [:structural :malli :typed :generative :proof]
           (mapv (comp :key port/info-of) vs)))
    (is (= (mapv (comp :rung port/info-of) rungs/default-verifiers)
           (mapv (comp :rung port/info-of) vs)))
    (is (empty? @calls) "constructing the ladder evaluates nothing")))

(deftest the-remote-typed-rung-runs-in-a-worker-under-the-typed-alias
  (let [project (temp-project)
        calls   (atom [])
        v       (placement/->RemoteTypedVerifier {:ann-nses '[a.anns]}
                                                 (recorder calls {:value {:errors 0}}))
        rep     (port/verify v {:ns 'demo.core :file (str project "/src/demo/core.clj")})]
    (is (= :ok (:status rep)))
    (is (= :worker-jvm (get-in rep [:details :ran-in])))
    (is (= 1 (count @calls)))
    (is (some #{:typed} (get-in (first @calls) [:opts :aliases]))
        "the project declares :typed, so the worker runs under it")
    (is (some #{'a.anns} (flatten (seq (:form (first @calls)))))
        "verifier-config reaches the worker form")))

(deftest a-bare-ns-target-finds-its-file-on-the-classpath
  (is (re-find #"verify/placement\.clj$"
               (:file (placement/with-source-file {:ns 'hive-carto.cartography.verify.placement}))))
  (is (= {:ns 'no.such.ns} (placement/with-source-file {:ns 'no.such.ns})))
  (is (= {:file "x"} (placement/with-source-file {:file "x"}))))

(deftest the-remote-kondo-rung-lints-in-a-worker
  (let [project (temp-project)
        file    (str project "/src/demo/core.clj")
        calls   (atom [])]
    (testing "a clean lint discharges, errors refute"
      (is (= :ok (:status (port/verify (placement/->RemoteKondoVerifier
                                        {} (recorder calls {:value {:errors 0 :warnings 1 :findings 1}}))
                                       {:file file}))))
      (is (= :fail (:status (port/verify (placement/->RemoteKondoVerifier
                                          {} (recorder calls {:value {:errors 2 :warnings 0 :findings 2}}))
                                         {:file file})))))
    (testing "the worker gets clj-kondo through -Sdeps, not this classpath"
      (is (= placement/kondo-coord
             (select-keys (get-in (first @calls) [:opts :sdeps :deps]) (keys placement/kondo-coord)))))
    (testing "a broken worker abstains, never passes"
      (is (= :skip (:status (port/verify (placement/->RemoteKondoVerifier {} (recorder calls {:error "boom"}))
                                         {:file file})))))
    (testing "no paths skips without starting anything"
      (reset! calls [])
      (is (= :skip (:status (port/verify (placement/->RemoteKondoVerifier {} (recorder calls {})) {}))))
      (is (empty? @calls)))))

(deftest the-remote-prover-kernel-checks-in-a-worker
  (let [calls (atom [])
        prove (placement/remote-prover (recorder calls {:value {:status :ok :details {:law :x}}})
                                       (temp-project))]
    (is (= {:status :ok :details {:law :x :ran-in :worker-jvm}} (prove {:law :x :file "f"})))
    (is (= [:ansatz] (get-in (first @calls) [:opts :aliases])))
    (testing "only the obligation crosses the wire"
      (is (= '(quote {:law :x}) (last (last (:form (first @calls))))))))
  (is (= :skip (:status ((placement/remote-prover (recorder (atom []) {}) nil) {}))))
  (is (= :fail (:status ((placement/remote-prover (recorder (atom []) {:error "x"}) "/p") {})))))

(deftest install-swaps-placements-under-the-same-keys
  (try
    (placement/install! :out-of-process {:eval! (recorder (atom []) {}) :carto-dir "/x"})
    (is (= :out-of-process (placement/current)))
    (is (instance? hive_carto.cartography.verify.placement.RemoteTypedVerifier
                   (some #(when (= :typed (:key (port/info-of %))) %) (rungs/verifiers))))
    (placement/install! :in-process)
    (is (instance? hive_carto.cartography.verify.rungs.TypedClojureVerifier
                   (some #(when (= :typed (:key (port/info-of %))) %) (rungs/verifiers))))
    (is (thrown? clojure.lang.ExceptionInfo (placement/install! :elsewhere)))
    (finally (placement/install! :in-process))))

(deftest the-host-chooses-through-ports-never-by-name
  (ports/with-ports {}
    (is (= :in-process (placement/host-placement))))
  (ports/with-ports {:host/shared-jvm? (constantly true)}
    (is (= :out-of-process (placement/host-placement))))
  (ports/with-ports {:host/shared-jvm? (constantly true) :verify/placement (constantly :in-process)}
    (is (= :in-process (placement/host-placement)) "an explicit port wins"))
  (ports/with-ports {:verify/placement (constantly "bogus")}
    (is (= :in-process (placement/host-placement)) "an unknown answer falls back")))
