;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.formulas.cold-clock-e2e-test
  "Cold clock formula gate / refusal / identity proof (first slice).

   The dip-port formula scaffolds the canonical Clock port in a temp project
   owned by a FRESH child JVM (`cold-clock-child`), so nothing here shares a
   var, a registry or a nREPL with the test JVM, and port 7910 is never
   touched. The parent only reads the single `RESULT <edn>` line back.

   Proven now:
     - strict missing evidence stays :needs-review, the gate fails, and the
       cause is the named capability shortfall rather than a silent pass
     - apply refuses before mutation: the project tree is byte-for-byte as
       it was
     - the closed MCP param set refuses forged evidence before any effect
     - the delta's bytes are exactly the seven clock files, and re-planning
       over them as a converged project yields an empty patch with the
       identity certificate, deterministically
     - the shipped greenfield-only formula refuses (ns-collision) rather than
       pretend a rerun is empty

   NOT proven here (blocked on the trusted classpath resolver wiring and on
   lawful adapter LSP evidence, see the card): the permitted-tier leg with
   exact post-apply bytes."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(def ^:private child-ns "hive-carto.cartography.formulas.cold-clock-child")

(def ^:private expected-files
  ["src/acme/time/port.clj"
   "src/acme/time/schema.cljc"
   "src/acme/time/adapters/in_memory.clj"
   "src/acme/time/adapters/system.clj"
   "src/acme/time/core.clj"
   "src/acme/time/boundary.clj"
   "test/acme/time/core_test.clj"])

(def ^:private child-jvm-opts
  "Bounded footprint for the child JVM. It runs INSIDE the suite's memory
   budget: the staging gate's job container is capped at 4g (act-runner
   --memory=4g --memory-swap=4g) and when this namespace runs the parent
   already holds a -Xmx2g heap plus the whole suite's metaspace. With
   -Xmx768m and default G1/C2 the child alone peaked at 1208M RSS (measured
   2026-11-22), so parent + child + the `clojure -Spath` grandchild of the
   trusted resolver passed 4g and the runner killed the suite here (staging
   run 62017, exit 137). The child does one formula run over seven files: it
   needs neither a large heap nor C2. MaxMetaspaceSize and
   ExitOnOutOfMemoryError turn a runaway into a named child failure instead
   of a container kill."
  ["-Xmx384m" "-Xss1m"
   "-XX:+UseSerialGC"
   "-XX:TieredStopAtLevel=1"
   "-XX:ReservedCodeCacheSize=64m"
   "-XX:MaxMetaspaceSize=384m"
   "-XX:+ExitOnOutOfMemoryError"])

(defn- run-child!
  "Run the child in a fresh JVM on this JVM's classpath -> parsed RESULT map.
   Throws with the captured output when the child does not answer."
  []
  (let [java (str (io/file (System/getProperty "java.home") "bin" "java"))
        cmd (into [java "--add-modules=jdk.incubator.vector"]
                  (concat child-jvm-opts
                          ["-cp" (System/getProperty "java.class.path")
                           "clojure.main" "-m" child-ns]))
        proc (-> (ProcessBuilder. ^java.util.List cmd)
                 (.redirectErrorStream true)
                 (.start))
        output (slurp (.getInputStream proc))
        finished? (.waitFor proc 600 java.util.concurrent.TimeUnit/SECONDS)]
    (when-not finished?
      (.destroyForcibly proc))
    (let [line (->> (str/split-lines output)
                    (filter #(str/starts-with? % "RESULT "))
                    first)]
      (if (and finished? line (zero? (.exitValue proc)))
        (edn/read-string (subs line (count "RESULT ")))
        (throw (ex-info "cold clock child did not answer"
                        {:finished? finished?
                         :output output}))))))

(def ^:private result (delay (run-child!)))

(deftest ^:e2e strict-preview-without-evidence-stays-needs-review
  (let [{:keys [before preview]} @result]
    (is (= ["deps.edn"] before))
    (is (= :preview (:status preview)))
    (is (true? (:preview? preview)))
    (is (= :needs-review (:verdict preview)))
    (is (= :structural (:tier preview)))
    (is (false? (:gate-passed? preview)))
    (is (= :certificate/needs-review (:gate-error preview)))
    (testing "a classpath shortfall, when the trusted resolver reports one, is named, not swallowed"
      (is (contains? #{nil
                       :trusted-target-classpath-evidence-shortfall
                       :trusted-target-classpath-resolver-unavailable}
                     (:shortfall preview)))
      (is (= #{:test/conformance :test/relation :test/contract
               :test/property :test/mutation :test/golden
               :test/lsp :test/integration}
             (:missing-facets preview))))))

(deftest ^:e2e delta-scaffolds-exactly-the-clock-port-files
  (let [{:keys [preview]} @result]
    (is (= (repeat 7 :create-ns) (:op-kinds preview)))
    (is (= expected-files (:files preview)))
    (is (every? #(not (str/starts-with? % "/")) (:files preview)))
    (is (= ["acme.time.port" "acme.time.schema"
            "acme.time.adapters.in-memory" "acme.time.adapters.system"
            "acme.time.core" "acme.time.boundary" "acme.time.core-test"]
           (:nses preview)))))

(deftest ^:e2e forged-evidence-param-is-refused-before-effects
  (let [{:keys [forged]} @result]
    (is (= :error (:status forged)))
    (is (= :input (:stage forged)))
    (is (= :formula/unexpected-params (:error forged)))
    (is (= #{:facet-coverage} (:unexpected forged)))))

(deftest ^:e2e strict-apply-refuses-and-leaves-the-project-untouched
  (let [{:keys [apply]} @result]
    (is (= :refused (:status apply)))
    (is (= :certificate/needs-review (:error apply)))
    (is (false? (:gate-passed? apply)))
    (is (= ["deps.edn"] (:tree-after apply)))))

(deftest ^:e2e scaffolded-bytes-are-the-deltas-bytes
  (let [{:keys [scaffold]} @result]
    (is (= (sort expected-files) (:files scaffold)))
    (is (true? (:bytes-exact? scaffold)))
    (is (= (sort ["acme.time.port" "acme.time.schema"
                  "acme.time.adapters.in-memory" "acme.time.adapters.system"
                  "acme.time.core" "acme.time.boundary"
                  "acme.time.core-test"])
           (:disk-nses scaffold)))))

(deftest ^:e2e greenfield-rerun-over-the-scaffold-refuses
  (let [{:keys [green-rerun]} @result]
    (is (= :error (:status green-rerun)))
    (is (= :plan (:stage green-rerun)))
    (is (= :formula/ns-collision (:error green-rerun)))))

(deftest ^:e2e converged-rerun-is-an-empty-patch-with-identity-certificate
  (let [{:keys [rerun]} @result]
    (is (= :preview (:status rerun)))
    (is (nil? (:error rerun)))
    (is (= (repeat 7 :noop) (:op-kinds rerun)))
    (is (= (repeat 7 :ns-exists) (:noop-reasons rerun)))
    (is (true? (:identity? rerun)))
    (is (= :proven (:verdict rerun)))
    (is (= :proof (:tier rerun)))
    (is (true? (:gate-passed? rerun)))
    (is (true? (:deterministic? rerun)))
    (testing "the rerun mutates nothing"
      (is (= (into ["deps.edn"] (sort expected-files))
             (:tree-after rerun))))))
