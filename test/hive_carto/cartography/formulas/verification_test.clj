(ns hive-carto.cartography.formulas.verification-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.cartography.formulas.test-profile :as test-profile]
            [hive-carto.cartography.formulas.verification :as subject]
            [hive-carto.cartography.formulas.verification-process :as verification-process]
            [hive-carto.cartography.formulas.classpath :as cp]))

(def core-file "src/formula_verify_sample/core.clj")
(def test-file "test/formula_verify_sample/core_test.clj")

(def core-source
  "(ns formula-verify-sample.core)\n\n(defn answer [] 42)\n")

(def test-source
  (str "(ns formula-verify-sample.core-test\n"
       "  (:require [clojure.test :refer [deftest is]]\n"
       "            [formula-verify-sample.core :as core]))\n\n"
       "(deftest answer-test (is (= 42 (core/answer))))\n"))

(def delta
  {:mode :greenfield
   :ops [{:op :create-ns :slot :core :role :pipeline
          :ns "formula-verify-sample.core"
          :file core-file :source core-source :requires []}
         {:op :create-ns :slot :core-test :role :test
          :ns "formula-verify-sample.core-test"
          :file test-file :source test-source :requires []}]})

(def generated-patch
  (patch/concat-patch
   (patch/carto-patch :patch/create-file
                      {:file core-file :ns-form core-source})
   (patch/carto-patch :patch/create-file
                      {:file test-file :ns-form test-source})))

(def input
  {:delta delta :patch generated-patch})

(defn- temp-project!
  [sources]
  (let [root (java.nio.file.Files/createTempDirectory
              "formula-applied-"
              (make-array java.nio.file.attribute.FileAttribute 0))]
    (doseq [[relative source] sources]
      (let [file (io/file (str root) relative)]
        (.mkdirs (.getParentFile file))
        (spit file source)))
    {:root (str root)
     :files (mapv #(str (io/file (str root) %)) (keys sources))}))

(defn- delete-project!
  [root]
  (doseq [file (reverse (file-seq (io/file root)))]
    (io/delete-file file true)))

(defn- clojure-runtime-classpath
  []
  (->> (str/split (System/getProperty "java.class.path")
                  (re-pattern (java.util.regex.Pattern/quote
                               java.io.File/pathSeparator)))
       (filter #(re-find #"/org/clojure/(clojure|spec\.alpha|core\.specs\.alpha)/"
                         %))
       (str/join java.io.File/pathSeparator)))

(def ^:private host-sandbox
  "The production bubblewrap adapter, probed once for this JVM."
  (delay (verification-process/bubblewrap-process)))

(defn- host-sandbox?
  "True when this host's bubblewrap probe provides the OS sandbox capability."
  []
  (contains? (:provided (verification-process/process-capabilities @host-sandbox))
             verification-process/sandbox-capability))

(defn- shortfall-reports
  "Ladder reports recording the sandbox capability shortfall."
  [result]
  (filter #(= :formula/verification-capability-shortfall
              (get-in % [:details :error]))
          (mapcat :reports (get-in result [:ok :ladders]))))

(defn- assert-sandbox-degrade
  "The documented no-sandbox degrade: the call still answers ok, every rung that
   needs the child JVM reports :skip naming the :sandbox/os shortfall, and no
   load or test outcome is claimed."
  [result]
  (is (r/ok? result) (pr-str result))
  (let [skipped (shortfall-reports result)]
    (is (seq skipped) (pr-str (get-in result [:ok :ladders])))
    (is (every? #(= :skip (:status %)) skipped))
    (is (every? #(= verification-process/sandbox-capability
                    (get-in % [:details :shortfall]))
                skipped)))
  (is (not-any? #(= :ok (:status %)) (get-in result [:ok :load-results])))
  (is (not= :ok (get-in result [:ok :tests :status]))))

(deftest an-absent-sandbox-degrades-instead-of-claiming-a-ladder
  (let [absent (verification-process/bubblewrap-process
                {:binary "/nonexistent/bwrap" :allow-custom-binary? true})]
    (assert-sandbox-degrade
     (subject/verify! input
                      {:timeout-ms 120000
                       :target-classpath (clojure-runtime-classpath)
                       :verification-process absent}))))

(deftest changed-anchors-use-one-canonical-vocabulary
  (let [qn-patch (patch/carto-patch
                  :patch/replace-form
                  {:qn "sample.core/f" :file "src/sample/core.clj"
                   :new-body "(defn f [] 1)"})
        symbol-patch (patch/carto-patch
                      :patch/replace-form
                      {:qn 'sample.core/f :file "src/sample/core.clj"
                       :new-body "(defn f [] 1)"})]
    (is (= #{"sample.core/f"} (subject/changed-anchors qn-patch)))
    (is (= #{"sample.core/f"} (subject/changed-anchors symbol-patch)))
    (is (= #{(str "file:" core-file) (str "file:" test-file)}
           (subject/changed-anchors generated-patch)))))

(deftest ports-load-before-value-objects
  (is (= {:port 0 :value-objects 1}
         (select-keys subject/role-rank [:port :value-objects]))))

(deftest materialization-plan-refuses-escape-and-non-greenfield
  (is (= :formula/materialize-mode
         (:error (subject/materialization-plan
                  {:delta (assoc delta :mode :brownfield)
                   :patch generated-patch}))))
  (is (= :formula/materialize-invalid
         (:error
          (subject/materialization-plan
           {:delta (assoc delta :ops
                          [(assoc (first (:ops delta)) :file "../escape.clj")])
            :patch generated-patch})))))

(deftest materialize-and-clean-own-only-an-isolated-root
  (let [materialized (subject/materialize! input)]
    (is (r/ok? materialized))
    (let [session (:ok materialized)
          root (:root session)]
      (is (.exists (io/file root)))
      (is (every? #(str/starts-with? (:path %) root) (:files session)))
      (is (= #{(str "file:" core-file) (str "file:" test-file)}
             (:changed-anchors session)))
      (is (r/ok? (subject/cleanup! session)))
      (is (not (.exists (io/file root)))))))

(deftest cleanup-refuses-a-session-without-the-owned-token
  (let [materialized (subject/materialize! input)
        session (:ok materialized)]
    (try
      (is (= :formula/cleanup-refused
             (:error (subject/cleanup! (assoc session :token "wrong")))))
      (is (.exists (io/file (:root session))))
      (finally
        (subject/cleanup! session)))))

(deftest cleanup-refuses-prefixed-roots-outside-the-temp-parent
  (let [deleted? (atom false)
        root "/work/hive-formula-verify-forged"
        session {:root root
                 :marker (str root "/" subject/marker-name)
                 :token "forged"}
        result (subject/cleanup!
                session
                {:read-file (fn [_] (pr-str {:token "forged"}))
                 :delete-tree! (fn [_] (reset! deleted? true))})]
    (is (= :formula/cleanup-refused (:error result)))
    (is (false? @deleted?))))

(def fake-ladders
  [{:target {:paths [core-file test-file]}
    :reports [{:rung 1 :key :structural :status :ok
               :target {:paths [core-file test-file]} :details {}}]
    :highest-ok 1 :all-ok true}])

(defn successful-worker
  [session _opts]
  (r/ok {:ladders fake-ladders
         :load-results (mapv #(select-keys (assoc % :status :ok)
                                          [:ns :path :status])
                             (:files session))
         :tests {:observed? true :status :ok
                 :test-nses ["formula-verify-sample.core-test"]
                 :summary {:test 1 :pass 1 :fail 0 :error 0}}}))

(deftest verify-projects-only-observed-test-evidence
  (let [root* (atom nil)
        worker (fn [session opts]
                 (reset! root* (:root session))
                 (successful-worker session opts))
        result (subject/verify! input {:worker-runner worker})]
    (is (r/ok? result))
    (let [coverage (get-in result [:ok :facet-coverage])]
      (is (= {:test/clojure-test :ok} (:statuses coverage)))
      (is (= #{(str "file:" test-file)}
             (get-in coverage [:covered-by :test/clojure-test])))
      (is (= #{(str "file:" core-file) (str "file:" test-file)}
             (:changed-qns coverage)))
      (is (zero? (:generative-cases coverage)))
      (is (not-any? #{:test/property :test/mutation :test/integration}
                    (keys (:statuses coverage)))))
    (is (not (.exists (io/file @root*))))))

(deftest strict-profile-remains-needs-review
  (let [result (subject/verify! input {:worker-runner successful-worker})
        profile {:required-facets #{:test/conformance :test/relation
                                    :test/contract :test/property
                                    :test/mutation :test/golden
                                    :test/lsp :test/integration}
                 :min-generative-cases 200}
        assessment (test-profile/assess
                    profile (get-in result [:ok :facet-coverage]))]
    (is (= :needs-review (:verdict assessment)))
    (is (:under-run? assessment))
    (is (empty? (:uncovered-by-facet assessment)))
    (is (= (:required-facets profile) (:missing-facets assessment)))))

(deftest observed-test-failure-is-refuting-evidence
  (let [worker (fn [session _]
                 (r/ok {:ladders []
                        :load-results []
                        :tests {:observed? true :status :fail
                                :test-nses (mapv :ns
                                                 (filter #(= :test (:role %))
                                                         (:files session)))
                                :summary {:test 1 :pass 0 :fail 1 :error 0}}}))
        result (subject/verify! input {:worker-runner worker})
        profile {:required-facets #{:test/contract}
                 :min-generative-cases 1}
        assessment (test-profile/assess
                    profile (get-in result [:ok :facet-coverage]))]
    (is (= {:test/clojure-test :fail}
           (get-in result [:ok :facet-coverage :statuses])))
    (is (= :refuted (:verdict assessment)))))

(deftest unresolved-target-classpath-is-explicit-evidence
  (let [result (subject/resolve-target-classpath! {})]
    (is (r/ok? result))
    (is (= :capability-shortfall (get-in result [:ok :source])))
    (is (= :trusted-target-classpath-evidence-shortfall
           (get-in result [:ok :shortfall])))
    (is (some #{:project-root-unresolved}
              (get-in result [:ok :evidence :shortfalls])))
    (is (= :needs-review (get-in result [:ok :gate :verdict])))
    (is (not (contains? (:ok result) :classpath)))))

(defn- stub-resolver
  "ITargetClasspathResolver port stub answering `answer` for every session."
  [answer]
  (reify cp/ITargetClasspathResolver
    (resolve-classpath [_ _session _opts] answer)))

(def ^:private resolved-evidence
  {:resolver {:id :tools-deps :version 1}
   :status :resolved
   :project-root "/work/acme"
   :aliases []
   :entries [{:raw "src" :path "/work/acme/src"
              :provenance :scoped-target-source}]
   :refused []
   :shortfalls []
   :classpath "/work/acme/src"})

(deftest trusted-resolver-supplies-the-default-classpath
  (let [result (subject/resolve-target-classpath!
                {:project-root "/work/acme"}
                {:classpath-resolver (stub-resolver (r/ok resolved-evidence))})]
    (is (r/ok? result))
    (is (= :trusted-resolver (get-in result [:ok :source])))
    (is (= "/work/acme/src" (get-in result [:ok :classpath])))
    (is (nil? (get-in result [:ok :shortfall])))))

(deftest trusted-resolver-shortfall-needs-review-in-preview-and-refuses-apply
  (let [evidence (assoc resolved-evidence
                        :status :shortfall
                        :entries []
                        :shortfalls [:no-admissible-entries]
                        :classpath "")
        resolver (stub-resolver (r/ok evidence))
        preview (subject/resolve-target-classpath!
                 {} {:classpath-resolver resolver})
        apply (subject/resolve-target-classpath!
               {:phase :post} {:classpath-resolver resolver})]
    (is (= :trusted-target-classpath-evidence-shortfall
           (get-in preview [:ok :shortfall])))
    (is (= :needs-review (get-in preview [:ok :gate :verdict])))
    (is (= :refused (get-in apply [:ok :gate :verdict])))
    (is (= [:no-admissible-entries]
           (get-in apply [:ok :evidence :shortfalls])))))

(deftest failing-trusted-resolver-is-a-named-shortfall
  (doseq [resolver [(stub-resolver (r/err :classpath/resolver-timeout
                                          {:timeout-ms 5}))
                    (reify cp/ITargetClasspathResolver
                      (resolve-classpath [_ _ _]
                        (throw (ex-info "boom" {}))))]]
    (let [result (subject/resolve-target-classpath!
                  {} {:classpath-resolver resolver})]
      (is (r/ok? result))
      (is (= :trusted-target-classpath-resolver-unavailable
             (get-in result [:ok :shortfall])))
      (is (keyword? (get-in result [:ok :resolver-error :error])))
      (is (= :needs-review (get-in result [:ok :gate :verdict])))
      (is (not (contains? (:ok result) :classpath))))))

(deftest nonzero-worker-exit-refuses-even-with-a-response
  (let [materialized (subject/materialize! input)
        session (:ok materialized)
        calls (atom 0)
        process
        (reify verification-process/IVerificationProcess
          (process-capabilities [_]
            {:provided #{:sandbox/os}
             :backend :test
             :probe {:status :ok}})
          (execution-view [_ context]
            (verification-process/identity-execution-view context))
          (run-verification! [_ request]
            (let [call (swap! calls inc)
                  response-name
                  (.getName (io/file (get-in request [:invocation :response])))
                  response
                  (if (= 1 call)
                    {:ok {:load-results []
                          :tests {:observed? true
                                  :status :ok
                                  :test-nses []
                                  :summary {:test 0
                                            :pass 0
                                            :fail 0
                                            :error 0}}}}
                    {:ok {:ladders []
                          :load-results []}})]
              (spit (io/file (:writable-output-root request)
                             response-name)
                    (pr-str response))
              (r/ok {:exit (if (= 2 call) 7 0)
                     :timed-out? false
                     :stdout ""
                     :stderr ""
                     :sandbox {:backend :test}}))))]
    (try
      (let [result
            (subject/run-worker!
             session
             {:target-classpath
              (System/getProperty "java.class.path")
              :verification-process process})]
        (is (= :formula/verification-worker-exit (:error result)))
        (is (= 7 (:exit result)))
        (is (= 2 @calls)))
      (finally
        (subject/cleanup! session)))))

(deftest direct-process-runner-bypasses-are-refused
  (let [materialized (subject/materialize! input)
        session (:ok materialized)
        called? (atom false)]
    (try
      (let [result
            (subject/run-worker!
             session
             {:target-classpath
              (System/getProperty "java.class.path")
              :target-process-runner
              (fn [_ _]
                (reset! called? true)
                {:exit 0 :timed-out? false})})]
        (is (= :formula/target-verification-failed (:error result)))
        (is (= #{:target-process-runner}
               (get-in result [:data :unsupported-options])))
        (is (false? @called?)))
      (finally
        (subject/cleanup! session)))))

(deftest alternate-process-adapter-controls-execution-view
  (let [observations (atom [])
        guest-root "/adapter/workspace"
        guest-output "/adapter/output"
        adapter
        (reify verification-process/IVerificationProcess
          (process-capabilities [_]
            {:provided #{:sandbox/os}
             :backend :alternate
             :probe {:status :ok}})
          (execution-view [_ {:keys [root output-root]}]
            {:host-root root
             :guest-root guest-root
             :host-output output-root
             :guest-output guest-output
             :guest-tmp "/adapter/tmp"})
          (run-verification! [_ request]
            (let [response-name (.getName (io/file (get-in request [:invocation :response])))
                  target? (= "target-response.edn" response-name)
                  request-name (if target?
                                 "target-request.edn"
                                 "request.edn")
                  payload (read-string
                           (slurp (io/file (:owned-root request)
                                          request-name)))
                  guest-files (:files payload)
                  load-results
                  (mapv #(select-keys (assoc % :status :ok)
                                      [:ns :path :status])
                        guest-files)
                  ladder-paths (mapv :path guest-files)
                  response
                  (if target?
                    {:ok {:load-results load-results
                          :tests
                          {:observed? true
                           :status :ok
                           :test-nses
                           (mapv :ns
                                 (filter #(= :test (:role %))
                                         guest-files))
                           :summary
                           {:test 1 :pass 1 :fail 0 :error 0}}}}
                    {:ok {:ladders
                          [{:target {:paths ladder-paths}
                            :reports
                            [{:rung 1
                              :key :structural
                              :status :ok
                              :target {:paths ladder-paths}
                              :details {}}]
                            :highest-ok 1
                            :all-ok true}]
                          :load-results load-results}})]
              (swap! observations conj
                     {:request request
                      :payload payload})
              (spit (io/file (:writable-output-root request)
                             response-name)
                    (pr-str response))
              (r/ok {:exit 0
                     :timed-out? false
                     :stdout ""
                     :stderr ""
                     :sandbox {:backend :alternate}}))))
        materialized (subject/materialize! input)
        session (:ok materialized)]
    (try
      (let [result
            (subject/run-worker!
             session
             {:verification-process adapter
              :target-classpath
              (System/getProperty "java.class.path")})
            seen @observations
            expected-host-paths (into #{} (map :path) (:files session))]
        (is (r/ok? result) (pr-str result))
        (is (= 2 (count seen)))
        (is (= (set (vals (:output-roots session)))
               (into #{} (map #(get-in % [:request
                                          :writable-output-root]))
                     seen)))
        (testing "the adapter is handed a closed JavaInvocation, not an argv"
          (is (every? #(nil? (get-in % [:request :command])) seen))
          (is (every?
               (fn [{:keys [request]}]
                 (let [{req :request resp :response} (:invocation request)]
                   (and (not (str/starts-with? req "/"))
                        (not (str/starts-with? resp "/")))))
               seen)
              "request/response are LOGICAL: no host path, so the adapter
               places them under its own guest view"))
        (is (every?
             (fn [{:keys [payload]}]
               (every? #(str/starts-with? (:path %) guest-root)
                       (:files payload)))
             seen))
        (is (not-any?
             #(str/includes? (pr-str (:payload %)) (:root session))
             seen))
        (when (r/ok? result)
          (is (= expected-host-paths
                 (into #{} (map :path)
                       (get-in result [:ok :load-results]))))
          (is (= expected-host-paths
                 (into #{} (map :path)
                       (get-in result [:ok :tool-load-results]))))
          (is (not (str/includes? (pr-str (:ok result))
                                  guest-root)))))
      (finally
        (subject/cleanup! session)))))

(deftest post-materialization-refuses-source-drift
  (let [{:keys [root files]}
        (temp-project! {core-file (str/replace core-source "42" "7")
                        test-file test-source})]
    (try
      (let [result
            (subject/materialize-applied!
             (assoc input
                    :scope root
                    :evidence {:apply-result {:files-changed files}}))]
        (is (= :formula/post-source-drift (:error result)))
        (is (= #{core-file}
               (into #{} (map :file) (:files result)))))
      (finally
        (delete-project! root)))))

(deftest post-verifier-reads-exact-applied-files
  (let [{:keys [root files]}
        (temp-project! {core-file core-source test-file test-source})]
    (try
      (let [result
            (subject/verify-applied!
             (assoc input
                    :scope root
                    :evidence {:apply-result {:files-changed files}})
             {:worker-runner successful-worker})]
        (is (r/ok? result) (pr-str result))
        (is (= #{core-file test-file}
               (into #{} (map :file) (get-in result [:ok :source-hashes]))))
        (is (every? #(= (:planned %) (:applied %))
                    (get-in result [:ok :source-hashes]))))
      (finally
        (delete-project! root)))))

(deftest certifier-ports-collect-once-and-expose-distinct-post-ports
  (let [{:keys [materializer ladder-runner test-runner
                post-materializer post-ladder-runner post-test-runner]}
        (subject/certifier-ports {:worker-runner successful-worker})
        collected (materializer input)
        ctx {:materialized (:ok collected)}]
    (is (r/ok? collected))
    (is (= fake-ladders (ladder-runner ctx)))
    (is (= (get-in collected [:ok :facet-coverage])
           (:facet-coverage (test-runner ctx))))
    (is (every? fn? [post-materializer post-ladder-runner post-test-runner]))))

(deftest worker-refuses-an-unresolved-target-classpath
  (let [materialized (subject/materialize! input)
        session (:ok materialized)]
    (try
      (is (= :formula/target-classpath-unresolved
             (:error (subject/run-worker! session))))
      (finally
        (subject/cleanup! session)))))

(deftest verifier-classpath-cannot-mask-a-missing-target-dependency
  (let [file "src/formula_mask/core.clj"
        source (str "(ns formula-mask.core (:require [malli.core]))\\n"
                    "(defn answer [] 42)\\n")
        isolated-delta {:mode :greenfield
                        :ops [{:op :create-ns :slot :core :role :pipeline
                               :ns "formula-mask.core" :file file
                               :source source :requires []}]}
        isolated-patch (patch/carto-patch :patch/create-file
                                          {:file file :ns-form source})
        result (subject/verify!
                {:delta isolated-delta :patch isolated-patch}
                {:target-classpath (clojure-runtime-classpath)
                 :timeout-ms 120000
                 :verification-process @host-sandbox})]
    (if-not (host-sandbox?)
      (assert-sandbox-degrade result)
      (do
        (is (r/ok? result) (pr-str result))
        (when (r/ok? result)
          (is (= :error (get-in result [:ok :load-results 0 :status])))
          (is (some #(and (= :fail (:status %))
                          (= {:source :target-classpath} (:target %)))
                    (mapcat :reports (get-in result [:ok :ladders])))))))))

(deftest real-worker-runs-the-complete-honest-ladder-in-a-fresh-jvm
  (testing "the child observes actual structural/load/test outcomes"
    (let [result (subject/verify!
                  input
                  {:timeout-ms 120000
                   :target-classpath (System/getProperty "java.class.path")
                   :verification-process @host-sandbox})]
      (if-not (host-sandbox?)
        (assert-sandbox-degrade result)
        (do
          (is (r/ok? result) (pr-str result))
          (when (r/ok? result)
            (is (= :ok (get-in result [:ok :tests :status])))
            (is (= {:test 1 :pass 1 :fail 0 :error 0}
                   (get-in result [:ok :tests :summary])))
            (is (seq (get-in result [:ok :ladders])))
            (is (every? #{:ok}
                        (map :status (get-in result [:ok :load-results])))
                (pr-str (get-in result [:ok :load-results])))
            (let [keys-seen (into #{}
                                  (map :key)
                                  (mapcat :reports (get-in result [:ok :ladders])))]
              (is (every? keys-seen
                          #{:structural :malli :typed :generative
                            :proof :model-check})))))))))