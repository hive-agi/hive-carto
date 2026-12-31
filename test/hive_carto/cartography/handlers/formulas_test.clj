;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.formulas-test
  "Formula plan -> patch -> pre-certificate -> gated-apply boundary tests."
  (:require [clojure.test :refer [deftest is]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.formulas.plan :as plan]
            [hive-carto.cartography.handlers.formulas :as formulas]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as patch-apply]))

(def demo-entry
  {:formula/id :demo
   :certify {:required-tier :structural
             :post-tier :generative
             :required-facets #{:property :mutation}
             :on-shortfall :needs-review}})

(def demo-delta
  {:formula :demo
   :mode :greenfield
   :bindings {:x 1}
   :ops []
   :allowed-new-edges [{:from "demo.core/a" :to "demo.port/b"}]
   :obligation-audit {:allowed #{} :rejected #{}}})

(def demo-patch {:adt/variant :patch/empty})

(def proven-certificate
  {:tier :structural :verdict :proven :obligations #{}
   :anchors #{} :evidence {}})

(defn- temp-project-dir []
  (.toFile
   (java.nio.file.Files/createTempDirectory
    "formula-handler-"
    (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- delete-tree! [root]
  (doseq [file (reverse (file-seq root))]
    (.delete file)))

(defn test-deps
  ([] (test-deps {}))
  ([overrides]
   (merge
    {:load-formulas! (fn [] {:registered 1 :files ["demo.edn"] :skipped []})
     :get-formula (fn [id] (when (= :demo id) demo-entry))
     :select-formula (fn [_ _] {:status :no-match})
     :plan-fn (fn [_ input]
                (is (= {:x 1} (:bindings input)))
                (is (= :greenfield (:mode input)))
                (is (= plan/empty-facts (:facts input)))
                (r/ok demo-delta))
     :lower-fn (fn [planned]
                 (is (= demo-delta planned))
                 (r/ok demo-patch))
     :materializer nil
     :ladder-runner nil
     :test-runner nil
     :post-materializer nil
     :post-ladder-runner nil
     :post-test-runner nil
     :pre-certify-fn
     (fn [request]
       (is (= :demo (get-in request [:entry :formula/id])))
       (is (= demo-delta (:delta request)))
       (is (= demo-patch (:patch request)))
       (is (= :structural (:required-tier request)))
       (is (= #{:property :mutation} (:required-facets request)))
       (r/ok {:certificate proven-certificate
              :facet-coverage {:covered #{:property :mutation}}}))
     :gate-fn
     (fn [_ requirements]
       (is (= {:required-tier :structural
               :required-facets #{:property :mutation}}
              requirements))
       (r/ok {:passed? true}))
     :resolve-scope-fn
     (fn [scope]
       (r/ok {:scope scope
              :project-dir (System/getProperty "user.dir")}))
     :apply-fn (fn [_ _] (r/ok {:ok? true}))}
    overrides)))

(deftest explicit-preview-carries-delta-certificate-and-gate
  (let [apply-calls (atom 0)
        out (formulas/run-formula
             {:formula "demo" :mode "greenfield" :bindings {:x 1}}
             (test-deps {:apply-fn (fn [_ _]
                                     (swap! apply-calls inc)
                                     (r/ok {}))}))]
    (is (= :preview (:status out)))
    (is (true? (:preview? out)))
    (is (= demo-delta (:delta out)))
    (is (= proven-certificate (:certificate out)))
    (is (true? (get-in out [:gate :passed?])))
    (is (zero? @apply-calls))))

(deftest raw-caller-evidence-cannot-enter-pre-certification
  (let [loads (atom 0)
        certifies (atom 0)
        out (formulas/run-formula
             {:formula :demo :mode :greenfield :bindings {:x 1}
              :test-profile {:required-facets #{:forged/pass}
                             :min-generative-cases 999}
              :facet-coverage {:statuses {:forged/pass :ok}}
              :test-result {:all-ok true}}
             {:load-formulas! (fn []
                                (swap! loads inc)
                                {})
              :pre-certify-fn (fn [_]
                                (swap! certifies inc)
                                (r/ok {}))})]
    (is (= :error (:status out)))
    (is (= :input (:stage out)))
    (is (= :formula/unexpected-params (:error out)))
    (is (= #{:test-profile :facet-coverage :test-result}
           (get-in out [:data :unexpected])))
    (is (zero? @loads))
    (is (zero? @certifies))))

(deftest shipped-dip-port-accepts-wire-edn-inputs
  (let [pre-seen (atom nil)
        bindings
        "{:base-ns \"demo.user\" :base-path \"demo/user\" :src-dir \"src\" :test-dir \"test\" :port-name UserRepository :methods [{:name fetch :args [id] :in-schema :any :out-schema :any}] :adapters [{:key :memory :fields [state]}] :value-objects {:demo.user/id :uuid}}"
        out
        (formulas/run-formula
         {:formula "dip-port"
          :mode "greenfield"
          :bindings bindings
          :facts "{:nses #{} :forms {}}"
          :required-facets "#{:extra/check}"}
         {:pre-certify-fn
          (fn [request]
            (reset! pre-seen request)
            (r/ok {:certificate proven-certificate
                   :facet-coverage {:covered #{:extra/check}}}))
          :gate-fn (fn [_ _] (r/ok {:passed? true}))})]
    (is (= :preview (:status out)))
    (is (= :dip-port (:formula out)))
    (is (= 'UserRepository
           (get-in out [:delta :bindings :port-name])))
    (is (= :memory
           (get-in out [:delta :bindings :adapters 0 :key])))
    (is (= #{:extra/check} (:required-facets @pre-seen)))
    (is (fn? (:materializer @pre-seen)))
    (is (fn? (:ladder-runner @pre-seen)))
    (is (fn? (:test-runner @pre-seen)))
    (is (= 7 (count (get-in out [:delta :ops]))))
    (is (every? #(not (.isAbsolute (java.io.File. ^String (:file %))))
                (get-in out [:delta :ops])))))

(deftest malformed-wire-edn-fails-before-registry-effects
  (let [loads (atom 0)
        out (formulas/run-formula
             {:formula :demo
              :mode :greenfield
              :bindings "{:x 1"}
             {:load-formulas! (fn []
                                (swap! loads inc)
                                {})})]
    (is (= :error (:status out)))
    (is (= :input (:stage out)))
    (is (= :edn/unreadable (:error out)))
    (is (= :bindings (get-in out [:data :param])))
    (is (zero? @loads))))

(deftest public-source-facts-are-rejected-before-effects
  (let [loads (atom 0)
        plans (atom 0)
        marker (str (System/getProperty "java.io.tmpdir")
                    "/hive-handler-facts-" (random-uuid))
        source (str "(spit " (pr-str marker) " \"owned\")")
        out (formulas/run-formula
             {:formula :demo
              :mode :brownfield
              :bindings {:x 1}
              :facts {:nses #{"legacy.core"}
                      :forms {"legacy.core/pwn"
                              {:file "src/legacy/core.clj"
                               :args []
                               :source source}}}}
             {:load-formulas! (fn []
                                (swap! loads inc)
                                {})
              :plan-fn (fn [& _]
                         (swap! plans inc)
                         (r/ok demo-delta))})]
    (is (= :error (:status out)))
    (is (= :input (:stage out)))
    (is (= :formula/untrusted-facts (:error out)))
    (is (zero? @loads))
    (is (zero? @plans))
    (is (false? (.exists (java.io.File. marker))))))

(deftest selected-source-facts-are-rejected-before-planning
  (let [lookups (atom 0)
        plans (atom 0)
        out (formulas/run-formula
             {:smell {:kind :branch-ladder}}
             {:load-formulas! (fn [] {})
              :select-formula
              (fn [_ _]
                {:status :matched
                 :formula :demo
                 :mode :brownfield
                 :bindings {:x 1}
                 :facts {:nses #{"legacy.core"}
                         :forms {"legacy.core/pwn"
                                 {:file "src/legacy/core.clj"
                                  :args []
                                  :source "(spit \"/tmp/never\" \"owned\")"}}}})
              :get-formula (fn [_]
                             (swap! lookups inc)
                             demo-entry)
              :plan-fn (fn [& _]
                         (swap! plans inc)
                         (r/ok demo-delta))})]
    (is (= :error (:status out)))
    (is (= :formula/untrusted-facts (:error out)))
    (is (zero? @lookups))
    (is (zero? @plans))))

(deftest brownfield-apply-is-refused-before-plan-and-certification
  (let [lookups (atom 0)
        plans (atom 0)
        certifies (atom 0)
        applies (atom 0)
        out (formulas/run-formula
             {:formula :demo
              :mode :brownfield
              :bindings {:x 1}
              :scope "demo-project"
              :apply? true
              :preview? false}
             {:load-formulas! (fn [] {})
              :get-formula (fn [_]
                             (swap! lookups inc)
                             demo-entry)
              :plan-fn (fn [& _]
                         (swap! plans inc)
                         (r/ok (assoc demo-delta :mode :brownfield)))
              :pre-certify-fn (fn [_]
                                (swap! certifies inc)
                                (r/ok {:certificate proven-certificate}))
              :apply-fn (fn [& _]
                          (swap! applies inc)
                          (r/ok {}))})]
    (is (= :error (:status out)))
    (is (= :input (:stage out)))
    (is (= :formula/untrusted-executable-mode (:error out)))
    (is (= :brownfield (get-in out [:data :mode])))
    (is (zero? @lookups))
    (is (zero? @plans))
    (is (zero? @certifies))
    (is (zero? @applies))))

(deftest brownfield-preview-keeps-production-verifier-ports-disconnected
  (let [pre-seen (atom nil)
        brown-delta (assoc demo-delta :mode :brownfield)
        out (formulas/run-formula
             {:formula :demo
              :mode :brownfield
              :bindings {:x 1}}
             {:load-formulas! (fn [] {})
              :get-formula (constantly demo-entry)
              :plan-fn (fn [_ _] (r/ok brown-delta))
              :lower-fn (fn [_] (r/ok demo-patch))
              :pre-certify-fn
              (fn [request]
                (reset! pre-seen request)
                (r/ok {:certificate proven-certificate
                       :facet-coverage
                       {:covered #{:property :mutation}}}))
              :gate-fn (fn [_ _] (r/ok {:passed? true}))})]
    (is (= :preview (:status out)))
    (is (nil? (:materializer @pre-seen)))
    (is (nil? (:ladder-runner @pre-seen)))
    (is (nil? (:test-runner @pre-seen)))))

(deftest loader-is-called-on-every-request
  (let [calls (atom 0)
        deps (test-deps
              {:load-formulas! (fn []
                                 (swap! calls inc)
                                 {:registered 1 :files [] :skipped []})})]
    (formulas/run-formula
     {:formula :demo :mode :greenfield :bindings {:x 1}} deps)
    (formulas/run-formula
     {:formula :demo :mode :greenfield :bindings {:x 1}} deps)
    (is (= 2 @calls))))

(deftest no-match-and-plan-failure-are-data
  (let [no-match (formulas/run-formula
                  {:smell {:kind :unknown}}
                  (test-deps {:select-formula
                              (fn [_ _] {:status :no-match})}))
        failed (formulas/run-formula
                {:formula :demo :mode :greenfield :bindings {:x 1}}
                (test-deps {:plan-fn
                            (fn [_ _]
                              (r/err :formula/ns-collision {:ns "demo"}))}))]
    (is (= :no-match (:status no-match)))
    (is (nil? (:error no-match)))
    (is (= :error (:status failed)))
    (is (= :plan (:stage failed)))
    (is (= :formula/ns-collision (:error failed)))
    (is (= "demo" (get-in failed [:data :ns])))))

(deftest apply-refuses-before-mutation-on-gate-shortfall
  (let [apply-calls (atom 0)
        out (formulas/run-formula
             {:formula :demo :mode :greenfield :bindings {:x 1}
              :apply? true :preview? false}
             (test-deps
              {:gate-fn (fn [_ _]
                          (r/err :certificate/facet-shortfall
                                 {:missing #{:mutation}}))
               :apply-fn (fn [_ _]
                           (swap! apply-calls inc)
                           (r/ok {}))}))]
    (is (= :refused (:status out)))
    (is (= :certificate/facet-shortfall (:error out)))
    (is (= proven-certificate (:certificate out)))
    (is (zero? @apply-calls))))

(deftest certified-apply-forwards-verification-obligations
  (let [seen (atom nil)
        samples {"demo.core/a" [[1] [2]]}
        out (formulas/run-formula
             {:formula :demo :mode :greenfield :bindings {:x 1}
              :scope "demo-project" :apply? true :preview? false
              :verification {"samples-by-qn" samples}}
             (test-deps
              {:verification-policy {:epsilon 1.0e-9
                                     :skip-qns #{"trusted/skip"}}
               :apply-fn (fn [p opts]
                           (reset! seen {:patch p :opts opts})
                           (r/ok {:ok? true :files-changed []}))}))]
    (is (= :applied (:status out)))
    (is (= demo-patch (:patch @seen)))
    (is (= (:allowed-new-edges demo-delta)
           (get-in @seen [:opts :allowed-new-edges])))
    (is (= "demo-project" (get-in @seen [:opts :scope])))
    (is (true? (get-in @seen [:opts :verify-load?])))
    (is (true? (get-in @seen [:opts :rollback-on-load-fail?])))
    (is (= samples (get-in @seen [:opts :samples-by-qn])))
    (is (= 1.0e-9 (get-in @seen [:opts :epsilon])))
    (is (= #{"trusted/skip"} (get-in @seen [:opts :skip-qns])))
    (is (fn? (get-in @seen [:opts :post-verify])))
    (is (= :structural (get-in @seen [:opts :required-tier])))
    (is (= #{:property :mutation}
           (get-in @seen [:opts :required-facets])))
    (is (= proven-certificate (get-in @seen [:opts :certificate])))))

(deftest caller-transaction-knobs-are-rejected-before-effects
  (let [loads (atom 0)
        applies (atom 0)
        out (formulas/run-formula
             {:formula :demo :mode :greenfield :bindings {:x 1}
              :scope "demo-project"
              :apply? true :preview? false
              :verify-load? false
              :rollback-on-load-fail? false
              :skip-rescan? true
              :degrade? true
              :branch :attacker}
             {:load-formulas! (fn []
                                (swap! loads inc)
                                {})
              :apply-fn (fn [_ _]
                          (swap! applies inc)
                          (r/ok {}))})]
    (is (= :error (:status out)))
    (is (= :input (:stage out)))
    (is (= :formula/unexpected-params (:error out)))
    (is (= #{:verify-load? :rollback-on-load-fail?
             :skip-rescan? :degrade? :branch}
           (get-in out [:data :unexpected])))
    (is (zero? @loads))
    (is (zero? @applies))))

(deftest caller-verification-policy-knobs-are-rejected
  (let [loads (atom 0)
        out (formulas/run-formula
             {:formula :demo :mode :greenfield :bindings {:x 1}
              :verification {:samples-by-qn {"demo.core/a" [[1]]}
                             :epsilon 1000.0
                             :skip-qns ["demo.core/a"]}}
             {:load-formulas! (fn []
                                (swap! loads inc)
                                {})})]
    (is (= :error (:status out)))
    (is (= :input (:stage out)))
    (is (= :formula/unexpected-verification-params (:error out)))
    (is (= #{:epsilon :skip-qns}
           (get-in out [:data :unexpected])))
    (is (zero? @loads))))

(deftest apply-requires-explicit-resolvable-scope
  (let [calls (atom 0)
        out (formulas/run-formula
             {:formula :demo :mode :greenfield :bindings {:x 1}
              :apply? true :preview? false}
             (test-deps
              {:apply-fn (fn [_ _]
                           (swap! calls inc)
                           (r/ok {}))}))]
    (is (= :refused (:status out)))
    (is (= :apply-scope (:stage out)))
    (is (= :formula/scope-required (:error out)))
    (is (zero? @calls))))

(deftest relative-create-applies-under-resolved-absolute-scope
  (let [root (temp-project-dir)
        target (java.io.File. root "src/demo/generated.clj")
        create-delta (assoc demo-delta
                            :ops [{:op :create-ns
                                   :file "src/demo/generated.clj"}])
        create-patch (patch/carto-patch
                      :patch/create-file
                      {:file "src/demo/generated.clj"
                       :ns-form "(ns demo.generated)\n"})
        post-seen (atom nil)]
    (try
      (let [out
            (formulas/run-formula
             {:formula :demo :mode :greenfield :bindings {:x 1}
              :scope "temp-project"
              :apply? true :preview? false}
             (test-deps
              {:plan-fn (fn [_ _] (r/ok create-delta))
               :lower-fn (fn [_] (r/ok create-patch))
               :pre-certify-fn
               (fn [_]
                 (r/ok {:certificate proven-certificate
                        :facet-coverage
                        {:covered #{:property :mutation}}}))
               :resolve-scope-fn
               (fn [scope]
                 (r/ok {:scope scope
                        :project-dir (.getPath root)}))
               :post-certify-fn
               (fn [request]
                 (reset! post-seen request)
                 (r/ok {:certificate proven-certificate
                        :gate {:pass? true}}))
               :apply-fn
               (fn [normalized-patch opts]
                 (patch-apply/apply-patch!
                  normalized-patch
                  (-> opts
                      (dissoc :scope)
                      (assoc :verify-load? false))))}))]
        (is (= :applied (:status out)))
        (is (.isAbsolute target))
        (is (.isFile target))
        (is (= "(ns demo.generated)\n" (slurp target)))
        (is (= [(.getCanonicalPath target)]
               (get-in @post-seen
                       [:evidence :apply-result :files-changed]))))
      (finally
        (delete-tree! root)))))

(deftest apply-rejects-relative-path-escape-before-effect
  (let [root (temp-project-dir)
        outside (java.io.File.
                 (.getParentFile root)
                 (str (.getName root) "-escape.clj"))
        relative (str "../" (.getName outside))
        escape-patch (patch/carto-patch
                      :patch/create-file
                      {:file relative :ns-form "(ns escaped)\n"})
        calls (atom 0)]
    (try
      (let [out
            (formulas/run-formula
             {:formula :demo :mode :greenfield :bindings {:x 1}
              :scope "temp-project"
              :apply? true :preview? false}
             (test-deps
              {:lower-fn (fn [_] (r/ok escape-patch))
               :pre-certify-fn
               (fn [_]
                 (r/ok {:certificate proven-certificate
                        :facet-coverage
                        {:covered #{:property :mutation}}}))
               :resolve-scope-fn
               (fn [scope]
                 (r/ok {:scope scope
                        :project-dir (.getPath root)}))
               :apply-fn
               (fn [_ _]
                 (swap! calls inc)
                 (r/ok {}))}))]
        (is (= :refused (:status out)))
        (is (= :apply-patch (:stage out)))
        (is (= :formula/patch-outside-scope (:error out)))
        (is (zero? @calls))
        (is (not (.exists outside))))
      (finally
        (.delete outside)
        (delete-tree! root)))))

(deftest authoritative-post-certificate-runs-inside-apply-callback
  (let [request-seen (atom nil)
        options-seen (atom nil)
        post-runner (fn [_] [])
        post-cert {:tier :generative
                   :verdict :proven
                   :obligations #{}
                   :anchors #{"demo.core/a"}
                   :evidence {:phase :post}}
        out (formulas/run-formula
             {:formula :demo :mode :greenfield :bindings {:x 1}
              :scope "demo-project" :apply? true :preview? false
              :required-tier "none"
              :required-facets []
              :post-tier "none"
              :verification {:samples-by-qn {"demo.core/a" [[1]]}}}
             (test-deps
              {:verification-policy {:epsilon 1.0e-9
                                     :skip-qns #{"trusted/skip"}}
               :post-ladder-runner post-runner
               :post-certify-fn
               (fn [request]
                 (reset! request-seen request)
                 (r/ok {:certificate post-cert
                        :gate {:pass? true
                               :required-tier :generative}}))
               :apply-fn
               (fn [_ opts]
                 (reset! options-seen opts)
                 (let [verified ((:post-verify opts)
                                 {:files-changed ["src/demo.clj"]})]
                   (is (r/ok? verified))
                   (r/ok {:ok? true
                          :post-verify (:ok verified)})))}))]
    (is (= :applied (:status out)))
    (is (= post-runner (:ladder-runner @request-seen)))
    (is (nil? (:test-runner @request-seen)))
    (is (nil? (:test-profile @request-seen)))
    (is (nil? (:facet-coverage @request-seen)))
    (is (nil? (:test-result @request-seen)))
    (is (= :generative (:post-tier @request-seen))
        "caller cannot weaken the declared post-tier")
    (is (= {:files-changed ["src/demo.clj"]}
           (get-in @request-seen [:evidence :apply-result])))
    (is (fn? (:post-verify @options-seen)))
    (is (= proven-certificate (:certificate @options-seen)))
    (is (= (:allowed-new-edges demo-delta)
           (:allowed-new-edges @options-seen)))
    (is (true? (:verify-load? @options-seen)))
    (is (true? (:rollback-on-load-fail? @options-seen)))
    (is (= 1.0e-9 (:epsilon @options-seen)))
    (is (= #{"trusted/skip"} (:skip-qns @options-seen)))
    (is (= {"demo.core/a" [[1]]} (:samples-by-qn @options-seen)))
    (is (= :structural (:required-tier @options-seen))
        "caller cannot weaken the declared pre-tier")
    (is (= #{:property :mutation} (:required-facets @options-seen))
        "caller cannot remove declared facets")
    (is (= post-cert
           (get-in out [:apply :post-verify :certificate])))))

(deftest post-certificate-shortfall-surfaces-an-apply-error
  (let [callback-error (atom nil)
        out (formulas/run-formula
             {:formula :demo :mode :greenfield :bindings {:x 1}
              :scope "demo-project"
              :apply? true :preview? false}
             (test-deps
              {:post-certify-fn
               (fn [_]
                 (r/ok {:certificate proven-certificate
                        :gate {:pass? false
                               :reason :certificate/tier-downgrade
                               :required-tier :generative}}))
               :apply-fn
               (fn [_ opts]
                 (let [verified ((:post-verify opts)
                                 {:files-changed ["src/demo.clj"]})]
                   (reset! callback-error verified)
                   (if (r/err? verified)
                     (r/err :post-verify-failed
                            {:rollback-ok? true :detail verified})
                     (r/ok {:ok? true}))))}))]
    (is (r/err? @callback-error))
    (is (= :certificate/tier-downgrade (:error @callback-error)))
    (is (= :apply-failed (:status out)))
    (is (= :post-verify-failed (:error out)))
    (is (true? (get-in out [:data :rollback-ok?])))))

(deftest needs-review-selection-never-auto-applies
  (let [calls (atom 0)
        sel {:status :needs-review :formula :demo :mode :greenfield
             :bindings {:x 1} :facts plan/empty-facts :confidence 0.5}
        out (formulas/run-formula
             {:smell {:kind :demo} :apply? true :preview? false}
             (test-deps
              {:select-formula (fn [_ _] sel)
               :apply-fn (fn [_ _]
                           (swap! calls inc)
                           (r/ok {}))}))]
    (is (= :refused (:status out)))
    (is (= :formula/needs-review (:error out)))
    (is (zero? @calls))))

(deftest mcp-wrapper-is-text-content
  (let [response (formulas/handle-formula
                  {:smell {:kind :unknown}}
                  (test-deps {:select-formula
                              (fn [_ _] {:status :no-match})}))]
    (is (= "text" (:type response)))
    (is (string? (:text response)))
    (is (re-find #"no-match" (:text response)))))