(ns hive-carto.cartography.formulas.certify-test
  (:require [clojure.test :refer [deftest is]]
            [hive-dsl.result :as r]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.cartography.formulas.certify :as subject]
            [hive-carto.cartography.verify.certificate :as certificate]))

(def base-entry
  {:formula/id :test/formula
   :obligations #{}
   :blueprint {:nses [{:slot :adapter :role :adapter}]}
   :certify {:required-tier :structural
             :post-tier :malli
             :per-role-cap {:adapter :structural}}})

(def base-delta
  {:ops [{:op :create-ns :slot :adapter :role :adapter}]
   :obligation-audit {:allowed #{} :rejected #{}}})

(def nonempty-patch
  (patch/carto-patch :patch/replace-form
                     {:qn "demo.core/f"
                      :file "src/demo/core.clj"
                      :new-body "(defn f [] 1)"}))

(defn report
  [key status target]
  {:rung 1 :key key :status status :target target :details {}})

(def passing-ladders
  [{:reports [(report :structural :ok 'demo.core)
              (report :malli :ok 'demo.core)
              (report :typed :ok 'demo.core)]}])

(deftest ladders-fold-and-any-failure-refutes
  (let [ladders [{:reports [(report :structural :ok 'a)
                            (report :malli :ok 'a)]}
                 {:reports [(report :malli :fail 'b)
                            (report :model-check :fail 'b)]}]
        out (subject/certify {:entry (assoc-in base-entry
                                               [:certify :per-role-cap] {})
                              :delta base-delta
                              :patch nonempty-patch
                              :ladders ladders})]
    (is (= {:structural :ok :malli :fail} (:statuses out)))
    (is (= :fail (get (:facet-statuses out) :model-check)))
    (is (= :refuted (get-in out [:certificate :verdict])))
    (is (= :structural (get-in out [:certificate :tier])))))

(deftest a-skip-on-any-target-blocks-tier-promotion
  (let [ladders [{:reports [(report :structural :ok 'a)
                            (report :malli :ok 'a)]}
                 {:reports [(report :structural :ok 'b)
                            (report :malli :skip 'b)]}]
        out (subject/certify {:entry (assoc-in base-entry
                                               [:certify :per-role-cap] {})
                              :delta base-delta
                              :patch nonempty-patch
                              :ladders ladders})]
    (is (= {:structural :ok :malli :skip} (:statuses out)))
    (is (= :structural (get-in out [:certificate :tier])))
    (is (= :proven (get-in out [:certificate :verdict])))))

(deftest weakest-active-role-cap-limits-tier
  (let [out (subject/certify {:entry base-entry
                              :delta base-delta
                              :patch nonempty-patch
                              :ladders passing-ladders})]
    (is (= :structural (get-in out [:certificate :tier])))
    (is (= {:adapter :structural}
           (get-in out [:certificate :evidence :role-cap :applied])))
    (is (= #{:adapter} (get-in out [:role-cap :active])))))

(deftest qa-shortfall-needs-review-and-failure-refutes
  (let [profile {:required-facets #{:test/property}
                 :min-generative-cases 200
                 :waivers {}}
        skipped {:changed-qns #{"demo.core/f"}
                 :statuses {:test/property :skip}
                 :covered-by {:test/property #{}}
                 :generative-cases 0}
        failed (assoc-in skipped [:statuses :test/property] :fail)
        input {:entry (-> base-entry
                          (assoc-in [:certify :per-role-cap] {})
                          (assoc-in [:certify :test-profile] profile))
               :delta base-delta
               :patch nonempty-patch
               :ladders passing-ladders}
        review (subject/certify (assoc input :facet-coverage skipped))
        refuted (subject/certify (assoc input :facet-coverage failed))]
    (is (= :needs-review (get-in review [:certificate :verdict])))
    (is (= #{:test/property} (get-in review [:assessment :skipped-facets])))
    (is (= skipped (get-in review [:certificate :evidence :facet-coverage])))
    (is (= :refuted (get-in refuted [:certificate :verdict])))))

(deftest declared-supplied-and-requested-facets-only-strengthen
  (let [declared {:required-facets #{:test/property}
                  :min-generative-cases 200}
        supplied {:required-facets #{:test/contract}
                  :min-generative-cases 10}
        coverage {:changed-qns #{"demo.core/f"}
                  :statuses {:test/property :ok}
                  :covered-by {:test/property #{"demo.core/f"}}
                  :generative-cases 10}
        out (subject/certify
             {:entry (-> base-entry
                         (assoc-in [:certify :per-role-cap] {})
                         (assoc-in [:certify :test-profile] declared))
              :delta base-delta
              :patch nonempty-patch
              :ladders passing-ladders
              :test-profile supplied
              :required-facets #{:test/integration}
              :facet-coverage coverage})]
    (is (= #{:test/property :test/contract :test/integration}
           (get-in out [:test-profile :required-facets])))
    (is (= 200 (get-in out [:test-profile :min-generative-cases])))
    (is (= #{:test/contract :test/integration}
           (get-in out [:assessment :missing-facets])))
    (is (= :needs-review (get-in out [:certificate :verdict])))))

(deftest requested-facets-without-profile-create-a-conservative-gate
  (let [out (subject/certify
             {:entry (assoc-in base-entry [:certify :per-role-cap] {})
              :delta base-delta
              :patch nonempty-patch
              :ladders passing-ladders
              :required-facets #{:test/property}})
        gate (subject/gate-pre out {:required-tier :none})]
    (is (= {:required-facets #{:test/property}
            :min-generative-cases 1}
           (:test-profile out)))
    (is (= #{:test/property} (get-in out [:assessment :missing-facets])))
    (is (= :needs-review (get-in out [:certificate :verdict])))
    (is (false? (:pass? gate)))
    (is (= :certificate/needs-review (:reason gate)))))

(deftest empty-and-all-noop-plans-preserve-the-exact-identity
  (doseq [delta [{:ops []}
                 {:ops [{:op :noop :slot :adapter :reason :ns-exists}]}]]
    (let [out (subject/certify
               {:entry (assoc-in base-entry [:certify :test-profile]
                                 {:required-facets #{:test/property}
                                  :min-generative-cases 200
                                  :waivers {}})
                :delta delta
                :patch patch/empty-patch
                :required-facets #{:test/integration}
                :ladders [{:reports [(report :structural :fail 'demo.core)]}]})]
      (is (:identity? out))
      (is (= certificate/identity-certificate (:certificate out))))))

(deftest qualified-symbol-anchors-are-canonical-strings
  (let [symbol-patch (patch/carto-patch
                      :patch/replace-form
                      {:qn 'demo.core/f
                       :file "src/demo/core.clj"
                       :new-body "(defn f [] 1)"})]
    (is (= #{"demo.core/f"} (subject/changed-qns symbol-patch)))))

(deftest pre-and-post-gates-use-distinct-policy-tiers
  (let [out (subject/certify {:entry (assoc-in base-entry
                                               [:certify :per-role-cap] {})
                              :delta base-delta
                              :patch nonempty-patch
                              :ladders [{:reports [(report :structural :ok 'demo.core)]}]})]
    (is (:pass? (subject/gate-pre out)))
    (is (false? (:pass? (subject/gate-post out))))
    (is (= :certificate/tier-downgrade
           (:reason (subject/gate-post out))))))

(deftest gate-overrides-cannot-weaken-policy-floors
  (let [out (subject/certify {:entry (assoc-in base-entry
                                               [:certify :per-role-cap] {})
                              :delta base-delta
                              :patch nonempty-patch
                              :ladders [{:reports [(report :structural :ok 'demo.core)]}]})
        pre (subject/gate-pre out {:required-tier :none})
        post (subject/gate-post out {:post-tier :none :required-tier :none})
        stronger (subject/gate-pre out {:required-tier :proof})]
    (is (= :structural (:required-tier pre)))
    (is (:pass? pre))
    (is (= :malli (:required-tier post)))
    (is (false? (:pass? post)))
    (is (= :proof (:required-tier stronger)))
    (is (false? (:pass? stronger)))))

(deftest pre-certify-composes-injected-effect-ports
  (let [events (atom [])
        out (subject/pre-certify
             {:entry (assoc-in base-entry [:certify :per-role-cap] {})
              :delta base-delta
              :patch nonempty-patch
              :materializer (fn [_]
                              (swap! events conj :materialize)
                              {:root "/tmp/formula"})
              :ladder-runner (fn [{:keys [materialized]}]
                               (swap! events conj [:ladder (:root materialized)])
                               [{:reports [(report :structural :ok 'demo.core)]}])
              :test-runner (fn [{:keys [materialized]}]
                             (swap! events conj [:test (:root materialized)])
                             {:summary {:test 1 :pass 1}})})]
    (is (r/ok? out))
    (is (= [:materialize [:ladder "/tmp/formula"] [:test "/tmp/formula"]]
           @events))
    (is (true? (get-in out [:ok :gate :pass?])))
    (is (= :structural (get-in out [:ok :certificate :tier])))
    (is (= {:test 1 :pass 1}
           (get-in out [:ok :certificate :evidence :test-result :summary])))))

(deftest absent-runners-produce-honest-unknown-evidence
  (let [out (subject/pre-certify
             {:entry (assoc-in base-entry [:certify :per-role-cap] {})
              :delta base-delta
              :patch nonempty-patch})]
    (is (r/ok? out))
    (is (= :none (get-in out [:ok :certificate :tier])))
    (is (= :unknown (get-in out [:ok :certificate :verdict])))
    (is (false? (get-in out [:ok :gate :pass?])))))

(deftest effect-errors-return-data
  (let [out (subject/pre-certify
             {:entry base-entry
              :delta base-delta
              :patch nonempty-patch
              :materializer (fn [_] (r/err :sandbox/unavailable))})]
    (is (= :formula/certify-effect (:error out)))
    (is (= :pre (:phase out)))))
