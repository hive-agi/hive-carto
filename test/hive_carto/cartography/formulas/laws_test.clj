(ns hive-carto.cartography.formulas.laws-test
  (:require [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [hive-carto.artisan.carto.algebra.laws :as alg]
            [hive-carto.artisan.carto.kernel.patch :as kp]
            [hive-carto.cartography.formulas.certify :as fcert]
            [hive-carto.cartography.formulas.laws :as flaws]
            [hive-carto.cartography.formulas.registry :as registry]
            [hive-carto.cartography.verify.producer :as producer]
            [clojure.string :as str]))

(def ^:private entry
  {:formula/id :laws-test
   :blueprint {:nses []}
   :certify {:required-tier :structural}
   :obligations #{:hive.formula.law/additive-fresh-ns}})

(defn- additive-patch []
  (kp/concat-patch
   (kp/carto-patch :patch/create-file {:file "fresh.clj" :content "(ns fresh)"})
   (kp/carto-patch :patch/insert-form {:file "fresh.clj" :body "(defn f [] 1)"})))

(defn- non-additive-patch []
  (kp/concat-patch
   (additive-patch)
   (kp/carto-patch :patch/replace-form {:qn "existing.ns/f"
                                        :new-body "(defn f [] :changed)"})))

(deftest law-data-conforms
  (testing "every formula law validates against FormulaLaw"
    (doseq [l flaws/laws]
      (is (m/validate flaws/FormulaLaw l)
          (str (:law/id l) ": " (pr-str (m/explain flaws/FormulaLaw l))))))
  (testing "ids are unique and by-id is total"
    (is (= (count flaws/laws) (count (set (map :law/id flaws/laws)))))
    (is (every? #(= % (flaws/by-id (:law/id %))) flaws/laws)))
  (testing "every formula law reaches the shared obligation index"
    (doseq [l flaws/laws]
      (is (= :formula (:law/family (alg/registered-obligation (:law/id l))))))))

(deftest an-unresolvable-obligation-is-reported-not-absorbed
  (testing "an id no family registers is named, and witnesses nothing"
    (let [cert (producer/certify-evidence
                {:statuses {} :obligations #{:hive.formula.law/no-such-law}})]
      (is (= #{:hive.formula.law/no-such-law}
             (get-in cert [:evidence :unknown-obligations])))
      (is (= :none (get-in cert [:evidence :law-tier])))))
  (testing "a registered law leaves the unknown report empty"
    (let [cert (producer/certify-evidence
                {:statuses {} :obligations #{:hive.formula.law/additive-fresh-ns}})]
      (is (nil? (get-in cert [:evidence :unknown-obligations])))
      (is (= :structural (get-in cert [:evidence :law-tier])))))
  (testing "the two cases were indistinguishable before: same :none tier, different report"
    (is (= :none (producer/obligations->tier #{:hive.formula.law/no-such-law} {})))
    (is (nil? (producer/obligation-tier :hive.formula.law/no-such-law {})))))

(deftest a-declared-obligation-is-CHECKED-not-taken-on-trust
  (testing "a patch that satisfies the law witnesses its declared tier"
    (let [{:keys [certificate obligations]}
          (fcert/certify {:entry entry :delta {} :patch (additive-patch)})]
      (is (= #{:hive.formula.law/additive-fresh-ns} (:met obligations)))
      (is (empty? (:unmet obligations)))
      (is (= :structural (:tier certificate)))
      (is (not= :refuted (:verdict certificate)))))
  (testing "one op that redefines an existing form refutes the same declaration"
    (let [{:keys [certificate obligations]}
          (fcert/certify {:entry entry :delta {} :patch (non-additive-patch)})]
      (is (= #{:hive.formula.law/additive-fresh-ns} (:unmet obligations)))
      (is (empty? (:met obligations)))
      (is (= :refuted (:verdict certificate)))
      (is (= :none (:tier certificate)))))
  (testing "the declaration alone never reaches the certificate's witness set"
    (let [{:keys [certificate]}
          (fcert/certify {:entry entry :delta {} :patch (non-additive-patch)})]
      (is (empty? (:obligations certificate))))))

(deftest the-mode-audit-reads-the-law-not-a-hardcoded-set
  (is (true? (flaws/admits-mode? :hive.formula.law/additive-fresh-ns :greenfield)))
  (is (false? (flaws/admits-mode? :hive.formula.law/additive-fresh-ns :brownfield)))
  (testing "an id nothing registers is admitted here — resolvability is reported elsewhere"
    (is (true? (flaws/admits-mode? :hive.formula.law/no-such-law :brownfield)))))

(def ^:private total-domain #{:hive.formula.law/preserves-total-domain})

(defn- ladder-delta
  "Brownfield delta shaped like a harvested case-ladder conversion. The ladder
   answers each key with a body naming it, so `methods-src` can pair a method
   with the RIGHT or a WRONG branch. `ladder-bodies` overrides the harvested
   branch sources when the test needs quoting or shadowing.

   A ladder with a default has that default CARRIED, so the fixture emits the
   fallback answering it — as a real plan does — unless `methods-src` already
   brings its own (`fallback-src`)."
  [{:keys [ladder-keys declared default? carried? rewrites? harvest? bodies? methods-src
           ladder-bodies]
    :or {rewrites? true harvest? true bodies? true}}]
  (let [default-body "(ship order :fallback)"
        methods-src (if (and methods-src default? carried?
                             (not (str/includes? methods-src "unhandled")))
                      (str methods-src
                           "\n(defmethod multi/route :?_current-ns_?/unhandled\n  [order]\n  "
                           default-body ")\n")
                      methods-src)]
    (cond-> {:formula :multi-dispatch
             :mode :brownfield
             :bindings (cond-> {:variants (mapv (fn [k] {:key k}) declared)
                                :multi-name 'route}
                         rewrites? (assoc :rewrites [{:qn "acme.orders.routing/route"}]))
             :ops (if methods-src
                    [{:op :create-ns :slot :methods :role :adapter
                      :ns "acme.orders.methods" :file "src/acme/orders/methods.clj"
                      :source methods-src :requires []}]
                    [])
             :allowed-new-edges []
             :obligation-audit {:allowed total-domain :rejected #{}}}
      harvest? (assoc :harvest
                      (cond-> {:harvest-variant-keys (vec ladder-keys)
                               :harvest-default? (boolean default?)
                               :default-carried? (boolean carried?)}
                        bodies? (assoc :ladder-bodies
                                       (or ladder-bodies
                                           (into {} (map (fn [k] [k (str "(ship order " k ")")]))
                                                 ladder-keys))
                                       :harvest-arg "order")
                        (and bodies? default?) (assoc :ladder-default default-body))))))

(defn- unmet [delta]
  (flaws/unsatisfied total-domain {:entry entry :delta delta :patch (additive-patch)}))

(deftest a-ladder-branch-may-not-be-declared-away
  (testing "every ladder branch declared as a variant, default carried -> satisfied"
    (is (empty? (unmet (ladder-delta {:ladder-keys [:digital :gift :physical :service]
                                      :declared [:digital :gift :physical :service]
                                      :default? true :carried? true})))))
  (testing "a ladder branch left out of :variants is a SILENT domain loss -> refused"
    (is (= total-domain
           (unmet (ladder-delta {:ladder-keys [:digital :gift :physical :service]
                                 :declared [:digital :physical :service]
                                 :default? true :carried? true})))))
  (testing "declaring MORE variants than the ladder had is fine — nothing is lost"
    (is (empty? (unmet (ladder-delta {:ladder-keys [:digital :physical]
                                      :declared [:digital :physical :service :gift]
                                      :default? false :carried? false}))))))

(deftest a-ladders-default-branch-may-not-be-dropped
  (testing "ladder had a default and the plan carries it -> satisfied"
    (is (empty? (unmet (ladder-delta {:ladder-keys [:digital] :declared [:digital]
                                      :default? true :carried? true})))))
  (testing "ladder had a default and the plan drops it -> refused"
    (is (= total-domain
           (unmet (ladder-delta {:ladder-keys [:digital] :declared [:digital]
                                 :default? true :carried? false})))))
  (testing "no default to begin with -> nothing to carry"
    (is (empty? (unmet (ladder-delta {:ladder-keys [:digital] :declared [:digital]
                                      :default? false :carried? false}))))))

(deftest an-unmeasurable-rewrite-is-not-a-satisfied-one
  (testing "no rewrite at all -> no domain to preserve"
    (is (empty? (unmet (ladder-delta {:ladder-keys [] :declared []
                                      :rewrites? false :harvest? false})))))
  (testing "a rewrite ran but recorded no harvest -> refused, not waved through"
    (is (= total-domain
           (unmet (ladder-delta {:ladder-keys [] :declared []
                                 :harvest? false}))))))

(defn- methods-src
  "A generated methods ns: one defmethod per [dispatch-key arg body]."
  [triples]
  (apply str "(ns acme.orders.methods\n  (:require [acme.orders.multi :as multi]))\n"
         (map (fn [[k arg body]]
                (str "\n(defmethod multi/route " k "\n  [" arg "]\n  " body ")\n"))
              triples)))

(deftest each-emitted-method-answers-what-its-ladder-branch-answered
  (let [faithful {:ladder-keys [:digital :gift] :declared [:digital :gift]
                  :default? false :carried? false}]
    (testing "every method carries its OWN branch's body -> satisfied"
      (is (empty? (unmet (ladder-delta
                          (assoc faithful :methods-src
                                 (methods-src [[:digital "order" "(ship order :digital)"]
                                               [:gift "order" "(ship   order\n :gift)"]])))))))
    (testing "every branch is ANSWERED but :gift carries :digital's body -> refused"
      (is (= total-domain
             (unmet (ladder-delta
                     (assoc faithful :methods-src
                            (methods-src [[:digital "order" "(ship order :gift)"]
                                          [:gift "order" "(ship order :digital)"]])))))))
    (testing "a body equal modulo the subject-arg rename is still faithful"
      (is (empty? (unmet (ladder-delta
                          (assoc faithful :methods-src
                                 (methods-src [[:digital "o" "(ship o :digital)"]
                                               [:gift "o" "(ship o :gift)"]])))))))
    (testing "renaming the subject is not licence to rename something else"
      (is (= total-domain
             (unmet (ladder-delta
                     (assoc faithful :methods-src
                            (methods-src [[:digital "o" "(ship order :digital)"]
                                          [:gift "o" "(ship o :gift)"]]))))))))
  (testing "a declared key with no ladder branch must answer the ladder's DEFAULT"
    (let [d {:ladder-keys [:digital] :declared [:digital :service]
             :default? true :carried? true}]
      (is (empty? (unmet (ladder-delta
                          (assoc d :methods-src
                                 (methods-src [[:digital "order" "(ship order :digital)"]
                                               [:service "order" "(ship order :fallback)"]]))))))
      (is (= total-domain
             (unmet (ladder-delta
                     (assoc d :methods-src
                            (methods-src [[:digital "order" "(ship order :digital)"]
                                          [:service "order" "(ship order :digital)"]]))))))))
  (testing "methods were emitted but the harvest kept no branch bodies -> unmeasured, refused"
    (is (= total-domain
           (unmet (ladder-delta {:ladder-keys [:digital] :declared [:digital]
                                 :bodies? false
                                 :methods-src (methods-src [[:digital "order" "(ship order :digital)"]])}))))))

(defn- fallback-src
  "A generated methods ns that also carries the emitted ::unhandled fallback
   method, so a test can make the fallback answer the ladder's default or not."
  [fallback-body triples]
  (str (methods-src triples)
       "\n(defmethod multi/route :?_current-ns_?/unhandled\n  [order]\n  " fallback-body ")\n"))

(deftest the-emitted-fallback-answers-the-ladders-default
  (testing "the fallback carries the ladder's own default verbatim -> satisfied"
    (let [d {:ladder-keys [:digital] :declared [:digital]
             :default? true :carried? true}]
      (is (empty? (unmet (ladder-delta
                          (assoc d :methods-src
                                 (fallback-src "(ship order :fallback)"
                                               [[:digital "order" "(ship order :digital)"]]))))))))
  (testing "the fallback answers a REAL branch instead of the default -> refused"
    (let [d {:ladder-keys [:digital] :declared [:digital]
             :default? true :carried? true}]
      (is (= total-domain
             (unmet (ladder-delta
                     (assoc d :methods-src
                            (fallback-src "(ship order :digital)"
                                          [[:digital "order" "(ship order :digital)"]]))))))))
  (testing "the fallback stayed an error channel on a ladder whose default answered -> refused"
    (let [d {:ladder-keys [:digital] :declared [:digital]
             :default? true :carried? true}]
      (is (= total-domain
             (unmet (ladder-delta
                     (assoc d :methods-src
                            (fallback-src "(r/err :unhandled {})"
                                          [[:digital "order" "(ship order :digital)"]])))))))))

(deftest a-method-the-law-cannot-read-is-not-faithful-by-default
  (testing "a method with a destructuring arg is no comparison the law can make -> refused"
    (is (= total-domain
           (unmet (ladder-delta
                   {:ladder-keys [:digital] :declared [:digital]
                    :default? false :carried? false
                    :methods-src (methods-src [[:digital "{:keys [x]}" ":wrong"]])})))))
  (testing "a method with no recognized body at all -> refused, not vacuously faithful"
    (is (= total-domain
           (unmet (ladder-delta
                   {:ladder-keys [:digital] :declared [:digital]
                    :default? false :carried? false
                    :methods-src "(ns acme.orders.methods)\n(defmethod multi/route :digital [a b] :wrong)\n"})))))
  (testing "a declared variant with NO emitted method at all -> refused"
    (is (= total-domain
           (unmet (ladder-delta
                   {:ladder-keys [:digital :gift] :declared [:digital :gift]
                    :default? false :carried? false
                    :methods-src (methods-src [[:digital "order" "(ship order :digital)"]
                                               [:physical "order" "(ship order :physical)"]])}))))))

(deftest the-rename-is-a-binding-rename-not-a-textual-substitution
  (testing "a quoted symbol naming the ladder's arg is not the binding -> refused"
    (is (= total-domain
           (unmet (ladder-delta
                   {:ladder-keys [:digital] :declared [:digital]
                    :default? false :carried? false
                    :ladder-bodies {:digital "(tag (quote order))"}
                    :methods-src (methods-src [[:digital "o" "(tag (quote o))"]])})))
      "the emitted method renames `order` inside a QUOTE too"))
  (testing "the same quoted symbol on both sides is faithful"
    (is (empty? (unmet (ladder-delta
                        {:ladder-keys [:digital] :declared [:digital]
                         :default? false :carried? false
                         :ladder-bodies {:digital "(tag (quote order))"}
                         :methods-src (methods-src [[:digital "order" "(tag (quote order))"]])}))))))

(deftest every-shipped-formula-declares-only-registered-obligations
  (registry/load-edn-formulas!)
  (let [ids (registry/list-formulas)]
    (is (seq ids) "non-vacuity: some formula must be loaded")
    (doseq [id ids
            :let [f (registry/get-formula id)]]
      (is (empty? (flaws/unregistered (:obligations f)))
          (str id " declares an obligation no law family registers")))))
