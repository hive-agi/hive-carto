(ns hive-carto.mangle.carto-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.mangle.carto :as carto]
            [hive-carto.mangle.kernel-fixtures :as fixtures]))

(defn- carto-facts []
  (-> fixtures/base-request
      (dissoc :kernel/portable-qns)
      (assoc :carto/effect-map {}
             :carto/interop-map {})))

(deftest portability-is-derived-through-cartos-frontier
  (is (= :ready (:mangle/status (carto/plan (carto-facts)))))
  (testing "one effect taints its callers through the kernel closure"
    (let [result (carto/plan
                  (assoc (carto-facts)
                         :carto/effect-map {"secret.kernel/c" #{:io}}))]
      (is (= :refused (:mangle/status result)))
      (is (= :kernel/nonportable
             (get-in result [:mangle/issues 0 :issue/type])))
      (is (= ["secret.kernel/a" "secret.kernel/b" "secret.kernel/c"]
             (get-in result [:mangle/issues 0 :issue/qns]))))))

(deftest host-interop-is-also-a-hard-refusal
  (let [result (carto/plan
                (assoc (carto-facts)
                       :carto/interop-map
                       {"secret.kernel/d" {:interop #{:java-interop}}}))]
    (is (= :refused (:mangle/status result)))
    (is (= ["secret.kernel/a" "secret.kernel/b" "secret.kernel/c"
            "secret.kernel/d"]
           (get-in result [:mangle/issues 0 :issue/qns])))))

(deftest complete-permutation-rewrites-each-form-once
  (let [mangle-plan (carto/plan (carto-facts))
        forms {"secret.kernel/a"
               "(defn- a [x] (b x))"
               "secret.kernel/b"
               "(defn- b [x] (c x))"
               "public.api/run"
               "(defn run [x] (secret.kernel/a x)) ; a stays prose"}
        ops (carto/replacement-ops forms mangle-plan)
        by-qn (into {} (map (juxt :qn :new-body)) ops)
        names (:mangle/rename-map mangle-plan)]
    (is (= (set (keys forms)) (set (keys by-qn))))
    (is (re-find (re-pattern (get names "secret.kernel/a"))
                 (get by-qn "secret.kernel/a")))
    (is (re-find (re-pattern (get names "secret.kernel/b"))
                 (get by-qn "secret.kernel/a"))
        "a caller touched by two renames retains both edits")
    (is (re-find (re-pattern (str "secret\\.kernel/"
                                  (get names "secret.kernel/a")))
                 (get by-qn "public.api/run")))
    (is (.endsWith ^String (get by-qn "public.api/run") "; a stays prose")
        "Carto's zipper edits symbols, not comments")))

(deftest refused-plans-cannot-produce-refactor-operations
  (is (thrown-with-msg?
       clojure.lang.ExceptionInfo
       #"refused mangle plan"
       (carto/replacement-ops
        {}
        (carto/plan (update (carto-facts) :kernel/private-qns
                            disj "secret.kernel/a"))))))

(deftest preparation-resolves-kernel-and-callers-for-one-atomic-iso-gated-tx
  (let [calls (atom [])
        facts (assoc (carto-facts) :scope "fixture-project")
        source {"secret.kernel/a" "(defn- a [x] (b x))"
                "secret.kernel/b" "(defn- b [x] (c x))"
                "secret.kernel/c" "(defn- c [x] (d x))"
                "secret.kernel/d" "(defn- d [x] x)"
                "public.api/run" "(defn run [x] (secret.kernel/a x))"}
        result (carto/prepare-refactor
                facts
                {:callers (fn [{:keys [qn scope]}]
                            (swap! calls conj [qn scope])
                            (if (= qn "secret.kernel/a")
                              [{:qn "public.api/run"}]
                              []))
                 :resolve (fn [qn scope]
                            (is (= "fixture-project" scope))
                            (when-let [form-text (get source qn)]
                              {:form-text form-text}))})
        params (:refactor/params result)]
    (is (= (count (:kernel/qns facts)) (count @calls)))
    (is (= (set (keys source)) (set (map :qn (:ops params)))))
    (is (= true (:verify-load? params)))
    (is (= true (:rollback-on-load-fail? params)))
    (is (not (contains? params :root)))
    (is (= :carto/refactor-tx-isomorphism
           (get-in result [:mangle/plan :mangle/verification])))))

(deftest preparation-fails-closed-before-ops-when-carto-cannot-resolve-a-form
  (is (thrown-with-msg?
       clojure.lang.ExceptionInfo
       #"resolve every affected"
       (carto/prepare-refactor
        (assoc (carto-facts) :scope "fixture-project")
        {:callers (constantly [])
         :resolve (fn [qn _]
                    (when-not (= qn "secret.kernel/c")
                      {:form-text "(defn- placeholder [])"}))}))))
