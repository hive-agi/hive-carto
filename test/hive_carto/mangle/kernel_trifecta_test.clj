(ns hive-carto.mangle.kernel-trifecta-test
  "Schema, property, mutation, golden, and JVM/CLJS parity contract."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.mangle.kernel :as kernel]
            [hive-carto.mangle.kernel-fixtures :as fixtures]
            [hive-schemas.test :as hst]
            [hive-test.trifecta :refer [deftrifecta]]
            [malli.core :as m]))

(hst/deftrifecta-from-schema mangle-request-value
  clojure.core/identity
  {:in kernel/Request :out kernel/Request :rel = :mutation true :num-tests 80})

(hst/deftrifecta-from-schema ready-plan-value
  clojure.core/identity
  {:in kernel/ReadyPlan :out kernel/ReadyPlan :rel = :mutation true :num-tests 80})

(def cases
  {:ready fixtures/base-request
   :other-customer (assoc fixtures/base-request :mint/customer-id "globex")
   :public-symbol (update fixtures/base-request :kernel/private-qns
                          disj "secret.kernel/a")
   :nonportable (update fixtures/base-request :kernel/portable-qns
                        disj "secret.kernel/c")
   :open-callee (assoc-in fixtures/base-request
                          [:kernel/callee-idx "secret.kernel/d"]
                          #{"public.api/run"})
   :empty (assoc fixtures/base-request :kernel/qns #{})})

(defn summarize [result]
  (if (= :ready (:mangle/status result))
    (select-keys result [:mangle/status :mangle/customer-tag
                         :mangle/rename-map :mangle/isomorphic?])
    result))

(def nonblank-string
  (gen/such-that (complement str/blank?) gen/string-alphanumeric 100))

(def request-gen
  (gen/let [customer nonblank-string
            coordinate nonblank-string
            version nonblank-string
            server-key nonblank-string]
    (assoc fixtures/base-request
           :mint/customer-id customer
           :mint/coordinate coordinate
           :mint/version version
           :mint/server-key server-key)))

(defn ready-invariants? [result]
  (and (m/validate kernel/ReadyPlan result)
       (= (count (:mangle/rename-map result))
          (count (:mangle/operations result))
          (count (:mangle/support-map result)))
       (= (count (:mangle/rename-map result))
          (count (set (vals (:mangle/rename-map result)))))
       (every? #(str/includes? % (:mangle/customer-tag result))
               (vals (:mangle/rename-map result)))
       (= (set (keys (:mangle/rename-map result)))
          (set (map :qn (:mangle/operations result))))
       (= (set (vals (:mangle/rename-map result)))
          (set (map :new-name (:mangle/operations result))))))

(deftrifecta closed-kernel-mangle-contract
  hive-carto.mangle.kernel/plan
  {:golden-path "test/golden/mangle/closed-kernel.edn"
   :cases cases
   :xf summarize
   :gen request-gen
   :pred ready-invariants?
   :property-type :pred
   :num-tests 160
   :mutations
   [["drop-operation"
     (fn [request]
       (update (kernel/plan request) :mangle/operations pop))]
    ["duplicate-name"
     (fn [request]
       (let [result (kernel/plan request)
             same-name (first (vals (:mangle/rename-map result)))]
         (assoc result :mangle/rename-map
                (zipmap (keys (:mangle/rename-map result))
                        (repeat same-name)))))]
    ["fabricate-nonisomorphism"
     (fn [request]
       (assoc (kernel/plan request) :mangle/isomorphic? false))]
    ["bypass-carto-iso-gate"
     (fn [request]
       (assoc (kernel/plan request) :mangle/verification :none))]]})

(deftest customer-keyed-permutation-is-deterministic-and-attributable
  (let [acme (kernel/plan fixtures/base-request)
        acme-again (kernel/plan fixtures/base-request)
        globex (kernel/plan (assoc fixtures/base-request
                                  :mint/customer-id "globex"))]
    (is (= acme acme-again))
    (is (not= (:mangle/rename-map acme) (:mangle/rename-map globex)))
    (is (= (set (keys (:mangle/rename-map acme)))
           (set (vals (:mangle/support-map acme)))))
    (is (not (str/includes? (pr-str acme)
                            (:mint/server-key fixtures/base-request)))
        "server-only PRF key must never enter an artifact/support plan")))

(deftest standard-framing-vector-is-pinned
  (testing "both runtimes consume this exact framed HMAC byte vector"
    (is (= "3041637bc2a655e2419e926163887bfd4f94862f915bf09c8032c17c49342bd3"
           fixtures/hmac-vector))))
