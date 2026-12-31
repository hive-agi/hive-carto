;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.verdict-cache-test
  "Facets for the plan -> commit verdict cache.

   The cache is a process atom; each test starts from `clear!`. The TTL is
   the dynamic `*ttl-ms*`, so expiry is driven by binding it, not by waiting
   or by redefining the clock."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.test.check.generators :as gen]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.artisan.action-algebra.verdict-cache :as vc]
            [hive-carto.test-support.contract-io :as cio]))

(use-fixtures :each (fn [t] (vc/clear!) (try (t) (finally (vc/clear!)))))

;; THEOREM: the precondition hash is nil exactly for nil, and a pure function
;; of the value otherwise.
(hst/deftrifecta-from-schema hash-content-is-nil-safe-and-stable
  vc/hash-content
  {:in  [:cat [:and {:gen/gen (gen/one-of [(gen/return nil)
                                           (gen/elements ["(defn f [] 1)" "(defn f [] 2)" ""])
                                           gen/small-integer])}
               :any]]
   :out (cio/out #'vc/hash-content)
   :rel (fn [[s] out]
          (if (nil? s) (nil? out) (= out (hash s))))
   :golden-path "test/golden/action-algebra/verdict-cache-hash.edn"
   :n-cases 6
   :num-tests 100})

(def ^:private gen-commit-id (gen/elements [nil "c1" "c2"]))

(def ^:private gen-redeem
  "A verdict id that is either live (just put!) or unknown, and a commit-id.
   The id is minted inside the generator so consume! sees a real entry."
  (gen/fmap (fn [[live? cid]]
              [(if live? (vc/put! {:patch :p} {"a/f" 1}) "no-such-verdict") cid])
            (gen/tuple gen/boolean gen-commit-id)))

;; THEOREM: an unknown id is expired; the FIRST redeem of a live id consumes
;; it with the given commit-id, and a second redeem answers that first id.
(hst/deftrifecta-from-schema consume-is-single-shot
  vc/consume!
  {:in  [:cat {:gen/gen gen-redeem} [:maybe vc/VerdictId] [:maybe :string]]
   :out (cio/out #'vc/consume!)
   :rel (fn [[id cid] out]
          (if (= "no-such-verdict" id)
            (= {:error :verdict-expired} out)
            (and (or (= {:consumed cid} out)
                     ;; a shrink or the mutation facet may redeem the same id twice
                     (contains? out :already-consumed))
                 (let [again (vc/consume! id "other")]
                   (if (some? (or (:consumed out) (:already-consumed out)))
                     (= {:already-consumed (or (:already-consumed out) cid)} again)
                     ;; consuming with a nil commit-id leaves the entry unconsumed
                     (= {:consumed "other"} again))))))
   :num-tests 100})

(deftest put-fetch-roundtrip-carries-extra
  (let [id (vc/put! {:patch :p} {"a/f" 7} {:commit-ctx {:scope "/s"}})
        e  (vc/fetch id)]
    (is (string? id))
    (is (= {:patch :p} (:verdict e)))
    (is (= {"a/f" 7} (:preconditions e)))
    (is (= {:scope "/s"} (:commit-ctx e)))
    (is (nil? (:consumed-commit-id e)))))

(deftest expired-entries-are-evicted-loudly
  (let [id (vc/put! {:patch :p} {})]
    (testing "a negative TTL expires every entry"
      (binding [vc/*ttl-ms* -1]
        (is (nil? (vc/fetch id)) "fetch evicts an expired entry")
        (is (= {:error :verdict-expired} (vc/consume! id "c1")))))
    (vc/put! {:patch :a} {})
    (vc/put! {:patch :b} {})
    (binding [vc/*ttl-ms* -1]
      (is (= 2 (vc/sweep-expired!))))
    (is (zero? (vc/sweep-expired!)))
    (is (= {} (vc/clear!)))))

(deftest-golden redeem-lifecycle
  "test/golden/action-algebra/verdict-cache-lifecycle.edn"
  (let [id (vc/put! {:patch :p} {"a/f" 1})]
    {:first   (vc/consume! id "c1")
     :second  (vc/consume! id "c2")
     :entry   (dissoc (vc/fetch id) :created-at)
     :unknown (vc/consume! "nope" "c3")
     :fetch-unknown (vc/fetch "nope")}))
