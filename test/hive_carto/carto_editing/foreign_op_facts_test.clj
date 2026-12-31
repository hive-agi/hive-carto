;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.carto-editing.foreign-op-facts-test
  "Pure payloads of the foreign-tier operation facts: one check per gate, and
   terminal facts that carry the diff, the forms and the iso counts."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.carto-editing.foreign-op-facts :as sut]
            [hive-carto.carto-editing.operation-events :as ops]
            [hive-test.trifecta :as trifecta]
            [clojure.string :as str]))

(def ^:private reports
  {:clean       {:ok? true
                 :check {:ok true :runs [{:gate "gofmt" :ok true} {:gate "go build" :ok true}]}
                 :iso {:added [] :removed []}}
   :check-fails {:ok? false :rolled-back? true :gate :check
                 :check {:ok false :runs [{:gate "gofmt" :ok true} {:gate "go vet" :ok false}]}}
   :iso-fails   {:ok? false :rolled-back? true :gate :iso
                 :check {:ok true :runs [{:gate "go build" :ok true}]}}
   :skipped     {:ok? true :check {:skipped :no-check-entry} :iso {:skipped :no-index-before}}
   :write-fails {:ok? false :error "write failed: boom" :rolled-back? false}})

(defn verification-contract
  [k]
  (select-keys (sut/verification (get reports k)) [:status :checks]))

(trifecta/deftrifecta verification-has-one-check-per-gate
  hive-carto.carto-editing.foreign-op-facts-test/verification-contract
  {:cases {:clean       :clean
           :check-fails :check-fails
           :iso-fails   :iso-fails
           :skipped     :skipped
           :write-fails :write-fails}
   :golden-path "test/golden/carto-editing/foreign-op-verification.edn"
   :gen (gen/elements (keys reports))
   :pred (fn [{:keys [status checks]}]
           (and (#{:passed :failed :not-run} status)
                (seq checks)
                (= (= :failed status)
                   (boolean (some #(= :failed (:status %)) checks)))))
   :property-type :pred
   :num-tests 30
   :mutations [["failure-ignored"
                (fn [_] {:status :passed :checks [{:id "go vet" :status :failed}]})]
               ["no-checks"
                (fn [_] {:status :not-run :checks []})]]})

(def ^:private originals {"/r/a.go" "package a\n\nfunc One() {}\n"})
(def ^:private plan
  {:files {"/r/a.go" "package a\n\nfunc One() { println() }\n"}
   :ops [{:op :write-form :qn "a/One" :file "/r/a.go" :replaced-lines 1 :rendered? true}]})

(deftest intent-lists-paths-forms-and-per-op-rows
  (let [intent (sut/intent-payload plan nil)]
    (is (= ["/r/a.go"] (:paths intent)))
    (is (= ["a/One"] (:forms intent)))
    (is (= [{:op :write-form :qn "a/One" :file "/r/a.go" :replaced-lines 1}] (:ops intent))))
  (testing "explicit forms win for transactions whose ops carry no qn"
    (is (= ["x"] (:forms (sut/intent-payload plan ["x"]))))))

(deftest a-success-closes-with-the-diff-and-the-verification
  (let [ctx (ops/operation-context {:scope "s" :command "refactor-tx"})
        [[event payload] & more] (sut/closing-facts
                                  ctx {:report (:clean reports) :plan plan :originals originals
                                       :intent (sut/intent-payload plan nil)})]
    (is (empty? more))
    (is (= ops/completed-event event))
    (is (str/includes? (:diff payload) "+func One() { println() }"))
    (is (str/includes? (:diff payload) "-func One() {}"))
    (is (= [{:path "/r/a.go" :change :modify}] (:file-deltas payload)))
    (is (= ["a/One"] (:forms payload)))
    (is (= {:added [] :removed []} (:iso payload)))
    (is (= :passed (get-in payload [:verification :status])))
    (is (= ["gofmt" "go build" "iso"] (map :id (get-in payload [:verification :checks]))))))

(deftest a-rolled-back-failure-emits-failed-then-rolled-back-without-a-diff
  (let [ctx (ops/operation-context {:scope "s" :command "refactor-tx"})
        facts (sut/closing-facts ctx {:report (:check-fails reports) :plan plan :originals originals
                                      :intent (sut/intent-payload plan nil)})]
    (is (= [ops/failed-event ops/rolled-back-event] (map first facts)))
    (is (= :failed (get-in (second (first facts)) [:verification :status])))
    (is (= :check (:gate (second (first facts)))))
    (is (nil? (:diff (second (first facts)))))
    (is (= ["a/One"] (:forms (second (second facts)))))))
