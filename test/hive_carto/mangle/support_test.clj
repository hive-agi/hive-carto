(ns hive-carto.mangle.support-test
  "Pure support-record contract: exact de-mangling, refusals, customer
   isolation, unknown preservation and key non-disclosure.

   Frames are supplied symbols; nothing here claims to parse every JVM
   stack-frame encoding."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-carto.mangle.kernel :as kernel]
            [hive-carto.mangle.kernel-fixtures :as fixtures]
            [hive-carto.mangle.support :as support]
            [malli.core :as m]))

(def acme-digest
  (str/join (repeat 64 "a")))

(def globex-digest
  (str/join (repeat 64 "b")))

(def globex-request
  (assoc fixtures/base-request :mint/customer-id "globex"))

(defn- acme-record []
  (support/support-record fixtures/base-plan
                          "acme" "io.github.hive-agi:hive-carto" "0.5.2"
                          acme-digest))

(defn- globex-record []
  (support/support-record (kernel/plan globex-request)
                          "globex" "io.github.hive-agi:hive-carto" "0.5.2"
                          globex-digest))

(defn- mangled-for [record canonical]
  (->> (:support/inverse-map record)
       (keep (fn [[mangled canon]] (when (= canon canonical) mangled)))
       first))

;; ---------------------------------------------------------------------------
;; the record itself

(deftest a-ready-plan-yields-a-keyed-record-over-its-own-inverse-map
  (let [record (acme-record)
        plan fixtures/base-plan]
    (is (= :ready (:support/status record)))
    (is (m/validate support/Record record))
    (is (= (:mangle/support-map plan) (:support/inverse-map record)))
    (is (= (count (:mangle/support-map plan)) (:support/entry-count record)))
    (is (= (:mangle/customer-tag plan) (:support/customer-tag record)))
    (is (= :carto/refactor-tx-isomorphism (:support/source-verification record)))
    (is (= {:support/customer-id "acme"
            :support/coordinate "io.github.hive-agi:hive-carto"
            :support/version "0.5.2"
            :support/artifact-digest acme-digest}
           (:support/key record)))
    (testing "the record is a deterministic function of the plan and key"
      (is (= record (acme-record))))
    (testing "every mangled name in the record resolves back to its canonical"
      (doseq [[mangled canonical] (:support/inverse-map record)]
        (is (= {:support/status :resolved
                :symbol mangled
                :entry/canonical canonical}
               (support/demangle record {:symbol mangled})))))))

(deftest the-record-schema-is-closed-so-it-cannot-carry-a-server-key
  (let [record (acme-record)]
    (testing "no server key, in the value or in its printed form"
      (is (not (str/includes? (pr-str record)
                              (:mint/server-key fixtures/base-request))))
      (is (not (contains? record :mint/server-key))))
    (testing "an extra field — a key included — is a schema failure"
      (is (not (m/validate support/Record
                           (assoc record :mint/server-key "leak"))))
      (is (not (m/validate support/Record
                           (update record :support/key
                                   assoc :mint/server-key "leak")))))))

(deftest lookup-is-exact-on-every-component-of-the-key
  (let [index (support/index-records [(acme-record) (globex-record)])
        k (:support/key (acme-record))]
    (is (= (acme-record) (support/lookup-record index k)))
    (testing "a different artifact digest is a different record, not a hit"
      (is (nil? (support/lookup-record
                 index (assoc k :support/artifact-digest globex-digest)))))
    (testing "a different customer, coordinate or version is not a hit"
      (is (nil? (support/lookup-record
                 index (assoc k :support/customer-id "globex"))))
      (is (nil? (support/lookup-record index (assoc k :support/version "0.5.3"))))
      (is (nil? (support/lookup-record index (assoc k :support/coordinate "x/y")))))
    (testing "a malformed key is never a lookup key"
      (is (nil? (support/lookup-record index {:support/customer-id "acme"})))
      (is (nil? (support/lookup-record index (assoc k :support/artifact-digest "nope")))))))

(deftest index-refuses-conflicting-and-malformed-records
  (let [acme (acme-record)
        rival (assoc acme :support/customer-tag "deadbeefdead")
        index (support/index-records [acme rival {:support/status :refused}])]
    (is (= 0 (count (:index/by-key index))))
    (is (= [(:support/key acme)] (:index/conflicts index)))
    (is (= 1 (:index/rejected index)))))

;; ---------------------------------------------------------------------------
;; unknown preservation, isolation, staleness

(deftest unknown-symbols-are-preserved-verbatim
  (let [record (acme-record)]
    (testing "a caller symbol outside the kernel is unknown, not dropped"
      (is (= {:support/status :unknown :symbol "public.api/run"}
             (support/demangle record {:symbol "public.api/run"}))))
    (testing "a same-namespace symbol that was never minted is unknown"
      (is (= {:support/status :unknown
              :symbol "secret.kernel/never-minted"}
             (support/demangle record {:symbol "secret.kernel/never-minted"}))))
    (testing "a frame that is not a qualified symbol is reported, not guessed"
      (let [frame "  at secret.kernel.k_96167e53b9a7_0002.invokeStatic(Unknown Source)"
            result (support/demangle record {:symbol frame})]
        (is (= :unknown (:support/status result)))
        (is (= frame (:symbol result)))
        (is (= :support/unqualified-frame
               (get-in result [:support/issues 0 :issue/type])))))))

(deftest customers-are-isolated-and-one-record-cannot-read-another
  (let [acme (acme-record)
        globex (globex-record)
        globex-symbol (mangled-for globex "secret.kernel/a")
        acme-symbol (mangled-for acme "secret.kernel/a")]
    (is (not= (:support/customer-tag acme) (:support/customer-tag globex)))
    (is (not= acme-symbol globex-symbol))
    (is (= "secret.kernel/a" (:entry/canonical
                              (support/demangle acme {:symbol acme-symbol}))))
    (testing "another customer's layout is refused, never resolved"
      (let [result (support/demangle acme {:symbol globex-symbol})]
        (is (= :foreign (:support/status result)))
        (is (= globex-symbol (:symbol result)))
        (is (= :support/foreign-customer-tag
               (get-in result [:support/issues 0 :issue/type])))))
    (testing "the same symbol resolves in its OWN record"
      (is (= "secret.kernel/a"
             (:entry/canonical (support/demangle globex {:symbol globex-symbol})))))))

(deftest a-query-bound-to-another-artifact-is-stale
  (let [record (acme-record)
        symbol (mangled-for record "secret.kernel/a")]
    (is (= :resolved (:support/status (support/demangle
                                       record {:symbol symbol
                                               :artifact-digest acme-digest}))))
    (let [result (support/demangle record {:symbol symbol
                                           :artifact-digest globex-digest})]
      (is (= :stale (:support/status result)))
      (is (= symbol (:symbol result)))
      (is (not (contains? result :entry/canonical)))
      (is (= :support/stale-artifact
             (get-in result [:support/issues 0 :issue/type]))))))

(deftest a-refused-record-answers-refused-with-its-own-issues
  (let [refused {:support/status :refused
                 :support/issues [{:issue/type :support/malformed-key}]}]
    (is (= :refused (:support/status (support/demangle refused {:symbol "a/b"}))))
    (is (= [{:issue/type :support/malformed-key}]
           (:support/issues (support/demangle refused {:symbol "a/b"}))))
    (is (= :refused (:support/status (support/demangle
                                      {:support/status :refused}
                                      {:symbol "a/b"}))))
    (is (= :support/malformed-record
           (get-in (support/demangle {:support/status :refused} {:symbol "a/b"})
                   [:support/issues 0 :issue/type])))))

;; ---------------------------------------------------------------------------
;; refusals at construction

(defn- malformed? [record]
  (and (= :refused (:support/status record))
       (m/validate support/Refused record)
       (seq (:support/issues record))))

(defn- issue-types [record]
  (mapv :issue/type (:support/issues record)))

(deftest a-non-ready-plan-is-refused
  (testing "a refused kernel plan"
    (let [public (update fixtures/base-request :kernel/private-qns
                         disj "secret.kernel/a")
          record (support/support-record (kernel/plan public)
                                         "acme" "io.github.hive-agi:hive-carto"
                                         "0.5.2" acme-digest)]
      (is (malformed? record))
      (is (= [:support/not-ready-plan] (issue-types record)))))
  (testing "a plan that claims to bypass the carto iso gate"
    (is (= [:support/unverified-plan]
           (issue-types (support/support-record
                         (assoc fixtures/base-plan
                                :mangle/verification :none)
                         "acme" "io.github.hive-agi:hive-carto" "0.5.2"
                         acme-digest)))))
  (testing "a plan that is not isomorphic"
    (is (= [:support/unverified-plan]
           (issue-types (support/support-record
                         (assoc fixtures/base-plan :mangle/isomorphic? false)
                         "acme" "io.github.hive-agi:hive-carto" "0.5.2"
                         acme-digest))))))

(deftest a-malformed-key-is-refused
  (let [plan fixtures/base-plan]
    (doseq [key-map [{:support/customer-id "acme"
                      :support/coordinate "io.github.hive-agi:hive-carto"
                      :support/version "0.5.2"
                      :support/artifact-digest "not-a-digest"}
                     {:support/customer-id ""
                      :support/coordinate "io.github.hive-agi:hive-carto"
                      :support/version "0.5.2"
                      :support/artifact-digest acme-digest}
                     {:support/customer-id "acme"
                      :support/coordinate "io.github.hive-agi:hive-carto"
                      :support/version "0.5.2"}]]
      (let [record (support/support-record plan key-map)]
        (is (malformed? record))
        (is (= [:support/malformed-key] (issue-types record)))))))

(deftest an-ambiguous-inverse-map-is-refused
  (testing "one mangled name claimed by two canonical symbols"
    (let [symbol (mangled-for (acme-record) "secret.kernel/a")
          record (support/support-record
                  (assoc fixtures/base-plan
                         :mangle/support-map
                         (assoc (:mangle/support-map fixtures/base-plan)
                                symbol "secret.kernel/b"))
                  "acme" "io.github.hive-agi:hive-carto" "0.5.2" acme-digest)]
      (is (malformed? record))
      (is (some #{:support/ambiguous-map} (issue-types record)))))
  (testing "two mangled names claimed by one canonical symbol"
    (let [record (support/support-record
                  (assoc fixtures/base-plan
                         :mangle/support-map
                         {"secret.kernel/k_96167e53b9a7_0002" "secret.kernel/a"
                          "secret.kernel/k_96167e53b9a7_0003" "secret.kernel/a"})
                  "acme" "io.github.hive-agi:hive-carto" "0.5.2" acme-digest)]
      (is (malformed? record))
      (is (some #{:support/ambiguous-map} (issue-types record))))))

(deftest a-map-from-another-customer-or-another-shape-is-refused
  (testing "a mangled name carrying a foreign customer tag"
    (let [record (support/support-record
                  (assoc fixtures/base-plan
                         :mangle/support-map
                         {"secret.kernel/k_deadbeefdead_0001" "secret.kernel/a"})
                  "acme" "io.github.hive-agi:hive-carto" "0.5.2" acme-digest)]
      (is (malformed? record))
      (is (= [:support/foreign-tag] (issue-types record)))
      (is (= ["secret.kernel/k_deadbeefdead_0001"]
             (get-in record [:support/issues 0 :issue/symbols])))))
  (testing "a mangled name whose namespace drifted from its canonical"
    (let [record (support/support-record
                  (assoc fixtures/base-plan
                         :mangle/support-map
                         {"other.ns/k_96167e53b9a7_0001" "secret.kernel/a"})
                  "acme" "io.github.hive-agi:hive-carto" "0.5.2" acme-digest)]
      (is (malformed? record))
      (is (= [:support/malformed-map] (issue-types record)))))
  (testing "an empty inverse map"
    (is (= [:support/empty-map]
           (issue-types (support/support-record
                         (assoc fixtures/base-plan :mangle/support-map {})
                         "acme" "io.github.hive-agi:hive-carto" "0.5.2"
                         acme-digest)))))
  (testing "an inverse map that is not the inverse of the rename map"
    (let [record (support/support-record
                  (assoc fixtures/base-plan
                         :mangle/support-map
                         (dissoc (:mangle/support-map fixtures/base-plan)
                                 "secret.kernel/k_96167e53b9a7_0001"))
                  "acme" "io.github.hive-agi:hive-carto" "0.5.2" acme-digest)]
      (is (malformed? record))
      (is (= [:support/inconsistent-plan] (issue-types record))))))

;; ---------------------------------------------------------------------------
;; supplied frames

(deftest supplied-frames-resolve-exactly-and-preserve-the-rest
  (let [record (acme-record)
        mangled (mangled-for record "secret.kernel/b")
        globex-symbol (mangled-for (globex-record) "secret.kernel/b")
        result (support/demangle-frames
                record
                {:frames [mangled
                          "public.api/run"
                          "  at secret.kernel.k_96167e53b9a7_0002.invoke(Unknown Source)"
                          globex-symbol
                          {:frame/symbol mangled}]})]
    (is (= :ok (:support/status result)))
    (is (= 5 (:frame-count result)))
    (is (= {:resolved 2 :unknown 2 :foreign 1 :stale 0 :refused 0}
           (:frames/summary result)))
    (is (= ["public.api/run"
            "  at secret.kernel.k_96167e53b9a7_0002.invoke(Unknown Source)"]
           (:symbols/unresolved result)))
    (is (= ["secret.kernel/b" "secret.kernel/b"]
           (->> (:frames result)
                (filter #(= :resolved (:support/status %)))
                (map :entry/canonical))))
    (testing "the frame map form is read from :frame/symbol"
      (is (= {:support/status :resolved
              :symbol mangled
              :entry/canonical "secret.kernel/b"}
             (last (:frames result)))))))

(deftest frames-bound-to-another-artifact-are-stale-and-preserved
  (let [record (acme-record)
        result (support/demangle-frames record
                                        {:frames [(mangled-for record "secret.kernel/a")]
                                         :artifact-digest globex-digest})]
    (is (= {:resolved 0 :unknown 0 :foreign 0 :stale 1 :refused 0}
           (:frames/summary result)))
    (is (= [] (:symbols/unresolved result)))
    (is (= :stale (get-in result [:frames 0 :support/status])))))

(deftest a-refused-record-yields-no-frames
  (let [result (support/demangle-frames {:support/status :refused}
                                        {:frames ["a/b"]})]
    (is (= :refused (:support/status result)))
    (is (= [] (:frames result)))
    (is (= 1 (:frame-count result)))
    (is (= :support/malformed-record (get-in result [:support/issues 0 :issue/type])))))

;; ---------------------------------------------------------------------------
;; attribution

(deftest attribution-names-the-customer-or-admits-it-cannot
  (let [acme (acme-record)
        globex (globex-record)
        index (support/index-records [acme globex])]
    (testing "a mangled symbol names its customer"
      (is (= {:support/status :attributed
              :symbol (mangled-for acme "secret.kernel/c")
              :support/customer-id "acme"
              :support/coordinate "io.github.hive-agi:hive-carto"
              :support/version "0.5.2"
              :support/artifact-digest acme-digest}
             (support/attribute index {:symbol (mangled-for acme "secret.kernel/c")})))
      (is (= "globex" (:support/customer-id
                       (support/attribute index
                                          {:symbol (mangled-for globex "secret.kernel/d")})))))
    (testing "a symbol no record owns is unattributed"
      (is (= {:support/status :unattributed :symbol "public.api/run"}
             (support/attribute index {:symbol "public.api/run"})))
      (is (= :unattributed (:support/status
                            (support/attribute index
                                               {:symbol "secret.kernel/k_ffffffffffff_0000"})))))
    (testing "two artifacts of one customer that both carry the symbol are ambiguous"
      (let [second-artifact (support/support-record
                             fixtures/base-plan
                             "acme" "io.github.hive-agi:hive-carto" "0.5.2"
                             globex-digest)
            both (support/index-records [acme second-artifact])
            symbol (mangled-for acme "secret.kernel/a")
            result (support/attribute both {:symbol symbol})]
        (is (= :ambiguous (:support/status result)))
        (is (= symbol (:symbol result)))
        (is (= 2 (count (:support/matches result))))))
    (testing "binding the query to one digest disambiguates it"
      (let [second-artifact (support/support-record
                             fixtures/base-plan
                             "acme" "io.github.hive-agi:hive-carto" "0.5.2"
                             globex-digest)
            both (support/index-records [acme second-artifact])
            result (support/attribute both
                                      {:symbol (mangled-for acme "secret.kernel/a")
                                       :artifact-digest globex-digest})]
        (is (= :attributed (:support/status result)))
        (is (= globex-digest (:support/artifact-digest result)))))))

;; ---------------------------------------------------------------------------
;; property: two customers, exact round trip, unknown preserved

(def nonblank-string
  (gen/such-that (complement str/blank?) gen/string-alphanumeric 100))

(def two-customer-request-gen
  (gen/let [acme-id nonblank-string
            globex-id (gen/such-that #(not= % acme-id) nonblank-string 100)
            acme-version nonblank-string
            globex-version nonblank-string]
    {:acme (assoc fixtures/base-request
                  :mint/customer-id acme-id
                  :mint/version acme-version)
     :globex (assoc fixtures/base-request
                    :mint/customer-id globex-id
                    :mint/version globex-version)}))

(defspec two-customers-stay-separate-and-round-trip-exactly
  60
  (prop/for-all [{:keys [acme globex]} two-customer-request-gen]
    (let [acme-plan (kernel/plan acme)
          globex-plan (kernel/plan globex)
          acme-record (support/support-record
                       acme-plan (:mint/customer-id acme)
                       (:mint/coordinate acme) (:mint/version acme) acme-digest)
          globex-record (support/support-record
                         globex-plan (:mint/customer-id globex)
                         (:mint/coordinate globex) (:mint/version globex)
                         globex-digest)
          index (support/index-records [acme-record globex-record])]
      (and (= :ready (:support/status acme-record))
           (= :ready (:support/status globex-record))
           (m/validate support/Record acme-record)
           (m/validate support/Record globex-record)
           (not= (:support/customer-tag acme-record)
                 (:support/customer-tag globex-record))
           ;; every minted name round-trips exactly in its own record
           (every? (fn [[mangled canonical]]
                     (= canonical (:entry/canonical
                                   (support/demangle acme-record
                                                     {:symbol mangled}))))
                   (:support/inverse-map acme-record))
           ;; no cross-customer resolution, and unknown stays unknown
           (every? (fn [[mangled _]]
                     (= :foreign (:support/status
                                  (support/demangle acme-record
                                                    {:symbol mangled}))))
                   (:support/inverse-map globex-record))
           (= :unknown (:support/status
                        (support/demangle acme-record
                                          {:symbol "public.api/run"})))
           ;; the record never discloses the server key
           (not (str/includes? (pr-str acme-record)
                               (:mint/server-key acme)))
           (not (str/includes? (pr-str globex-record)
                               (:mint/server-key globex)))
           ;; every minted name is attributable to exactly one customer
           (= :attributed (:support/status
                           (support/attribute index
                                              {:symbol (mangled-for acme-record
                                                                    "secret.kernel/a")})))))))

(deftest the-support-map-never-copies-the-server-key-into-the-plan
  (testing "the plan the record is built from already keeps the key out"
    (is (not (str/includes? (pr-str fixtures/base-plan)
                            (:mint/server-key fixtures/base-request))))))
