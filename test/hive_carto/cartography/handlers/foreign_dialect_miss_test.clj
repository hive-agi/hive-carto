(ns hive-carto.cartography.handlers.foreign-dialect-miss-test
  "A form that IS indexed, whose file IS on disk, and that this verb simply
   cannot parse, must not be reported as a typo or an unscanned scope.

   The resolver already emitted a typed miss tag for exactly this purpose; the
   read-form handler was dropping it, so every miss read the same."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [hive-carto.carto-editing.write-diff :as wd]
            [hive-carto.cartography.handlers.resolve-support :as rs]))

(defn- temp-file!
  "An existing file with `suffix`, deleted on JVM exit."
  [suffix]
  (doto (java.io.File/createTempFile "carto-tier" suffix)
    (.deleteOnExit)
    (spit "x")))

(deftest foreign-tier-file-reads-ownership-off-the-single-definition
  (let [foreign? #'wd/foreign-tier-file?]
    (testing "a Go source on disk belongs to the polyglot tier"
      (is (true? (foreign? (.getPath (temp-file! ".go"))))))

    (testing "a Clojure dialect on disk does NOT"
      (is (false? (foreign? (.getPath (temp-file! ".clj")))))
      (is (false? (foreign? (.getPath (temp-file! ".cljc"))))))

    (testing "a path that is not on disk is not foreign -- it is simply absent"
      (is (false? (foreign? "/nonexistent/thing.go"))))

    (testing "nil and blank are not foreign"
      (is (false? (foreign? nil)))
      (is (false? (foreign? ""))))

    (testing "an extensionless file is not foreign"
      (is (false? (foreign? (.getPath (temp-file! ""))))))))

(deftest a-tier-limit-is-not-reported-as-a-typo
  (let [msg (rs/miss-explanation
             "internal.domain.provider/HasCapability"
             "till-payment"
             {:resolved/miss :resolved/foreign-dialect
              :resolved/data {:qn   "internal.domain.provider/HasCapability"
                              :file "/repo/internal/domain/provider.go"
                              :lang "go"
                              :hint "indexed by the polyglot tier"}})]
    (testing "it says the entry IS indexed"
      (is (str/includes? msg "IS in the carto index")))

    (testing "it names the file and the language"
      (is (str/includes? msg "/repo/internal/domain/provider.go"))
      (is (str/includes? msg "go")))

    (testing "it points at the verbs that DO work on this tier"
      (is (str/includes? msg "carto definition"))
      (is (str/includes? msg "carto callers")))

    (testing "it does not send the caller to rescan or hunt a typo"
      (is (not (str/includes? msg "typo")))
      (is (not (str/includes? msg "was never scanned"))))))

(deftest a-writable-tier-is-not-reported-as-a-tier-limit
  (let [msg (rs/miss-explanation
             "internal.domain.provider/HasCapability"
             "till-payment"
             {:resolved/miss :resolved/foreign-dialect
              :resolved/data {:qn             "internal.domain.provider/HasCapability"
                              :file           "/repo/internal/domain/provider.go"
                              :lang           "go"
                              :tier-language  :go
                              :tier-writable? true}})]
    (testing "it does not deny a capability the host actually has"
      (is (not (str/includes? msg "TIER LIMIT"))))

    (testing "it says the tier can edit the file, and names the write verbs"
      (is (str/includes? msg "CAN edit this file"))
      (is (str/includes? msg "write-form"))
      (is (str/includes? msg "refactor-tx")))

    (testing "it names the remedy: resolve the qn under an explicit scope"
      (is (str/includes? msg ":scope")))

    (testing "it still does not send the caller hunting a typo"
      (is (not (str/includes? msg "typo"))))))

(deftest a-tier-that-cannot-edit-still-reports-a-tier-limit
  (let [msg (rs/miss-explanation
             "some.pkg/Thing" "some-scope"
             {:resolved/miss :resolved/foreign-dialect
              :resolved/data {:file           "/repo/thing.rb"
                              :lang           "rb"
                              :tier-writable? false}})]
    (testing "the refusal is kept where it is true, and says why"
      (is (str/includes? msg "TIER LIMIT"))
      (is (str/includes? msg "no mounted tier can edit it")))))

(deftest foreign-write-capability-defaults-closed-and-never-throws
  (let [cap #'wd/foreign-write-capability]
    (testing "a path no mounted tier claims is not writable"
      (is (= {:tier-language nil :tier-writable? false}
             (cap "/nonexistent/thing.xyzzy"))))

    (testing "nil and blank answer closed rather than throwing"
      (is (false? (:tier-writable? (cap nil))))
      (is (false? (:tier-writable? (cap "")))))))

(deftest a-genuine-miss-still-says-so
  (testing "an unindexed qn keeps the typo/rescan guidance"
    (let [msg (rs/miss-explanation
               "no.such.ns/nope" "some-scope"
               {:resolved/miss :resolved/qn-not-indexed
                :resolved/data {:hint "qn not in :carto KG"}})]
      (is (str/includes? msg "not in the carto index"))
      (is (str/includes? msg "typo"))
      (is (str/includes? msg "qn-not-indexed")))))
