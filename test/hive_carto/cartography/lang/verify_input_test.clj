(ns hive-carto.cartography.lang.verify-input-test
  "CARTO-STRUCTURAL-VERIFY-INPUT: the
   structural write path hands the tier's verifier the PRE-EDIT source, so an
   input that was already unclean reports :input-not-formatted? rather than a
   broken edit. raw-splice already does; write-form, insert and rename did not.

   The toy language: a source holding UGLY is not formatted. An input-aware
   verifier blames the input when the input already held UGLY."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.carto-editing.foreign-form :as ff]
            [hive-carto.cartography.lang.descriptor-tier :as dt]
            [hive-carto.cartography.lang.ports :as ports]
            [hive-carto.cartography.lang.stub-tier :as stub]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn- ugly? [s] (str/includes? (str s) "UGLY"))

(defn verify-1
  "A descriptor :verify entry that predates the input arity."
  [source]
  (if (ugly? source) {:error "not formatted" :reason :not-formatted} {:ok source}))

(defn verify-2
  "A descriptor :verify entry with the input arity."
  ([source] (verify-1 source))
  ([source {:keys [input]}]
   (cond
     (not (ugly? source)) {:ok source}
     (ugly? input)        {:error "the input was already unformatted"
                           :reason :input-not-formatted}
     :else                {:error "not formatted" :reason :not-formatted})))

(defn- descriptor-tier [verify-sym]
  (dt/->tier {:language :toy :extensions #{"toy"} :verify verify-sym}))

(def ^:private aware   (descriptor-tier `verify-2))
(def ^:private unaware (descriptor-tier `verify-1))

(defn- reason [tier source input]
  (:reason (ports/verify-source* tier source {:input input})))

(def ^:private cases
  {"aware-clean"           [:aware "decl a end" "decl a end"]
   "aware-input-unclean"   [:aware "UGLY decl a end" "UGLY"]
   "aware-edit-broke-it"   [:aware "UGLY decl a end" "decl a end"]
   "unaware-input-unclean" [:unaware "UGLY decl a end" "UGLY"]
   "unaware-clean"         [:unaware "decl a end" "UGLY"]})

(defn verdict-reason
  "Golden subject: the verify reason for [tier-key candidate input]."
  [tier-key source input]
  (reason (if (= :aware tier-key) aware unaware) source input))

(deftrifecta verify-input
  hive-carto.cartography.lang.verify-input-test/verdict-reason
  {:golden-path "test/golden/cartography/lang/verify-input.edn"
   :cases       cases
   :apply?      true
   :gen         (gen/elements (vals cases))
   :pred        #(contains? #{nil :input-not-formatted :not-formatted} %)
   :num-tests   50
   :mutations   [["input-ignored" (fn [t s _] (verdict-reason t s nil))]]})

(deftest a-tier-without-the-input-arity-still-verifies
  (testing "the old one-arity verifier is called, not refused"
    (is (= :not-formatted (reason unaware "UGLY" "UGLY")))
    (is (= "decl a end" (:ok (ports/verify-source* unaware "decl a end" {:input "x"})))))
  (testing "a record tier that never heard of the input arity"
    (is (= :parse-error (:reason (ports/verify-source* (stub/toy-tier) "BAD" {:input "BAD"}))))))

(defrecord AwareTier [inner]
  ports/ILangDialect
  (language [_] :toy)
  (claims-extension? [_ ext] (= "toy" ext))

  ports/ILangEdit
  (declaration-extent [_ source line opts]
    (ports/declaration-extent inner source line opts))
  (edit-declaration [_ op source line new-text opts]
    (ports/edit-declaration inner op source line new-text opts))
  (verify-source [_ source] (verify-1 source))

  ports/ILangVerifyInput
  (verify-source-input [_ source opts] (verify-2 source opts)))

(deftest the-structural-plan-reports-an-unclean-input
  (let [tier (->AwareTier (stub/toy-tier))]
    (testing "the input already held the problem: the input is named"
      (let [out (ff/plan tier :replace "UGLY a\n\ndecl b end\n" 3 nil "decl c end")]
        (is (string? (:error out)))
        (is (= :input-not-formatted (:reason out)))
        (is (true? (:input-not-formatted? out)))))
    (testing "an edit that introduces the problem is still the edit's fault"
      (let [out (ff/plan tier :replace "decl a end\n\ndecl b end\n" 3 nil "UGLY c")]
        (is (= :not-formatted (:reason out)))
        (is (not (:input-not-formatted? out)))))
    (testing "a clean edit verifies"
      (is (true? (:ok (ff/plan tier :replace "decl a end\n\ndecl b end\n" 3 nil "decl c end")))))))
