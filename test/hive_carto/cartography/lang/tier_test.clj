(ns hive-carto.cartography.lang.tier-test
  "Which tier owns a path, and the chain that decides.

   - Synth    : `extension` property from its own m/=> contract.
   - Golden   : the basename rule, including the dotted-directory trap.
   - Property : a Clojure path is never foreign, whatever the chain holds."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-schemas.test :as st]
            [hive-carto.cartography.lang.descriptor-tier :as dt]
            [hive-carto.cartography.lang.ports :as ports]
            [hive-carto.cartography.lang.stub-tier :as stub]
            [hive-carto.cartography.lang.tier :as tier]))

;; =============================================================================
;; Synth
;; =============================================================================

(st/deftrifecta-from-schema extension-synth
  hive-carto.cartography.lang.tier/extension
  {:in  :string
   :out [:maybe :string]
   :rel (fn [_path out]
          (or (nil? out)
              (and (not (re-find #"[/.]" out))
                   (= out (clojure.string/lower-case out)))))})

;; =============================================================================
;; Golden
;; =============================================================================

(deftest extension-is-taken-from-the-basename
  (testing "ordinary paths"
    (is (= "go" (tier/extension "/a/b/store.go")))
    (is (= "clj" (tier/extension "core.clj")))
    (is (= "go" (tier/extension "/a/b/STORE.GO"))))
  (testing "a dotted DIRECTORY does not lend its suffix to an extensionless file"
    (is (nil? (tier/extension "/a.b/Makefile"))))
  (testing "no extension"
    (is (nil? (tier/extension "/a/b/Makefile")))
    (is (nil? (tier/extension "trailing.")))
    (is (nil? (tier/extension nil)))))

;; =============================================================================
;; The chain
;; =============================================================================

(deftest the-first-plug-to-answer-wins
  (let [registry (stub/toy-tier)
        pulled   (stub/edit-only-tier)]
    (is (= :toy (ports/language
                 (tier/tier-for-path "x.toy" [(stub/tier-source registry)
                                              (stub/tier-source pulled)])))
        "the registry plug is asked first")
    (is (= :toy (ports/language
                 (tier/tier-for-path "x.toy" [(stub/tier-source pulled true)
                                              (stub/tier-source registry)])))
        "a plug whose tier does not claim the extension declines, and the
         question moves down the chain")
    (is (nil? (tier/tier-for-path "x.toy" []))
        "an empty chain claims nothing")))

(deftest a-clojure-path-is-never-foreign
  (testing "with the production chain"
    (doseq [p ["/a/b/core.clj" "/a/b/core.cljc" "/a/b/app.cljs" "/a/b/x.edn"]]
      (is (nil? (tier/tier-for-path p))
          (str p " must fall through to the Clojure tier"))
      (is (false? (tier/foreign? p))))))

;; =============================================================================
;; Promotion
;; =============================================================================

(deftest a-descriptor-is-promoted-once-and-a-tier-value-passes-through
  (let [descriptor {:language :fake :extensions #{"fake"}}
        promoted   (dt/->tier descriptor)]
    (is (instance? hive_carto.cartography.lang.descriptor_tier.DescriptorTier promoted))
    (is (= :fake (ports/language promoted)))
    (is (ports/claims-extension? promoted "fake"))
    (is (not (ports/claims-extension? promoted "go"))))
  (testing "a value that already satisfies the port is NOT re-wrapped"
    (let [t (stub/toy-tier)]
      (is (identical? t (dt/->tier t)))))
  (testing "anything else is not a tier"
    (is (nil? (dt/->tier nil)))
    (is (nil? (dt/->tier "hive-shape-go")))))

(deftest an-absent-entry-is-named-not-thrown
  (let [t (dt/->tier {:language :fake :extensions #{"fake"}})]
    (is (= :entry-absent (:reason (ports/declaration-extent t "x" 1 {}))))
    (is (= :entry-absent (:reason (ports/render-node t {:a 1}))))
    (is (false? (ports/form-data? t {:a 1})))
    (is (= :no-verifier (:reason (ports/verify-source t "x")))
        "no verifier declared is a stated limit, not a failure")
    (is (= :unknown-op (:reason (ports/edit-declaration t :teleport "x" 1 "y" {}))))))
