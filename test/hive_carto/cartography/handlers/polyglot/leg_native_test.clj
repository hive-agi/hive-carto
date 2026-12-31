;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.polyglot.leg-native-test
  "Gate 4 with a native language tier in the chain.

   Every scope here is a temp directory and every tier a stub; the engine is
   injected. `:tiers` is the routing seam, and an injected `:analyzer` with no
   `:tiers` is the whole set, so the tier library on the classpath never
   joins a test that did not ask for it."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.handlers.polyglot.leg :as leg]
            [hive-carto.cartography.lang.stub-tier :as stub]
            [hive-carto.cartography.scan.polyglot.cbm :as cbm]
            [hive-carto.cartography.scan.polyglot.ports :as ports]))

(defrecord Engine [available?]
  ports/IPolyglotAnalyzer
  (-provider-id [_] :engine)
  (-available? [_] available?)
  (-row-spec [_] cbm/row-spec)
  (-ensure-index! [_ dir _] {:handle dir :indexed? true})
  (-nodes [_ _] [])
  (-edges [_ _] []))

(defn- with-scope
  "Run `f` with the absolute path of a temp directory holding `files`."
  [files f]
  (let [dir (doto (java.io.File. (System/getProperty "java.io.tmpdir")
                                 (str "carto-leg-native-" (System/nanoTime)))
              (.mkdirs))]
    (try
      (doseq [[rel content] files]
        (let [file (java.io.File. dir ^String rel)]
          (.mkdirs (.getParentFile file))
          (spit file content)))
      (f (.getAbsolutePath dir))
      (finally
        (doseq [^java.io.File g (reverse (file-seq dir))] (.delete g))))))

(defn- rusty [] (stub/indexing-tier :rusty "rs" stub/index-answer))

(defn- providers [ctx] (mapv ports/-provider-id (:analyzers ctx)))

(deftest a-native-tier-indexes-alone-when-the-engine-is-absent
  (with-scope {"src/main.rs" "fn main() {}\n"}
    (fn [dir]
      (let [ctx (leg/plan {:scope dir :routing :force
                           :analyzer (->Engine false) :tiers [(rusty)]})]
        (is (= :index (:action ctx)))
        (is (= [:rusty] (providers ctx)))))))

(deftest with-both-available-the-native-tier-runs-first
  (with-scope {"src/main.rs" "fn main() {}\n" "app.py" "x = 1\n"}
    (fn [dir]
      (let [ctx (leg/plan {:scope dir :routing :force
                           :analyzer (->Engine true) :tiers [(rusty)]})]
        (is (= :index (:action ctx)))
        (is (= [:rusty :engine] (providers ctx)))))))

(deftest the-engine-is-told-what-the-native-tier-claims
  (with-scope {"src/main.rs" "fn main() {}\n" "app.py" "x = 1\n"}
    (fn [dir]
      ;; No injected engine: the real one is built, with a binary that does
      ;; not exist, so it is unavailable and only the native tier runs. Its
      ;; SPEC still carries the claim, which is the property under test.
      (let [ctx (leg/plan {:scope dir :routing :force
                           :binary "/nonexistent/carto-engine" :tiers [(rusty)]})]
        (is (= [:rusty] (providers ctx)))
        (is (= #{"rs"} (:exclude-exts (ports/-row-spec (:analyzer ctx))))
            "py is present too, and stays the engine's")))))

(deftest a-tier-whose-language-is-absent-is-not-consulted
  (with-scope {"app.py" "x = 1\n"}
    (fn [dir]
      (let [tier (rusty)
            ctx  (leg/plan {:scope dir :routing :force
                            :analyzer (->Engine true) :tiers [tier]})]
        (is (= [:engine] (providers ctx)))
        (is (empty? @(:roots tier)) "never indexed")
        (is (nil? (:exclude-exts (ports/-row-spec (:analyzer ctx))))
            "nothing claimed, nothing withheld")))))

(deftest neither-native-nor-engine-is-unavailable-and-says-so
  (with-scope {"app.py" "x = 1\n"}
    (fn [dir]
      (let [ctx (leg/plan {:scope dir :routing :force
                           :analyzer (->Engine false) :tiers []})]
        (is (= :unavailable (:action ctx)))
        (let [out (leg/execute! ctx)]
          (is (= :analyzer-unavailable (:reason out)))
          (is (re-find #"analyzer unavailable" (:message out)))
          (is (re-find #"no language tier indexes" (:message out))))))))

(deftest an-injected-engine-is-the-whole-set-unless-tiers-say-otherwise
  (with-scope {"src/main.rs" "fn main() {}\n"}
    (fn [dir]
      (let [ctx (leg/plan {:scope dir :routing :force :analyzer (->Engine true)})]
        (is (= [:engine] (providers ctx))
            "no :tiers, so whatever tier library is on the classpath stays out")))))

(deftest under-only-files-the-engine-joins-only-for-a-file-no-tier-claims
  (with-scope {"src/main.rs" "fn main() {}\n" "app.py" "x = 1\n"}
    (fn [dir]
      (let [rs  (str dir "/src/main.rs")
            py  (str dir "/app.py")
            run (fn [only] (providers (leg/plan {:scope dir :routing :force :only-files only
                                                 :analyzer (->Engine true) :tiers [(rusty)]})))]
        (testing "every requested file is claimed by a native tier"
          (is (= [:rusty] (run #{rs}))
              "the engine would re-read the module to store nothing"))
        (testing "a requested file no tier claims"
          (is (= [:engine] (run #{py}))))
        (testing "both kinds requested"
          (is (= [:rusty :engine] (run #{rs py}))))
        (testing "no restriction keeps the engine for the rest of the scope"
          (is (= [:rusty :engine] (run nil))))))))

(deftest a-tier-routes-an-extension-outside-the-bootstrap-probe-set
  ;; `sh` is deliberately not a bootstrap extension, so before tiers were
  ;; consulted by the walk a shell tier was never routed, even under :force.
  (with-scope {"bin/run.sh" "#!/bin/sh\nmain() { echo hi; }\n"}
    (fn [dir]
      (let [shelly (stub/indexing-tier :shelly "sh" stub/index-answer)
            ctx    (leg/plan {:scope dir :routing :force
                              :analyzer (->Engine false) :tiers [shelly]})]
        (is (= :index (:action ctx)))
        (is (= [:shelly] (providers ctx)))))))

(deftest the-engine-stays-out-when-every-present-extension-is-claimed
  ;; Measured 2026-10-04: a bash-only scope ran the engine with every file
  ;; excluded, which then failed the whole scan :polyglot/nodes-empty.
  (with-scope {"bin/run.sh" "#!/bin/sh\nmain() { echo hi; }\n"}
    (fn [dir]
      (let [shelly (stub/indexing-tier :shelly "sh" stub/index-answer)]
        (is (= [:shelly] (providers (leg/plan {:scope dir :routing :force
                                               :analyzer (->Engine true) :tiers [shelly]})))
            "a full scan, every extension claimed: native only")))))

(deftest the-engine-holds-one-session-unless-cli-is-asked-for
  (with-scope {"main.go" "package main\nfunc main() {}\n"}
    (fn [dir]
      (let [engine (fn [req] (:analyzer (leg/plan (merge {:scope dir :routing :force :tiers []} req))))]
        (is (instance? hive_carto.cartography.scan.polyglot.cbm_session.CbmSessionAnalyzer
                       (engine {}))
            "default: one held stdio session")
        (is (instance? hive_carto.cartography.scan.polyglot.cbm.CbmAnalyzer
                       (engine {:engine-transport :cli}))
            ":cli: one subprocess per engine call")))))
