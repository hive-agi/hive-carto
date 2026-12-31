;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.contract-density-test
  "Coverage for the contract-density MCP facade. Filesystem fixtures live in a
   per-run temp root; the KG caller layer is exercised only through its
   honest-nil contract (with-callers? false), never against a live store."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.handlers.contract-density :as sut]
            [hive-carto.cartography.test-support.universe-fixture :as uf]
            [hive-carto.cartography.op-schemas :as op-schemas]
            [malli.core :as m])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:dynamic *root* nil)
(def ^:dynamic *project-root* nil)

(def ^:private alpha-src
  (str "(ns fix.alpha (:require [malli.core :as m]))\n"
       "(defn plus [a b] (+ a b))\n"
       "(m/=> plus [:=> [:cat :int :int] :int])\n"
       "(defn minus [a b] (- a b))\n"))

(def ^:private beta-src
  (str "(ns fix.beta)\n"
       "(defn gamma [x] x)\n"))

(defn- write-fixture!
  [root rel content]
  (let [f (io/file root rel)]
    (io/make-parents f)
    (spit f content)
    f))

(defn- temp-root-fixture
  [f]
  (let [dir (.toFile (Files/createTempDirectory
                      "contract-density-test"
                      (make-array FileAttribute 0)))]
    (try
      (write-fixture! dir "fix/alpha.clj" alpha-src)
      (write-fixture! dir "fix/beta.clj" beta-src)
      (let [project (io/file dir "project")]
        (write-fixture! project "deps.edn"
                        (pr-str {:paths ["src" "resources"]
                                 :aliases {:dev {:extra-paths ["dev"]}
                                           :test {:extra-paths ["test"]}}}))
        (doseq [root ["src" "resources" "dev" "test"]]
          (write-fixture! project (str root "/fixture.clj")
                          (str "(ns " root ".fixture)\n")))
        (binding [*root* (.getPath dir)
                  *project-root* (.getPath project)]
          (f)))
      (finally
        (doseq [^java.io.File x (reverse (file-seq dir))]
          (.delete x))))))

(use-fixtures :once temp-root-fixture)

(deftest density-request-shapes-the-scan
  (testing "explicit paths win over scope and defaults apply"
    (let [req (sut/density-request {:paths [*root*] :scope nil})]
      (is (= [*root*] (:dirs req)))
      (is (= 20 (:limit req)))
      (is (ifn? (:caller-count-fn req))
          "no scope: the per-qn port, which resolves globally (fix 1)")
      (is (ifn? (:caller-counts-fn (sut/density-request {:paths [*root*] :scope "some-pid"})))
          "a scope: the BATCH caller port, not one KG read per var")
      (is (= sut/default-budget-ms (:budget-ms req)) "the scan is bounded by default")))
  (testing "blank path entries are dropped"
    (let [req (sut/density-request {:paths ["" *root* nil]})]
      (is (= [*root*] (:dirs req)))))
  (testing "with-callers? false wires no caller layer, so every row is unobserved"
    (let [req (sut/density-request {:paths [*root*] :with-callers? false})]
      (is (nil? (:caller-counts-fn req)))
      (is (every? #(nil? (:density/caller-count %))
                  (:density/queue (sut/density-payload {:paths [*root*] :with-callers? false}))))))
  (testing "budget-ms and max-files coerce from MCP strings; 0 lifts the budget"
    (let [req (sut/density-request {:paths [*root*] :budget-ms "0" :max-files "7"})]
      (is (= 0 (:budget-ms req)))
      (is (= 7 (:max-files req)))))
  (testing "limit coerces from MCP string"
    (is (= 3 (:limit (sut/density-request {:paths [*root*] :limit "3"}))))))

(deftest scope-root-policy-excludes-harnesses-by-default
  (let [path #(str (io/file *project-root* %))]
    (testing "scope defaults to deps.edn :paths only"
      (is (= [(path "src") (path "resources")]
             (:dirs (sut/density-request {:scope *project-root*})))))
    (testing "opt-in includes alias extra-paths and wider index roots"
      (is (= [(path "src") (path "resources") (path "dev") (path "test")]
             (:dirs (sut/density-request {:scope *project-root*
                                          :include-extra-paths? true})))))
    (testing "MCP string booleans are coerced"
      (is (= [(path "src") (path "resources") (path "dev") (path "test")]
             (:dirs (sut/density-request {:scope *project-root*
                                          :include-extra-paths? "true"})))))
    (testing "explicit paths win over the root policy flag"
      (is (= [*root*]
             (:dirs (sut/density-request {:scope *project-root*
                                          :paths [*root*]
                                          :include-extra-paths? true})))))))

(deftest payload-reports-the-abstention-map
  (let [payload (sut/density-payload
                 {:paths [*root*] :with-callers? false :limit 1})
        summary (:density/summary payload)]
    (testing "density summary counts contracted vs uncontracted forms, split by
              the provenance each contract was obtained under and by whether
              its shape pins an input"
      (is (= {:density/forms 3 :density/contracted 1 :density/uncontracted 2
              :density/declared 1 :density/inferred 0
              :density/stub 0 :density/pinned 1}
             (dissoc summary :density/ratio :density/ratio-declared
                     :density/ratio-pinned)))
      (is (< 0.33 (:density/ratio summary) 0.34))
      (testing "the fixture's one contract is hand-written AND pins both of its
                arguments, so all three ratios agree"
        (is (= (:density/ratio summary) (:density/ratio-declared summary)))
        (is (= (:density/ratio summary) (:density/ratio-pinned summary)))))
    (testing "queue is ranked, capped by limit, and truncation is loud"
      (is (= 2 (:density/queue-size payload)))
      (is (true? (:density/truncated? payload)))
      (is (= ["fix.alpha/minus"]
             (mapv :density/qn (:density/queue payload)))))
    (testing "unobserved caller layer stays nil, never zero"
      (is (nil? (:density/blocking-score (first (:density/queue payload))))))
    (testing "provenance of the scan is echoed"
      (is (= "contract-density" (:command payload)))
      (is (= "paths" (:scope-source payload)))
      (is (false? (:callers-observed? payload)))
      (is (= 1 (:limit payload))))))

(deftest handler-wraps-payload-and-refuses-unresolvable-scope
  (testing "success is an MCP text item"
    (let [{:keys [type text]} (sut/handle-contract-density
                               {:paths [*root*] :with-callers? false})]
      (is (= "text" type))
      (is (string? text))))
  (testing "an unresolvable scope is a loud refusal, not a cwd scan"
    (let [{:keys [type text]} (sut/handle-contract-density
                               {:scope "no-such-project-id-xyz"})]
      (is (= "text" type))
      (is (str/includes? text "unresolvable scope")))))

(deftest caller-counts-are-counted-from-one-edge-read
  (testing "pure counting matches carto-callers: :depends-on only, one per call
            site, self-loops between a qn's own ids dropped, unnamed qn absent"
    (let [info  {"i1" {:qn "a/f"} "i2" {:qn "a/f"} "i3" {:qn "a/g"} "c1" {:qn "b/x"}}
          e     (fn [from to & [rel line]]
                  {:kg-edge/from from :kg-edge/to to
                   :kg-edge/relation (or rel :depends-on) :kg-edge/line line})
          by-id {"i1" [(e "c1" "i1" nil 3) (e "c1" "i1" nil 9) (e "i2" "i1")
                       (e "c1" "i1" :implements)]
                 "i3" [(e "c1" "i3" nil 4) (e "c1" "i3" nil 4)]}]
      (is (= {"a/f" 2 "a/g" 1}
             (sut/caller-counts-of ["a/f" "a/g" "a/unknown"] info by-id))))))

(deftest a-budgeted-scan-names-the-call-that-completes-it
  (let [payload (sut/density-payload {:paths [(str *root* "/fix")] :with-callers? false
                                      :max-files 1 :limit 5})]
    (is (true? (:density/partial? payload)))
    (is (= 1 (get-in payload [:density/coverage :files-scanned])))
    (is (= {:command "contract-density" :with-callers? false :limit 5 :max-files 1
            :paths [(str *root* "/fix/beta.clj")]}
           (:next payload)))
    (is (string? (:partial-note payload)))
    (testing "running :next covers the rest and is complete"
      (let [rest-payload (sut/density-payload (dissoc (:next payload) :command))]
        (is (false? (:density/partial? rest-payload)))
        (is (nil? (:next rest-payload)))))))

;; ---------------------------------------------------------------------------
;; Review fix round 1, on the mem-slot universe
;; fixture: real stores through the host ports, no with-redefs.
;; ---------------------------------------------------------------------------

(defn- with-call-sites
  "Run `f` inside the universe fixture after adding two :depends-on call sites
   demo.app/main -> demo.core/greet (lines 3 and 7)."
  [f]
  (uf/with-universe-fixture
    (fn []
      (let [{:keys [kg pid app]} uf/*fx*
            main  (uf/row-id "demo.app/main" pid)
            greet (uf/row-id "demo.core/greet" pid)]
        (uf/add-edges! kg (for [[id line] [["d-main->greet-3" 3] ["d-main->greet-7" 7]]]
                            (assoc (uf/edge id main greet pid)
                                   :kg-edge/relation :depends-on
                                   :kg-edge/file app
                                   :kg-edge/line line)))
        (f)))))

(defn- queue-triples [payload]
  (mapv (juxt :density/qn :density/caller-count :density/blocking-score)
        (:density/queue payload)))

(deftest fix1-paths-without-a-scope-keep-the-caller-layer
  (with-call-sites
    (fn []
      (let [src     (str (:root uf/*fx*) "/src")
            payload (sut/density-payload {:paths [src]})]
        (testing "as staging answered: greet 2 callers / score 3, main 0 / score 1"
          (is (= [["demo.core/greet" 2 3] ["demo.app/main" 0 1]]
                 (queue-triples payload))))
        (is (nil? (:density/caller-lookups-failed payload)))))))

(deftest fix2-an-id-less-catalog-row-is-unobserved-never-zero
  (testing "pure: a nil id in the naming map counts nothing, so the qn is ABSENT"
    (is (= {} (sut/caller-counts-of ["demo.core/greet"]
                                    {nil {:qn "demo.core/greet"}} {}))))
  (with-call-sites
    (fn []
      (let [{:keys [root pid]} uf/*fx*
            payload (sut/density-payload {:paths [(str root "/src")] :scope pid})
            by-qn   (into {} (map (juxt first rest)) (queue-triples payload))]
        (testing "the stub store drops :id on projection: greet must not read 0 / score 1"
          (is (not= [0 1] (get by-qn "demo.core/greet")))
          (is (contains? #{[nil nil] [2 3]} (get by-qn "demo.core/greet"))
              "unobserved, or the true count when the id survives"))))))

(deftest op-schema-is-registered-for-tool-doc-derivation
  (is (contains? op-schemas/schemas :carto/contract-density-args))
  (is (m/validate (get op-schemas/schemas :carto/contract-density-args)
                  {:scope "hive-carto"
                   :paths ["/tmp/x"]
                   :limit "20"
                   :include-extra-paths? false
                   :with-callers? false})))

(deftest command-routes-in-tools
  (let [handlers @(requiring-resolve 'hive-carto.cartography.tools/handlers)]
    (is (contains? handlers "contract-density"))
    (is (ifn? (get handlers "contract-density")))))
