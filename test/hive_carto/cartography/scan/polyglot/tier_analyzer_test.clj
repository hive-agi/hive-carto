;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.tier-analyzer-test
  "A language tier that indexes IS an analyzer.

   The load-bearing properties, each against the stub tier and nothing else:
     - availability is the tier's own probe, and a tier without the index
       role is not an analyzer at all
     - one call indexes; the two reads project what it held, and an unknown
       handle is an error rather than an empty read
     - the tier's addresses survive the WHOLE pipeline: the module is the
       tier's (not the path's), a receiver method and an interface method are
       distinct entries, a call binds to the interface method, and structural
       satisfaction lands as an edge
     - the tier's own indexing errors reach the scan as warnings"
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.lang.stub-tier :as stub]
            [hive-carto.cartography.scan.polyglot.pipeline :as pipeline]
            [hive-carto.cartography.scan.polyglot.ports :as ports]
            [hive-carto.cartography.scan.polyglot.schema :as schema]
            [hive-carto.cartography.scan.polyglot.tier-analyzer :as ta]
            [hive-test.trifecta :refer [deftrifecta]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.scan.polyglot.promote :as promote]
            [hive-carto.cartography.reconcile.entries :as reconcile]))

(defn- toy [] (stub/indexing-tier :toy "toy" stub/index-answer))

(deftrifecta go-answer-qualified
  ta/qualify-go-answer
  {:golden-path "test/golden/cartography/go-module-qualified.edn"
   :apply? true
   :cases {"sibling-a" ["example.com.alpha" {:nodes [{:id "cmd/newHTTPServer" :module "cmd"}]
                                                :edges [{:from "cmd/newHTTPServer" :to "cmd/newHTTPServer"}]}]
           "sibling-b" ["example.com.beta" {:nodes [{:id "cmd/newHTTPServer" :module "cmd"}]}]
           "already-qualified" ["example.com.alpha" {:nodes [{:module "example.com.alpha.cmd"}]}]
           "no-module" [nil {:nodes [{:module "cmd"}]}]}
   :gen (gen/tuple (gen/elements [nil "example.com.alpha" "example.com.beta"])
                   (gen/return {:nodes [{:id "cmd/f" :module "cmd"}]}))
   :pred (fn [answer] (and (map? answer) (vector? (:nodes answer))))
   :num-tests 30
   :mutations [["no-prefix" (fn [_ answer] answer)]
               ["prefix-only-id" (fn [prefix answer]
                                   (update answer :nodes
                                           (fn [nodes] (mapv #(update % :id (fn [id] (str prefix "." id))) nodes))))]]})

(deftest two-go-modules-keep-distinct-addresses-in-either-scan-order
  (let [base (java.nio.file.Files/createTempDirectory "carto-go-modules" (make-array java.nio.file.attribute.FileAttribute 0))
        roots (mapv (fn [name]
                      (let [dir (.resolve base name)]
                        (java.nio.file.Files/createDirectories dir (make-array java.nio.file.attribute.FileAttribute 0))
                        (spit (str dir "/go.mod") (str "module example.org/" name "\n\ngo 1.23\n"))
                        (str dir)))
                    ["auth" "registration"])
        answer {:nodes [{:id "cmd/newHTTPServer" :label "Function" :name "newHTTPServer"
                         :module "cmd" :file "cmd/main.go" :line 1 :exported false}]
                :edges []}]
    (try
      (doseq [order [roots (reverse roots)]]
        (let [a (ta/analyzer (stub/indexing-tier :go "go" answer))
              entries (atom {})]
          (doseq [root order]
            (let [scan (pipeline/->scan (pipeline/analyze-project! a root {}))]
              (swap! entries merge (:entries scan))))
          (is (= #{"example.org.auth.cmd/newHTTPServer"
                   "example.org.registration.cmd/newHTTPServer"}
                 (set (keys @entries))))))
      (finally
        (doseq [root roots] (.delete (java.io.File. root "go.mod")))
        (doseq [root roots] (.delete (java.io.File. root)))
        (.delete (.toFile base))))))

(deftest go-module-reap-retains-the-other-module-and-retires-legacy-addresses
  (let [answer (ta/qualify-go-answer
                "example.org.auth"
                {:nodes [{:id "cmd/newHTTPServer" :label "Function" :name "newHTTPServer"
                          :module "cmd" :file "cmd/main.go" :line 1 :exported false}]
                 :edges []})
        row (first (:nodes answer))
        form (promote/row->form
              ta/row-spec "/auth" (into {} (map (fn [[k v]] [(name k) v])) row))
        outline {:file "cmd/main.go" :module (:module form) :lang :go :forms [form]}
        spec (promote/outlines->reap-spec [outline])
        existing (atom [{:id "legacy-auth" :tags ["carto" "ns:cmd" "qn:cmd/newHTTPServer" "file:/auth/cmd/main.go"]}
                        {:id "legacy-registration" :tags ["carto" "ns:cmd" "qn:cmd/newHTTPServer" "file:/registration/cmd/main.go"]}
                        {:id "current-auth" :tags ["carto" "ns:example.org.auth.cmd"
                                                   "qn:example.org.auth.cmd/newHTTPServer" "file:/auth/cmd/main.go"]}])
        bridges {:query-by-tags (fn [tags _] (filterv (fn [entry] (every? (set (:tags entry)) tags)) @existing))
                 :delete! (fn [id] (swap! existing (fn [rows] (filterv #(not= id (:id %)) rows))))}
        result (reconcile/retract-stale-by-ns! "umbrella" spec bridges)]
    (is (schema/valid-form? form))
    (is (= #{"cmd" "cmd.main" "example.org.auth.cmd"} (set (keys spec))))
    (is (= #{"/auth/cmd/main.go"} (get-in spec ["cmd" :files])))
    (is (= 1 (:retracted result)))
    (is (= #{"legacy-registration" "current-auth"} (set (map :id @existing))))))

(deftest availability-is-the-tier-s-own-probe
  (is (true? (ports/-available? (ta/analyzer (toy)))))
  (is (false? (ports/-available? (ta/analyzer (stub/indexing-tier :toy "toy" stub/index-answer false))))
      "a tier whose probe says no is not available, whatever role it claims")
  (is (false? (ports/-available? (ta/analyzer (stub/toy-tier))))
      "a tier without the index role is not an analyzer")
  (is (false? (ta/indexes? (stub/edit-only-tier)))))

(deftest one-call-indexes-and-the-reads-project-it
  (let [a   (ta/analyzer (toy))
        idx (ports/-ensure-index! a "/repo" {})]
    (is (= "toy:/repo" (:handle idx)))
    (is (true? (:indexed? idx)))
    (is (= 6 (:nodes idx)))
    (is (= 5 (:edges idx)))
    (is (= ["pkg/b: could not import fmt"] (:warnings idx))
        "the tier's own errors ride along, so the report can name them")
    (testing "rows are string-keyed, as the row-spec reads them"
      (let [rows (ports/-nodes a (:handle idx))]
        (is (= 6 (count rows)))
        (is (every? #(and (string? (get % "id"))
                          (string? (get % "module"))
                          (string? (get % "label")))
                    rows))))
    (testing "edges carry :rel as the keyword the promoter expects"
      (let [{:keys [rows skipped]} (ports/-edges a (:handle idx))]
        (is (= 5 (count rows)))
        (is (empty? skipped))
        (is (= #{:calls :inherits :defines-method :usage} (set (map :rel rows))))
        (is (every? #(string? (get % "from")) rows))))
    (testing "an unknown handle is an error, never an empty read"
      (is (ports/error? (ports/-nodes a "toy:/elsewhere")))
      (is (ports/error? (ports/-edges a "toy:/elsewhere"))))))

(deftest a-failing-tier-degrades-with-its-own-reason
  (let [a   (ta/analyzer (stub/indexing-tier :toy "toy" nil))
        idx (ports/-ensure-index! a "/repo" {})]
    (is (ports/error? idx))
    (is (= :index-failed (:error idx)))
    (is (string? (:message idx)))))

(deftest the-tier-s-addresses-survive-the-whole-pipeline
  (let [a    (ta/analyzer (toy))
        scan (pipeline/->scan (pipeline/analyze-project! a "/repo" {}))]
    (is (schema/valid-scan? scan))
    (is (= :toy (:provider scan)))
    (testing "the module is the tier's, not the path's"
      (is (= #{"pkg.a" "pkg.b"} (set (map :module (:outlines scan))))
          "one package spanning files is ONE namespace"))
    (testing "every declaration is its own entry: receiver method and interface method alike"
      (is (= #{"pkg.a/Iface" "pkg.a/Iface.M" "pkg.a/T" "pkg.a/T.M"
               "pkg.b/Caller" "pkg.b/TestCaller"}
             (set (keys (:entries scan))))))
    (testing "the call binds to the INTERFACE method, and satisfaction is an edge"
      (let [edges (set (map (juxt :from :to :rel) (:edges scan)))]
        (is (contains? edges ["pkg.b/Caller" "pkg.a/Iface.M" :calls]))
        (is (contains? edges ["pkg.a/T" "pkg.a/Iface" :inherits]))
        (is (contains? edges ["pkg.a/T.M" "pkg.a/Iface.M" :inherits]))
        (is (contains? edges ["pkg.a/T" "pkg.a/T.M" :defines-method]))
        (is (= 5 (count (:edges scan))) "no endpoint was dropped"))
      (is (= "/repo/pkg/b/b.toy"
             (:file (first (filter #(= :calls (:rel %)) (:edges scan)))))
          "the source file survives even though the callee lives under pkg/a"))
    (testing "the tier's own indexing errors are the scan's warnings"
      (is (= ["pkg/b: could not import fmt"] (:warnings scan))))
    (testing "test-ness, visibility and extent travel"
      (let [by-qn (into {} (map (juxt :qn identity)) (mapcat :forms (:outlines scan)))]
        (is (true? (:test? (by-qn "pkg.b/TestCaller"))))
        (is (true? (:private? (by-qn "pkg.b/Caller"))))
        (is (= 13 (:end-line (by-qn "pkg.a/T.M"))))
        (is (= "T" (:parent (by-qn "pkg.a/T.M"))))))))

(deftest routing-helpers-select-by-extension-then-probe
  (let [toy (toy)
        rs  (stub/indexing-tier :rusty "rs" stub/index-answer false)
        eo  (stub/edit-only-tier)]
    (is (= [:toy] (map ports/-provider-id (ta/analyzers-for [toy rs eo] #{"toy" "rs" "eo"})))
        "rs fails its probe and eo has no index role")
    (is (empty? (ta/analyzers-for [toy] #{"go"}))
        "a tier whose language does not occur under the scope is never probed")
    (is (= #{"toy"}
           (ta/claimed-extensions (ta/analyzers-for [toy rs] #{"toy" "rs" "py"})
                                  #{"toy" "rs" "py"}))
        "only what a RUNNING analyzer's tier claims is withheld from the engine")))
