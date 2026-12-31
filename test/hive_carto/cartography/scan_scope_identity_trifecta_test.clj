;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan-scope-identity-trifecta-test
  "Trifecta contract for hive-carto.cartography.config/resolve-scan-scope.

   Regression lock for the carto callers/callees-return-0 bug: a scan must derive ONE canonical identity
   project-id for BOTH path and pid inputs, because carto snippet ids AND
   KG call-edge :from/:to endpoints are both minted via
   canonical-id(qn, project-id). If a path-invoked scan keys identities on
   the raw abs-path while the qn-keyed read path resolves the canonical
   pid, callers/callees resolve to a UUID no edge points at -> count 0.

   Subject: resolve-scan-scope's derived :project-id.

   Determinism: the only live dependency reached (for the path->pid
   inference) is the :kg/infer-scope runtime port, installed as a pure fixture.
   No filesystem, no KG, no live scan
   (axiom 20260629165653 — tests never touch live/shared systems).

   Facets:
   - golden:   pinned identity project-id per representative input class.
   - property: the derived identity is canonical (idempotent under
               canonical-project-id) over every input class.
   - mutation: the raw-passthrough regression (the actual bug) and other
               broken canonicalizations MUST be caught."
  (:require [clojure.string :as str]
            [clojure.test :refer [is deftest testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.config :as config]
            [hive-carto.runtime.ports :as ports]
            [hive-carto.cartography.query :as query]))

;; ---------------------------------------------------------------------------
;; Deterministic fixture: a fixed two-project universe, path -> pid only.
;; ---------------------------------------------------------------------------

(defn- fixture-infer
  "Pure stand-in for :kg/infer-scope: a path mentioning a
   known project canonicalizes to that project-id; anything else is an
   unresolvable path (nil)."
  [p]
  (cond
    (str/includes? (str p) "hive-knowledge") "hive-knowledge"
    (str/includes? (str p) "hive-mcp")       "hive-mcp"
    :else                                    nil))

(defmacro ^:private with-fixture
  "Run body with path->pid inference pinned to the pure fixture."
  [& body]
  `(ports/with-ports {:kg/infer-scope fixture-infer}
     ~@body))

;; ---------------------------------------------------------------------------
;; Case inputs: a path and a pid for each of two projects.
;; ---------------------------------------------------------------------------

(def ^:private cases
  {:path-hk  "/home/charlie/PP/hive/hive-knowledge"
   :pid-hk   "hive-knowledge"
   :path-mcp "/home/charlie/PP/hive/hive-mcp"
   :pid-mcp  "hive-mcp"})

(def ^:private gen-input (gen/elements (vals cases)))

;; ---------------------------------------------------------------------------
;; Subject: the identity project-id resolve-scan-scope derives for `scope`.
;; Mutants reference config fns directly (never this var) so an
;; alter-var-root'd mutant cannot recurse into itself.
;; ---------------------------------------------------------------------------

(defn run-scan-scope-pid
  "Deterministic identity project-id derived by resolve-scan-scope for
   `scope` — the key that read and write must agree on."
  [scope]
  (with-fixture (:project-id (config/resolve-scan-scope scope))))

(deftest the-read-side-keys-on-the-same-identity-as-the-write-side
  ;; Sibling lock for the write-side contract above. scan-project! STORES under
  ;; resolve-scan-scope's canonical pid; query-memory READS. If the read passes
  ;; a raw abs-path through as :project-id it matches nothing, get-stored-hashes
  ;; answers {}, and the delta gate degrades to a full rescan on every
  ;; `carto scan :directory <abs-path>` — the mainline path, since
  ;; enrich-params-scope sets :scope to an absolute path whenever :directory is
  ;; given.
  (let [canonical-scope (requiring-resolve 'hive-carto.cartography.query/canonical-scope)]
    (with-fixture
      (testing "a path and its pid read under ONE identity key"
        (is (= (canonical-scope "/home/charlie/PP/hive/hive-knowledge")
               (canonical-scope "hive-knowledge")))
        (is (= (canonical-scope "/home/charlie/PP/hive/hive-mcp")
               (canonical-scope "hive-mcp"))))
      (testing "and that key is the one the WRITE side derives"
        (is (= (run-scan-scope-pid "/home/charlie/PP/hive/hive-knowledge")
               (canonical-scope "/home/charlie/PP/hive/hive-knowledge")))
        (is (= (run-scan-scope-pid "/home/charlie/PP/hive/hive-mcp")
               (canonical-scope "/home/charlie/PP/hive/hive-mcp"))))
      (testing "idempotent — canonicalizing a canonical pid changes nothing"
        (is (= "hive-mcp" (canonical-scope (canonical-scope "/home/charlie/PP/hive/hive-mcp")))))
      (testing "blank and nil pass through UNCHANGED: they mean cross-project,
                and substituting a default here would NARROW the read"
        (is (nil? (canonical-scope nil)))
        (is (= "" (canonical-scope "")))
        (is (= "   " (canonical-scope "   ")))))))

(defn- assert-scan-scope-cases
  []
  ;; Each input class resolves to its canonical project-id.
  (is (= "hive-knowledge" (run-scan-scope-pid "/home/charlie/PP/hive/hive-knowledge")))
  (is (= "hive-knowledge" (run-scan-scope-pid "hive-knowledge")))
  (is (= "hive-mcp"       (run-scan-scope-pid "/home/charlie/PP/hive/hive-mcp")))
  (is (= "hive-mcp"       (run-scan-scope-pid "hive-mcp")))
  ;; THE regression lock: a path and its pid must yield ONE identity key.
  (is (= (run-scan-scope-pid "/home/charlie/PP/hive/hive-knowledge")
         (run-scan-scope-pid "hive-knowledge"))
      "ONE canonical source: path and pid must yield the same identity project-id")
  (is (= (run-scan-scope-pid "/home/charlie/PP/hive/hive-mcp")
         (run-scan-scope-pid "hive-mcp"))
      "ONE canonical source (hive-mcp): path and pid must agree")
  ;; The derived key is already canonical (idempotent under canonicalization).
  (is (every? (fn [sc]
                (let [pid (run-scan-scope-pid sc)]
                  (= pid (with-fixture (config/canonical-project-id pid)))))
              (vals cases))
      "derived identity is canonical over every input class"))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta scan-scope-identity
  hive-carto.cartography.scan-scope-identity-trifecta-test/run-scan-scope-pid
  {:golden-path "test/golden/cartography/scan-scope/identity.edn"
   :cases       cases
   :gen         gen-input
   :pred        (fn [pid] (= pid (with-fixture (config/canonical-project-id pid))))
   :property-type :pred
   :num-tests   200
   :mutations
   [["raw-passthrough" (fn [scope] (with-fixture (config/resolve-scope-or-pwd scope)))]
    ["const-hk"        (fn [_] "hive-knowledge")]
    ["nil-pid"         (fn [_] nil)]]
   :assert assert-scan-scope-cases})
