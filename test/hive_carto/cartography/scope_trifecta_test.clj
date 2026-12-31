;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scope-trifecta-test
  "Trifecta contract for carto scope canonicalization + alias bucketing
   (hive-carto.cartography.scope).

   Subjects: canonical (Result), canonical-pid (passthrough), resolve-scope
   ({:pid :scopes}). All three delegate to the :kg/infer-scope and
   :kg/resolve-project-id runtime ports plus private live-scopes (the live :carto
   slot). The contract subjects below redef those three to a FIXED, pure
   fixture so every facet is deterministic and never touches the live KG /
   filesystem.

   Facets:
   - golden: pinned Result / pid / bucket snapshots for representative inputs
   - property: canonical-pid is idempotent — (canonical-pid (canonical-pid x))
     = (canonical-pid x) over a generator of every input class
   - mutation: broken canonicalization (bad-input drop, alias non-resolution,
     bucket truncation, pid passthrough leaks) MUST be caught"
  (:require [clojure.string :as str]
            [clojure.test :refer [is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.scope :as scope]
            [hive-carto.runtime.ports :as ports]))

;; ---------------------------------------------------------------------------
;; Deterministic fixture: a fixed scope universe with one alias + two projects.
;; ---------------------------------------------------------------------------

(def ^:private fixture-scopes
  ["hive-knowledge"
   "/home/charlie/PP/hive/hive-knowledge"
   "hk-alias"
   "hive-mcp"
   "/home/charlie/PP/hive/hive-mcp"])

(defn- fixture-infer
  "Pure stand-in for :kg/infer-scope over the fixture universe.
   '/...hive-knowledge...' -> hive-knowledge, '/...hive-mcp...' -> hive-mcp,
   anything mentioning 'unknown' -> 'global' (the sentinel non-project),
   else nil (unresolvable path)."
  [p]
  (cond
    (str/includes? p "hive-knowledge") "hive-knowledge"
    (str/includes? p "hive-mcp")       "hive-mcp"
    (str/includes? p "unknown")        "global"
    :else                              nil))

(defn- fixture-resolve
  "Pure stand-in for :kg/resolve-project-id: only 'hk-alias' is an alias."
  [pid]
  (if (= pid "hk-alias") "hive-knowledge" pid))

(defmacro ^:private with-fixture
  "Run body with pure host ports and live-scopes fixture installed, with
   the alias cache cleared, so a subject is deterministic per call."
  [& body]
  `(ports/with-ports {:kg/infer-scope        fixture-infer
                      :kg/resolve-project-id fixture-resolve}
     (with-redefs [scope/live-scopes (fn [] fixture-scopes)]
       (scope/clear-alias-cache!)
       ~@body)))

;; ---------------------------------------------------------------------------
;; Shared case inputs (one input per scope class).
;; ---------------------------------------------------------------------------

(def ^:private cases
  {:nil          nil
   :blank        "   "
   :empty        ""
   :plain-pid    "hive-knowledge"
   :alias        "hk-alias"
   :other-pid    "hive-mcp"
   :path-hk      "/home/charlie/PP/hive/hive-knowledge"
   :path-mcp     "/home/charlie/PP/hive/hive-mcp"
   :path-global  "/x/unknown/y"
   :path-nil     "/x/nomatch/y"
   :novel        "brand-new-pid"})

;; ===========================================================================
;; Subject 1: canonical — Result shape (ok pid | err :scope/bad-input)
;; ===========================================================================

(defn- raw-canonical
  "Plain (non-var-dispatched) deterministic canonical projection. Mutants
   reference this — never the subject var — so a mutant that builds on the
   real result cannot recurse into its own (alter-var-root'd) self."
  [sc]
  (with-fixture
    (let [res (scope/canonical sc)]
      (if (r/ok? res)
        {:status :ok :pid (str (:ok res))}
        {:status :err :error (:error res) :scope (:scope res)}))))

(defn run-canonical-contract
  "Deterministic canonical -> a plain (meta-stripped) Result map so the
   golden snapshot is printable. Unresolvable path inputs are returned ok
   verbatim (no thrown ClassCastException across the boundary)."
  [sc]
  (raw-canonical sc))

(defn- canonical-shape-ok?
  [out]
  (case (:status out)
    :ok  (string? (:pid out))
    :err (= :scope/bad-input (:error out))
    false))

(def ^:private gen-input (gen/elements (vals cases)))

(defn- assert-canonical-cases
  []
  ;; COMPLETENESS: nil/blank/empty all err with bad-input; the verbatim scope
  ;; is echoed in the error context.
  (is (= {:status :err :error :scope/bad-input :scope nil}
         (run-canonical-contract nil)))
  (is (= {:status :err :error :scope/bad-input :scope "   "}
         (run-canonical-contract "   ")))
  (is (= {:status :err :error :scope/bad-input :scope ""}
         (run-canonical-contract "")))
  ;; bare pid passes through; alias resolves; other-pid passes through.
  (is (= {:status :ok :pid "hive-knowledge"} (run-canonical-contract "hive-knowledge")))
  (is (= {:status :ok :pid "hive-knowledge"} (run-canonical-contract "hk-alias")))
  (is (= {:status :ok :pid "hive-mcp"}       (run-canonical-contract "hive-mcp")))
  ;; path-like inputs infer to their project-id.
  (is (= {:status :ok :pid "hive-knowledge"}
         (run-canonical-contract "/home/charlie/PP/hive/hive-knowledge")))
  (is (= {:status :ok :pid "hive-mcp"}
         (run-canonical-contract "/home/charlie/PP/hive/hive-mcp")))
  ;; unresolvable path ('global' or nil inference) -> ok verbatim, NO throw.
  (is (= {:status :ok :pid "/x/unknown/y"}  (run-canonical-contract "/x/unknown/y")))
  (is (= {:status :ok :pid "/x/nomatch/y"} (run-canonical-contract "/x/nomatch/y")))
  ;; INVARIANT: canonical never throws across the boundary for any case.
  (is (every? map? (map run-canonical-contract (vals cases)))))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta canonical-contract
  hive-carto.cartography.scope-trifecta-test/run-canonical-contract
  {:golden-path "test/golden/cartography/scope/canonical.edn"
   :cases       cases
   :gen         gen-input
   :pred        canonical-shape-ok?
   :property-type :pred
   :num-tests   200
   :mutations
   [["never-errs"   (fn [_] {:status :ok :pid "hive-knowledge"})]
    ["alias-leaks"  (fn [sc] (with-fixture
                               (let [res (scope/canonical sc)]
                                 (if (r/ok? res) {:status :ok :pid (str sc)}
                                     {:status :err :error (:error res) :scope (:scope res)}))))]
    ["drop-context" (fn [sc] (let [out (raw-canonical sc)]
                               (cond-> out (= :err (:status out)) (dissoc :scope))))]]
   :assert assert-canonical-cases})

;; ===========================================================================
;; Subject 2: canonical-pid — passthrough (nil/blank unchanged; resolve else)
;; ===========================================================================

(defn- raw-canonical-pid
  "Plain deterministic canonical-pid projection (mutants reference this)."
  [sc]
  (with-fixture (scope/canonical-pid sc)))

(defn run-canonical-pid-contract
  "Deterministic canonical-pid. Idempotent passthrough: nil/blank are
   returned unchanged, path/alias canonicalize to a project-id, unresolvable
   input is returned verbatim."
  [sc]
  (raw-canonical-pid sc))

(defn- assert-canonical-pid-cases
  []
  (is (nil? (run-canonical-pid-contract nil)))
  (is (= "   " (run-canonical-pid-contract "   ")) "blank passthrough")
  (is (= "" (run-canonical-pid-contract "")) "empty passthrough")
  (is (= "hive-knowledge" (run-canonical-pid-contract "hive-knowledge")))
  (is (= "hive-knowledge" (run-canonical-pid-contract "hk-alias")) "alias resolves")
  (is (= "hive-mcp" (run-canonical-pid-contract "hive-mcp")))
  (is (= "hive-knowledge" (run-canonical-pid-contract "/home/charlie/PP/hive/hive-knowledge")))
  (is (= "/x/unknown/y" (run-canonical-pid-contract "/x/unknown/y")) "unresolvable path verbatim")
  (is (= "brand-new-pid" (run-canonical-pid-contract "brand-new-pid")) "unknown pid verbatim")
  ;; INVARIANT (idempotence): canonical-pid(canonical-pid x) = canonical-pid x.
  (is (every? (fn [x] (= (run-canonical-pid-contract x)
                         (run-canonical-pid-contract (run-canonical-pid-contract x))))
              (vals cases))
      "idempotent over every case"))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta canonical-pid-contract
  hive-carto.cartography.scope-trifecta-test/run-canonical-pid-contract
  {:golden-path "test/golden/cartography/scope/canonical-pid.edn"
   :cases       cases
   :gen         gen-input
   :idempotent? true
   :num-tests   200
   :mutations
   [["nil-everything" (fn [_] nil)]
    ["alias-unresolved" (fn [sc] sc)]
    ["blank-becomes-pid" (fn [sc] (if (and (string? sc) (str/blank? sc))
                                    "hive-knowledge"
                                    (raw-canonical-pid sc)))]]
   :assert assert-canonical-pid-cases})

;; ===========================================================================
;; Subject 3: resolve-scope — {:pid :scopes}; alias-set bucketing via live-scopes
;; ===========================================================================

(defn- raw-resolve-scope
  "Plain deterministic resolve-scope projection (mutants reference this)."
  [sc]
  (with-fixture
    (let [{:keys [pid scopes]} (scope/resolve-scope sc)]
      {:pid pid :scopes (when scopes (vec (sort scopes)))})))

(defn run-resolve-scope-contract
  "Deterministic resolve-scope. nil/blank -> {:pid nil :scopes nil}; else
   {:pid <canonical> :scopes <sorted alias-set bucket>}. Bucket is sorted so
   the golden is order-stable (alias-set returns a vec of distinct values)."
  [sc]
  (raw-resolve-scope sc))

(defn- resolve-scope-shape-ok?
  [out]
  (let [{:keys [pid scopes]} out]
    (cond
      (nil? pid)    (nil? scopes)
      :else         (and (string? pid)
                         (vector? scopes)
                         (seq scopes)
                         (contains? (set scopes) pid)))))

(defn- assert-resolve-scope-cases
  []
  ;; nil/blank/empty -> no filter.
  (is (= {:pid nil :scopes nil} (run-resolve-scope-contract nil)))
  (is (= {:pid nil :scopes nil} (run-resolve-scope-contract "   ")))
  (is (= {:pid nil :scopes nil} (run-resolve-scope-contract "")))
  ;; THE locked invariant: a path-form scope and its project-id form resolve +
  ;; bucket identically.
  (is (= (run-resolve-scope-contract "/home/charlie/PP/hive/hive-knowledge")
         (run-resolve-scope-contract "hive-knowledge"))
      "path-form == pid-form")
  (is (= (run-resolve-scope-contract "/home/charlie/PP/hive/hive-knowledge")
         (run-resolve-scope-contract "hk-alias"))
      "alias-form == pid-form")
  ;; COMPLETENESS: the hive-knowledge bucket holds every fixture scope that
  ;; resolves to it (pid + path + alias), and nothing from hive-mcp.
  (let [{:keys [pid scopes]} (run-resolve-scope-contract "hive-knowledge")]
    (is (= "hive-knowledge" pid))
    (is (= ["/home/charlie/PP/hive/hive-knowledge" "hive-knowledge" "hk-alias"] scopes))
    (is (not (some #{"hive-mcp"} scopes)) "no cross-project leak"))
  ;; hive-mcp bucket is the disjoint pair.
  (is (= {:pid "hive-mcp"
          :scopes ["/home/charlie/PP/hive/hive-mcp" "hive-mcp"]}
         (run-resolve-scope-contract "hive-mcp")))
  ;; A novel pid not in the live universe still yields a singleton bucket
  ;; (always includes the pid itself).
  (is (= {:pid "brand-new-pid" :scopes ["brand-new-pid"]}
         (run-resolve-scope-contract "brand-new-pid")))
  ;; INVARIANT: every non-blank result's bucket contains its own pid.
  (is (every? (fn [x]
                (let [{:keys [pid scopes]} (run-resolve-scope-contract x)]
                  (or (nil? pid) (contains? (set scopes) pid))))
              (vals cases))
      "bucket always contains pid"))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta resolve-scope-contract
  hive-carto.cartography.scope-trifecta-test/run-resolve-scope-contract
  {:golden-path "test/golden/cartography/scope/resolve-scope.edn"
   :cases       cases
   :gen         gen-input
   :pred        resolve-scope-shape-ok?
   :property-type :pred
   :num-tests   200
   :mutations
   [["always-no-filter" (fn [_] {:pid nil :scopes nil})]
    ["bucket-singleton" (fn [sc] (let [out (raw-resolve-scope sc)]
                                   (cond-> out
                                     (:pid out) (assoc :scopes [(:pid out)]))))]
    ["drop-pid-from-bucket" (fn [sc] (let [out (raw-resolve-scope sc)]
                                       (cond-> out
                                         (:scopes out) (update :scopes
                                                               (fn [s] (vec (remove #{(:pid out)} s)))))))]
    ["path-not-canonical" (fn [sc] (with-fixture
                                     (if (or (nil? sc) (and (string? sc) (str/blank? sc)))
                                       {:pid nil :scopes nil}
                                       {:pid sc :scopes [sc]})))]]
   :assert assert-resolve-scope-cases})

(comment
  (clojure.test/run-tests 'hive-carto.cartography.scope-trifecta-test))
