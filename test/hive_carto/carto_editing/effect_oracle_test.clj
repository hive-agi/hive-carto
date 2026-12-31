;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.carto-editing.effect-oracle-test
  "Trifecta tests for the U4.1 Hot-Reload Effect Oracle.

   Coverage layers:
     1. Pure helpers — form-type-of, entry->qn, protocol-method-names,
        classify-op (no carto / KG dependencies).
     2. Reverse :implements traversal — find-impls-of-protocol against
        stub resolver + edges + entry fns (no Milvus / hive-mcp).
     3. End-to-end predict-edit-effect — verifies the oracle output
        shape pinned by an earlier bug report.
     4. oracle-warning — wrap helper for write-path interceptor hand-off.
     5. Property tests — round-trip invariants over hand-crafted bodies."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.carto-editing.effect-oracle :as eo]
            [hive-carto.carto-editing.protocols :as cp]))

;; =============================================================================
;; Stub builders — keep tests independent of Milvus / KG facade
;; =============================================================================

(defn- mk-resolver
  "Build an ISnippetResolver returning the supplied snippet for qn lookups
   that match the resolver's pinned qn. nil for any other qn."
  [{:keys [qn entry-id snippet]}]
  (reify cp/ISnippetResolver
    (resolve-qn [_ q _scope]
      (when (= q qn)
        {:qn q :entry-id entry-id :entry-ids [entry-id]
         :snippet snippet}))))

(defn- mk-edges-fn
  "Build an edges-fn (`fn [ids scope] -> {id [edges]}`) with a fixed map."
  [edge-map]
  (fn [_ids _scope] edge-map))

(defn- mk-entry-fn
  "Build an entry-fn (`fn [id] -> entry`) backed by a fixed map."
  [entries]
  (fn [id] (get entries id)))

(defn- stubs
  "Compose all four override knobs `predict-edit-effect` accepts."
  [{:keys [qn entry-id snippet edges entries poisoning]}]
  (cond-> {}
    qn        (assoc :resolver (mk-resolver {:qn qn :entry-id entry-id :snippet snippet}))
    edges     (assoc :edges-fn (mk-edges-fn edges))
    entries   (assoc :entry-fn (mk-entry-fn entries))
    poisoning (assoc :poisoning-protocols poisoning)))

;; =============================================================================
;; 1. Pure helpers
;; =============================================================================

(deftest form-type-of-extracts-form-tag
  (testing "form: tag is decoded into the bare type string"
    (is (= "defprotocol"
           (eo/form-type-of {:tags ["carto" "form:defprotocol" "qn:n/I"]})))
    (is (= "defrecord"
           (eo/form-type-of {:tags ["form:defrecord" "qn:n/R"]})))
    (is (= "defn"
           (eo/form-type-of {:tags ["form:defn" "qn:n/f"]}))))
  (testing "missing form: tag returns nil"
    (is (nil? (eo/form-type-of {:tags ["carto" "qn:n/x"]})))
    (is (nil? (eo/form-type-of {:tags []})))
    (is (nil? (eo/form-type-of {})))))

(deftest entry->qn-pulls-qn-tag
  (is (= "ns/foo" (eo/entry->qn {:tags ["form:defn" "qn:ns/foo"]})))
  (is (nil?     (eo/entry->qn {:tags ["form:defn"]})))
  (is (nil?     (eo/entry->qn {:tags []}))))

(deftest protocol-snippet?-classifier
  (is (true?  (eo/protocol-snippet? {:tags ["form:defprotocol"]})))
  (is (false? (eo/protocol-snippet? {:tags ["form:defrecord"]})))
  (is (false? (eo/protocol-snippet? {:tags []}))))

(deftest protocol-method-names-extracts-shapes
  (testing "defprotocol body — names with optional docstrings"
    (is (= #{"a" "b" "c"}
           (eo/protocol-method-names
            "(defprotocol IFoo \"d\" (a [_]) (b [_ x] \"per-method\") (c [_ x y]))"))))
  (testing "no-method protocol returns empty set (just name + docstring)"
    (is (= #{} (eo/protocol-method-names "(defprotocol IFoo \"only doc\")"))))
  (testing "tolerant: nil / blank / unparseable return empty set"
    (is (= #{} (eo/protocol-method-names nil)))
    (is (= #{} (eo/protocol-method-names "")))
    (is (= #{} (eo/protocol-method-names "(defprotocol")))))

(deftest classify-op-cases
  (let [p1 "(defprotocol IFoo (a [_]))"
        p2 "(defprotocol IFoo (a [_]) (b [_]))"
        p3 "(defprotocol IFoo (a [_ x]))"
        p4 "(defprotocol IFoo (b [_]))"]
    (testing ":no-change for byte-equal content"
      (is (= :no-change (eo/classify-op p1 p1))))
    (testing ":add-protocol-method when new methods appear"
      (is (= :add-protocol-method (eo/classify-op p1 p2))))
    (testing ":remove-protocol-method when methods disappear"
      (is (= :remove-protocol-method (eo/classify-op p2 p1))))
    (testing ":modify-protocol-method when arglist changes only"
      (is (= :modify-protocol-method (eo/classify-op p1 p3))))
    (testing ":rename-protocol-method when names diverge symmetrically"
      (is (= :rename-protocol-method (eo/classify-op p1 p4))))))

;; =============================================================================
;; 2. find-impls-of-protocol — reverse :implements traversal
;; =============================================================================

(deftest find-impls-collects-incoming-implements-edges
  (let [proto-snip {:id "p1"
                    :content "(defprotocol IFoo (a [_]))"
                    :tags    ["carto" "form:defprotocol" "qn:n/IFoo"]}
        opts (stubs
              {:qn "n/IFoo" :entry-id "p1" :snippet proto-snip
               :edges  {"p1"
                        [{:kg-edge/relation :implements :kg-edge/from "r1"}
                         {:kg-edge/relation :implements :kg-edge/from "r2"}
                         ;; non-implements edge must be filtered
                         {:kg-edge/relation :depends-on :kg-edge/from "x"}]}
               :entries {"r1" {:tags ["form:defrecord" "qn:n/RecA"]}
                         "r2" {:tags ["form:defrecord" "qn:n/RecB"]}
                         "x"  {:tags ["form:defn" "qn:n/x"]}}})]
    (is (= #{"n/RecA" "n/RecB"}
           (eo/find-impls-of-protocol "n/IFoo" "scope" opts)))))

(deftest find-impls-tolerates-missing-resolver
  (let [opts (stubs {:qn "n/Other" :entry-id "p1"
                     :snippet {:tags ["form:defprotocol"]}
                     :edges {} :entries {}})]
    (is (= #{} (eo/find-impls-of-protocol "n/Missing" "scope" opts))
        "qn unresolved → empty impacts (no throw)")))

(deftest find-impls-tolerates-empty-edge-store
  (let [proto-snip {:id "p1" :content "(defprotocol IFoo)"
                   :tags ["form:defprotocol" "qn:n/IFoo"]}
        opts (stubs
              {:qn "n/IFoo" :entry-id "p1" :snippet proto-snip
               :edges {} :entries {}})]
    (is (= #{} (eo/find-impls-of-protocol "n/IFoo" "scope" opts)))))

;; =============================================================================
;; 3. predict-edit-effect — end-to-end shape contract
;; =============================================================================

(defn- protocol-stubs
  "Convenience: stub kit for a protocol qn with N record impls."
  [qn n-impls]
  (let [proto-snip {:id "p1"
                    :content "(defprotocol IFoo (a [_]))"
                    :tags    ["carto" "form:defprotocol" (str "qn:" qn)]}
        rec-ids    (mapv #(str "r" %) (range n-impls))
        edges      {"p1" (mapv (fn [rid]
                                 {:kg-edge/relation :implements
                                  :kg-edge/from rid})
                               rec-ids)}
        entries    (into {}
                         (map (fn [rid]
                                [rid {:tags ["form:defrecord"
                                             (str "qn:n.r/" (str/upper-case rid))]}]))
                         rec-ids)]
    (stubs {:qn qn :entry-id "p1" :snippet proto-snip
            :edges edges :entries entries})))

(deftest predict-defprotocol-with-impls-flags-cascade
  (let [opts (protocol-stubs "n/IFoo" 3)
        out  (eo/predict-edit-effect
              {:qn "n/IFoo"
               :proposed-content "(defprotocol IFoo (a [_]) (b [_]))"}
              "scope" opts)
        oracle (:edit-effect-oracle out)
        pred   (:predicts oracle)]
    (testing "top-level shape matches kanban spec"
      (is (= "n/IFoo" (get-in oracle [:proposed-edit :qn])))
      (is (= :add-protocol-method (get-in oracle [:proposed-edit :op]))))
    (testing "form-type, impl-count, defrecord-impacts populated"
      (is (= :defprotocol (:form-type pred)))
      (is (= 3 (:impl-count pred)))
      (is (= 3 (count (:defrecord-impacts pred))))
      (is (set? (:defrecord-impacts pred))))
    (testing "reload-safe? false; reload-individual-safe? true"
      (is (false? (:reload-safe? pred)))
      (is (true?  (:reload-individual-safe? pred))))
    (testing "poison-cascade is the static known list"
      (is (= eo/default-poisoning-protocols (:poison-cascade pred))))
    (testing "recovery + recommendation are non-empty strings"
      (is (= eo/reload-all-recovery (:recovery pred)))
      (is (string? (:recommendation pred)))
      (is (clojure.string/includes? (:recommendation pred) "redef")))))

(deftest predict-defprotocol-with-no-impls-still-warns-cascade
  (let [opts (protocol-stubs "n/IBar" 0)
        out  (eo/predict-edit-effect {:qn "n/IBar"} "scope" opts)
        pred (get-in out [:edit-effect-oracle :predicts])]
    (is (= 0 (:impl-count pred)))
    (is (= #{} (:defrecord-impacts pred)))
    (is (false? (:reload-safe? pred))
        "any defprotocol edit still implies reload-all hazard")
    (is (= eo/default-poisoning-protocols (:poison-cascade pred)))))

(deftest predict-non-protocol-form-is-safe
  (let [snip {:id "f1" :content "(defn foo [x] x)"
              :tags ["form:defn" "qn:n/foo"]}
        opts (stubs {:qn "n/foo" :entry-id "f1" :snippet snip
                     :edges {} :entries {}})
        out  (eo/predict-edit-effect {:qn "n/foo"} "scope" opts)
        pred (get-in out [:edit-effect-oracle :predicts])]
    (testing "non-protocol qn → reload-safe? true, empty impacts/cascade"
      (is (true? (:reload-safe? pred)))
      (is (= #{} (:defrecord-impacts pred)))
      (is (= [] (:poison-cascade pred)))
      (is (= eo/in-place-recovery (:recovery pred))))))

(deftest predict-unresolved-qn-returns-neutral-prediction
  (let [opts (stubs {:qn "n/never-matches" :entry-id "z"
                     :snippet {:tags []} :edges {} :entries {}})
        out  (eo/predict-edit-effect {:qn "missing/qn"} "scope" opts)
        pred (get-in out [:edit-effect-oracle :predicts])]
    (testing "unknown form-type → safe-by-default neutral prediction"
      (is (= :unknown (:form-type pred)))
      (is (true? (:reload-safe? pred)))
      (is (= 0 (:impl-count pred))))))

(deftest predict-honors-poisoning-protocols-override
  (let [opts (-> (protocol-stubs "n/IZ" 1)
                 (assoc :poisoning-protocols ["custom/X" "custom/Y"]))
        out  (eo/predict-edit-effect {:qn "n/IZ"} "scope" opts)
        pred (get-in out [:edit-effect-oracle :predicts])]
    (is (= ["custom/X" "custom/Y"] (:poison-cascade pred)))))

(deftest predict-explicit-op-bypasses-classification
  (let [opts (protocol-stubs "n/IExp" 1)
        out  (eo/predict-edit-effect
              {:qn "n/IExp" :op :rename-protocol-method}
              "scope" opts)]
    (is (= :rename-protocol-method
           (get-in out [:edit-effect-oracle :proposed-edit :op]))
        "explicit :op wins over classify-op inference")))

;; =============================================================================
;; 4. oracle-warning — write-path hand-off
;; =============================================================================

(deftest oracle-warning-fires-on-defprotocol-edit
  (let [opts (protocol-stubs "n/IFoo" 2)
        pred (eo/predict-edit-effect
              {:qn "n/IFoo"
               :proposed-content "(defprotocol IFoo (a [_]) (b [_]))"}
              "scope" opts)
        warn (eo/oracle-warning pred)]
    (is (= :carto/edit-effect-warning (:type warn)))
    (is (= :critical (:severity warn))
        "non-empty impacts + poison-cascade => :critical")
    (is (= "n/IFoo" (:qn warn)))
    (is (= :add-protocol-method (:op warn)))
    (is (map? (:prediction warn)))))

(deftest oracle-warning-skipped-when-safe
  (let [snip {:content "(defn x [] 1)" :tags ["form:defn" "qn:n/x"]}
        opts (stubs {:qn "n/x" :entry-id "f" :snippet snip
                     :edges {} :entries {}})
        pred (eo/predict-edit-effect {:qn "n/x"} "scope" opts)]
    (is (nil? (eo/oracle-warning pred))
        "non-protocol edit → no warning emitted")))

(deftest oracle-warning-warning-severity-when-protocol-no-impls
  (let [opts (protocol-stubs "n/IZero" 0)
        pred (eo/predict-edit-effect {:qn "n/IZero"} "scope" opts)
        warn (eo/oracle-warning pred)]
    (is (= :carto/edit-effect-warning (:type warn)))
    (is (= :warning (:severity warn))
        "no impacts but poison-cascade present → :warning")))

;; =============================================================================
;; 5. Property tests
;; =============================================================================

(def gen-method-name
  (gen/such-that not-empty
                 (gen/fmap str/join
                           (gen/vector (gen/elements [\a \b \c \d \e \f]) 1 4))))

(defn- mk-protocol-body
  "Build a `(defprotocol IFoo (a [_]) ...)` body string from a method-name set."
  [methods]
  (str "(defprotocol IFoo "
       (str/join " " (for [m (sort methods)] (str "(" m " [_])")))
       ")"))

(defspec protocol-method-names-roundtrips-method-set 30
  (prop/for-all [ms (gen/set gen-method-name {:max-elements 5})]
                (= ms (eo/protocol-method-names (mk-protocol-body ms)))))

(defspec classify-op-add-or-remove-direction 30
  (prop/for-all [a (gen/set gen-method-name {:min-elements 1 :max-elements 4})
                 b (gen/set gen-method-name {:min-elements 1 :max-elements 4})]
                (let [op (eo/classify-op (mk-protocol-body a) (mk-protocol-body b))]
                  (cond
                    (= a b)                                   (= :no-change op)
                    (and (set/superset? b a) (not= a b))      (= :add-protocol-method op)
                    (and (set/superset? a b) (not= a b))      (= :remove-protocol-method op)
                    (and (seq (set/difference a b))
                         (seq (set/difference b a)))          (= :rename-protocol-method op)
                    :else                                     (some? op)))))

(defspec predict-effect-always-returns-canonical-shape 20
  (prop/for-all [n (gen/choose 0 5)]
                (let [opts (protocol-stubs "n/IFoo" n)
                      out  (eo/predict-edit-effect {:qn "n/IFoo"} "scope" opts)
                      pred (get-in out [:edit-effect-oracle :predicts])]
                  (and (map? out)
                       (contains? out :edit-effect-oracle)
                       (= n (:impl-count pred))
                       (= n (count (:defrecord-impacts pred)))
                       (false? (:reload-safe? pred))
                       (= eo/default-poisoning-protocols (:poison-cascade pred))))))
