(ns hive-carto.carto-editing.extract-helper-proof-test
  "Proof-boundary tests for Carto's extract-helper command.

   Malli + Typed Clojure prove command-shape composition. Ansatz proves the
   CartoPatch concatenation law used by the plan. Neither is a claim that an
   arbitrary extracted helper is behaviourally equivalent to its source."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-carto.artisan.carto.algebra.laws :as laws]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.carto-editing.extract-helper :as extract]
            [hive-carto.cartography.op-schemas :as op-schemas]
            [hive-carto.cartography.verify.ansatz-port :as ansatz]
            [hive-spi.schema.registry :as registry]
            [malli.core :as m]))

(def ^:private extract-input
  {:target-ns "fixture.shared"
   :target-file "/tmp/fixture/shared.clj"
   :target-exists? false
   :helper-body "(defn byte-array? [x] (bytes? x))"
   :caller-rewrites [{:qn "fixture.a/call"
                      :file "/tmp/fixture/a.clj"
                      :new-body "(defn call [x] (shared/byte-array? x))"}]
   :delete-qns [{:qn "fixture.a/byte-array?"
                 :file "/tmp/fixture/a.clj"}]
   :require-as "shared"})

(def ^:private typed-witness-path
  "dev-typed/hive_carto/carto_editing/typed_extract_helper.clj")

(defn- typed-checker []
  (try
    (requiring-resolve 'typed.clojure/check-ns-clj)
    (catch Throwable _ nil)))

(defn- typed-witness-file []
  (let [test-file (some-> (io/resource
                            "hive_carto/carto_editing/extract_helper_proof_test.clj")
                           io/file)
        project   (when test-file
                    (nth (iterate #(.getParentFile ^java.io.File %) test-file) 4))
        paths     [typed-witness-path
                   (str "hive-carto/" typed-witness-path)
                   (some-> project (io/file typed-witness-path))
                   ;; Carto's hot test runner lives in the sibling hive-mcp
                   ;; project, so a test resource is not always visible here.
                   (io/file (System/getProperty "user.dir")
                            ".." "hive-carto" typed-witness-path)]]
    (some (fn [path]
            (when path
              (let [candidate (io/file path)]
                (when (.isFile candidate) candidate))))
          paths)))

(deftest malli-wire-contract-and-domain-policy-are-separate
  (op-schemas/install!)
  (let [wire-schema (registry/schema :carto/extract-helper-args)
        planned     (extract/plan extract-input)
        invalid     (extract/plan (assoc extract-input :target-ns "  "))]
    (testing "the public Carto command has a registered Malli wire contract"
      (is (some? wire-schema))
      (is (m/validate wire-schema extract-input)))
    (testing "domain policy rejects a blank target namespace after wire validation"
      (is (r/ok? planned))
      (is (r/err? invalid))
      (is (= :invalid-extract-helper (:error invalid)))
      (is (= :target-ns (:field invalid))))))

(deftest extract-plan-composes-through-patch-associativity
  (let [planned       (extract/plan extract-input)
        compiled      (get-in planned [:ok :patch])
        [a b c & tail] (patch/flatten-patch compiled)
        rest-patch    (apply patch/concat-patch tail)
        left          (patch/concat-patch (patch/concat-patch a b)
                                           (patch/concat-patch c rest-patch))
        right         (patch/concat-patch a
                                           (patch/concat-patch b
                                                               (patch/concat-patch c rest-patch)))]
    (is (r/ok? planned))
    (testing "compiler emits one ordered atomic transaction"
      (is (= [:patch/create-file :patch/insert-form :patch/add-require
              :patch/replace-form :patch/delete-form]
             (mapv :adt/variant (patch/flatten-patch compiled)))))
    (testing "only patch-tree grouping is certified here, not helper semantics"
      (is (= (patch/flatten-patch left)
             (patch/flatten-patch right))))))

(deftest ansatz-witness-is-for-patch-algebra-only
  (let [law-id  :monoid/associativity
        law     (laws/by-id law-id)
        verdict (ansatz/prover {:law law-id})]
    (testing "the chosen law is a direction-faithful patch composition theorem"
      (is (:law/preserves-behavior? law))
      (is (= 'pconcat_assoc (get ansatz/law->theorem law-id))))
    (testing "there is no extraction-specific semantic theorem to overclaim"
      (is (not (contains? ansatz/law->theorem :carto/extract-helper))))
    (if (ansatz/available?)
      (is (= :ok (:status verdict)) (pr-str verdict))
      (is (= :skip (:status verdict)) (pr-str verdict)))))

(deftest typed-witness-remains-schema-derived
  (if-let [check-ns (and (io/resource "hive_carto/carto_editing/typed_extract_helper.clj")
                         (typed-checker))]
    (is (= :ok (check-ns 'hive-carto.carto-editing.typed-extract-helper)))
    (let [witness (typed-witness-file)]
      (is (some? witness))
      (when witness
        (is (str/includes? (slurp witness)
                           "defalias-schema ExtractHelperArgs :carto/extract-helper-args"))))))
