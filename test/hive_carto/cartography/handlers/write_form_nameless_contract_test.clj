(ns hive-carto.cartography.handlers.write-form-nameless-contract-test
  "write-form addresses a nameless top-level (m/=> f schema) form by :file +
   :target-line, with no qn, and the advertised :target-line description
   says so. Hypothesis 20261020185226-7febe580."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-carto.cartography.op-schemas :as op-schemas]
            [malli.core :as m]))

(def ^:private src
  (str "(ns scratch.contract (:require [malli.core :as m]))\n"
       "\n"
       "(defn f [x] x)\n"
       "\n"
       "(m/=> f [:=> [:cat :int] :int])\n"))

(deftest a-nameless-contract-form-is-rewritten-by-file-and-line
  (let [f (doto (java.io.File/createTempFile "nameless-contract-" ".clj") .deleteOnExit)]
    (spit f src)
    (let [resp (form-ops/handle-semantic-write-form
                {:file (.getPath f) :target-line 5
                 :new-body "(m/=> f [:=> [:cat :string] :string])"})]
      (is (not (:isError resp)) (pr-str resp))
      (is (str/includes? (slurp f) "(m/=> f [:=> [:cat :string] :string])"))
      (is (str/includes? (slurp f) "(defn f [x] x)") "the neighbouring form is untouched"))))

(deftest the-write-form-target-line-description-names-the-nameless-mode
  (let [own    (some (fn [[k props]] (when (= :target-line k) (:description props)))
                     (m/children (m/schema (get op-schemas/schemas :carto/write-form-args))))
        shared (get op-schemas/shared-param-docs :target-line)]
    (doseq [desc [own shared]]
      (is (string? desc))
      (is (str/includes? desc "nameless") desc))
    (is (not (str/includes? own "(requires target-col)")) own)))
