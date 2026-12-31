(ns hive-carto.cartography.handlers.refactor-tx-edn-test
  "EDN CST edits participate in the same rollback snapshot as Clojure forms."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [clojure.test :refer [deftest is testing]]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.handlers.refactor-tx :as tx]))

(def ^:private original-edn
  "{:lint-as {old/form clojure.core/let} ;; keep this comment\n :hooks {:analyze-call {}}}\n")

(def ^:private original-clj "(ns demo.core)\n\n(defn sample [] 1)\n")

(defn- fixture []
  (let [dir (str (java.nio.file.Files/createTempDirectory
                  "carto-edn-tx" (make-array java.nio.file.attribute.FileAttribute 0)))
        edn-path (str dir "/config.edn")
        clj-path (str dir "/core.clj")]
    (spit edn-path original-edn)
    (spit clj-path original-clj)
    {:dir dir :edn edn-path :clj clj-path}))

(defn- decode [result]
  (json/read-str (:text result) :key-fn keyword))

(defn exercise-edn-tx
  "Run an EDN assoc with an optional second Clojure op or failing EDN op.
   Return stable, observed evidence for golden/property/mutation facets."
  [scenario]
  (let [{:keys [dir edn clj]} (fixture)
        assoc-op {:op :edn-assoc-in :file edn :key-path [":lint-as" "new/form"]
                  :new-body "clojure.core/let"}
        second-op (case scenario
                    :mixed {:op :write-form :file clj :qn "demo.core/sample"
                            :new-body "(defn sample [] 2)"}
                    :rollback {:op :write-form :file (str dir "/missing.clj")
                               :qn "demo.core/sample" :new-body "(defn sample [] 2)"}
                    :bad-edn {:op :edn-assoc-in :file edn :key-path [":hooks"]
                              :new-body "{:unclosed"}
                    nil)
        result (decode (tx/handle-refactor-tx
                         {:scope dir :skip-verify? true
                          :preview? (= scenario :preview)
                          :ops (cond-> [assoc-op] second-op (conj second-op))}))
        current (slurp edn)]
    {:ok? (:ok? result)
     :ops (get-in result [:summary :ops])
     :edn-changed? (not= original-edn current)
     :comment? (str/includes? current ";; keep this comment")
     :value? (= 'clojure.core/let
                (get-in (edn/read-string current) [:lint-as 'new/form]))
     :clj-changed? (not= original-clj (slurp clj))
     :rollback? (:rollback-ok? result)}))

(def ^:private expectations
  {:preview {:ok? true :ops 1 :edn-changed? false :comment? true
             :value? false :clj-changed? false :rollback? nil}
   :mixed {:ok? true :ops 2 :edn-changed? true :comment? true
           :value? true :clj-changed? true :rollback? nil}
   :rollback {:ok? false :ops 2 :edn-changed? false :comment? true
              :value? false :clj-changed? false :rollback? true}
   :bad-edn {:ok? false :ops 2 :edn-changed? false :comment? true
             :value? false :clj-changed? false :rollback? true}})

(deftrifecta edn-assoc-in-transaction
  exercise-edn-tx
  {:golden-path "test/golden/hive-carto/edn-assoc-in-transaction.edn"
   :cases (into {} (map (fn [scenario] [scenario scenario])) (keys expectations))
   :gen (gen/elements (keys expectations))
   :pred (fn [out] (and (:comment? out) (contains? #{true false} (:ok? out))
                        (integer? (:ops out))
                        (if (:ok? out)
                          (= (:edn-changed? out) (:value? out))
                          (and (false? (:edn-changed? out))
                               (true? (:rollback? out))))))
   :num-tests 20
   :mutations [["edn-write-bypasses-transaction"
                (fn [_] {:ok? true :ops 0 :edn-changed? true :comment? false
                         :value? false :clj-changed? false :rollback? nil})]]})

(deftest rejects-malformed-edn-op-before-any-write
  (let [{:keys [dir edn]} (fixture)
        result (decode (tx/handle-refactor-tx
                         {:scope dir :ops [{:op :edn-assoc-in :file edn
                                           :key-path [] :new-body "1"}]}))]
    (is (str/includes? (str (:error result)) "key-path"))
    (is (= original-edn (slurp edn)))))
