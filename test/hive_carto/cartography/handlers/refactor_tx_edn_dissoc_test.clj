(ns hive-carto.cartography.handlers.refactor-tx-edn-dissoc-test
  "EDN key-path removal joins the refactor-tx snapshot/rollback with Clojure forms."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [clojure.test :refer [deftest is]]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.handlers.refactor-tx :as tx]))

(def ^:private original-edn
  "{:lint-as {old/form clojure.core/let} ;; keep this comment\n :hooks {:analyze-call {}}}\n")

(def ^:private original-clj "(ns demo.core)\n\n(defn sample [] 1)\n")

(defn- fixture []
  (let [dir (str (java.nio.file.Files/createTempDirectory
                  "carto-edn-dissoc-tx" (make-array java.nio.file.attribute.FileAttribute 0)))
        edn-path (str dir "/config.edn")
        clj-path (str dir "/core.clj")]
    (spit edn-path original-edn)
    (spit clj-path original-clj)
    {:dir dir :edn edn-path :clj clj-path}))

(defn- decode [result]
  (json/read-str (:text result) :key-fn keyword))

(defn exercise-edn-dissoc-tx
  "Run an EDN dissoc with an optional second Clojure op or an absent key.
   Return stable, observed evidence for golden/property/mutation facets."
  [scenario]
  (let [{:keys [dir edn clj]} (fixture)
        dissoc-op {:op :edn-dissoc-in :file edn
                   :key-path (if (= scenario :absent)
                               [":lint-as" "never/there"]
                               [":lint-as" "old/form"])}
        second-op (case scenario
                    :mixed {:op :write-form :file clj :qn "demo.core/sample"
                            :new-body "(defn sample [] 2)"}
                    :rollback {:op :write-form :file (str dir "/missing.clj")
                               :qn "demo.core/sample" :new-body "(defn sample [] 2)"}
                    nil)
        result (decode (tx/handle-refactor-tx
                         {:scope dir :skip-verify? true
                          :preview? (= scenario :preview)
                          :ops (cond-> [dissoc-op] second-op (conj second-op))}))
        current (slurp edn)
        parsed (edn/read-string current)]
    {:ok? (:ok? result)
     :ops (get-in result [:summary :ops])
     :edn-changed? (not= original-edn current)
     :comment? (str/includes? current ";; keep this comment")
     :removed? (not (contains? (:lint-as parsed) 'old/form))
     :sibling? (= {:analyze-call {}} (:hooks parsed))
     :clj-changed? (not= original-clj (slurp clj))
     :rollback? (:rollback-ok? result)}))

(def ^:private scenarios [:preview :mixed :rollback :absent])

(deftrifecta edn-dissoc-in-transaction
  exercise-edn-dissoc-tx
  {:golden-path "test/golden/hive-carto/edn-dissoc-in-transaction.edn"
   :cases (into {} (map (fn [scenario] [scenario scenario])) scenarios)
   :gen (gen/elements scenarios)
   :pred (fn [out] (and (:comment? out) (:sibling? out)
                        (integer? (:ops out))
                        (if (:ok? out)
                          (= (:edn-changed? out) (:removed? out))
                          (and (false? (:edn-changed? out))
                               (true? (:rollback? out))))))
   :num-tests 20
   :mutations [["edn-dissoc-bypasses-transaction"
                (fn [_] {:ok? true :ops 0 :edn-changed? true :comment? false
                         :removed? true :sibling? false :clj-changed? false
                         :rollback? nil})]]})

(deftest rejects-malformed-edn-dissoc-op-before-any-write
  (let [{:keys [dir edn]} (fixture)
        empty-path (decode (tx/handle-refactor-tx
                             {:scope dir :ops [{:op :edn-dissoc-in :file edn :key-path []}]}))
        not-edn (decode (tx/handle-refactor-tx
                          {:scope dir :ops [{:op :edn-dissoc-in :file (str dir "/core.clj")
                                             :key-path [":a"]}]}))]
    (is (str/includes? (str (:error empty-path)) "key-path"))
    (is (str/includes? (str (:error not-edn)) ".edn"))
    (is (= original-edn (slurp edn)))))
