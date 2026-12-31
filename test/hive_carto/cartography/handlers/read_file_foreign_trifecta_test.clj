(ns hive-carto.cartography.handlers.read-file-foreign-trifecta-test
  "A foreign read keeps the file's scope and literal text alongside KG context."
  (:require [clojure.test.check.generators :as gen]
            [hive-carto.cartography.handlers.read-file :as read-file]
            [hive-carto.carto-editing.read-file :as rf]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn foreign-read-contract
  "Pure envelope projection: explicit scope wins; a source read cannot erase
   forms, relations, or a deleted-file warning."
  [{:keys [explicit? missing? raw?]}]
  (let [path "/tmp/foreign/src/lib.rs"
        scope (read-file/effective-scope
               {:file path :scope (when explicit? "chosen") :inferred "foreign"})
        result {:scope scope :forms [{:qn "foreign/lib"}]
                :relations {:fan-in 1} :file-missing? missing?}
        result (if raw? result
                 (read-file/attach-foreign-source
                  result {:text "// important\nfn lib() {}" :line-count 2}))]
    (select-keys result [:scope :forms :relations :file-missing? :text :line-count])))

(deftrifecta foreign-read-envelope-contract
  hive-carto.cartography.handlers.read-file-foreign-trifecta-test/foreign-read-contract
  {:golden-path "test/golden/hive-carto/read-file-foreign.edn"
   :cases {:inferred {:explicit? false :missing? false :raw? false}
           :explicit {:explicit? true :missing? false :raw? false}
           :deleted  {:explicit? false :missing? true :raw? false}
           :raw      {:explicit? false :missing? false :raw? true}}
   :gen (gen/hash-map :explicit? gen/boolean :missing? gen/boolean :raw? gen/boolean)
   :pred #(and (= [{:qn "foreign/lib"}] (:forms %))
               (= {:fan-in 1} (:relations %))
               (if (:file-missing? %)
                 (not (contains? % :text))
                 true))
   :num-tests 30
   :mutations [["silently-omit-source"
                (fn [{:keys [explicit? missing?]}]
                  {:scope (if explicit? "chosen" "foreign")
                   :forms [{:qn "foreign/lib"}] :relations {:fan-in 1}
                   :file-missing? missing?})]
               ["use-server-scope"
                (fn [_] {:scope "hive-mcp" :forms [{:qn "foreign/lib"}]
                         :relations {:fan-in 1}})]]})

(defn raw-foreign-region
  "Read actual bytes through the source adapter and append to a context payload."
  [text]
  (let [f (doto (java.io.File/createTempFile "carto-foreign-source" ".rs")
            (.deleteOnExit))]
    (spit f text)
    (let [result (read-file/attach-foreign-source
                  {:forms [{:qn "demo/f"}] :relations {:fan-in 1}}
                  (rf/raw-source (.getAbsolutePath f) [1 1]))]
      (select-keys result [:forms :relations :text :line-count]))))

(deftrifecta foreign-read-region-contract
  hive-carto.cartography.handlers.read-file-foreign-trifecta-test/raw-foreign-region
  {:golden-path "test/golden/hive-carto/read-file-foreign-region.edn"
   :cases {:comments "// preserve this\nfn f() {}\n"
           :plain "fn f() {}\n"}
   :gen (gen/elements ["// preserve this\nfn f() {}\n" "fn f() {}\n"])
   :pred #(and (= [{:qn "demo/f"}] (:forms %))
               (= {:fan-in 1} (:relations %))
               (string? (:text %)) (pos? (:line-count %)))
   :num-tests 10
   :mutations [["drop-literal-text"
                (fn [_] {:forms [{:qn "demo/f"}]
                         :relations {:fan-in 1} :line-count 2})]]})