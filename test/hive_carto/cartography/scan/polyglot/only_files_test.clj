;; `:only-files` restricts what a polyglot scan WRITES: the provider still
;; reads its whole module, the promoter keeps only the named files' outlines,
;; and the boundary drops the barren walk so nothing outside them is hashed.
(ns hive-carto.cartography.scan.polyglot.only-files-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan.polyglot.index :as index]
            [hive-carto.cartography.scan.polyglot.pipeline :as pipeline]
            [hive-carto.cartography.scan.polyglot.ports :as ports]))

(def ^:private outlines
  [{:file "src/a.zig" :module "src.a" :lang :zig :forms [{:name "a" :qn "src.a/a"}]}
   {:file "src/b.zig" :module "src.b" :lang :zig :forms [{:name "b" :qn "src.b/b"}]}
   {:file "pkg/c.go"  :module "pkg"   :lang :go  :forms [{:name "C" :qn "pkg/C"}]}])

(deftest select-outlines-keeps-only-the-named-files
  (testing "nil keeps everything"
    (is (= outlines (pipeline/select-outlines "/root" nil outlines))))
  (testing "relative and absolute spellings both select"
    (is (= [(first outlines)] (pipeline/select-outlines "/root" #{"src/a.zig"} outlines)))
    (is (= [(last outlines)] (pipeline/select-outlines "/root" #{"/root/pkg/c.go"} outlines))))
  (testing "an empty selection keeps nothing"
    (is (= [] (pipeline/select-outlines "/root" #{} outlines)))))

(defrecord RowsAnalyzer [rows]
  ports/IPolyglotAnalyzer
  (-provider-id [_] :rows)
  (-available? [_] true)
  (-row-spec [_] {:node {:label "label" :name "name" :qn "id" :file "file" :line "line"
                         :exported "exported" :module "module"}
                  :edge {:from "from" :to "to"}
                  :label->kind {"Function" :function}
                  :default-kind nil})
  (-ensure-index! [_ _ _] {:handle "h" :indexed? true :nodes (count rows) :edges 0})
  (-nodes [_ _] rows)
  (-edges [_ _] {:rows [] :skipped []}))

(def ^:private rows
  [{"label" "Function" "name" "a" "id" "src.a/a" "file" "src/a.zig" "line" "1" "exported" "true" "module" "src.a"}
   {"label" "Function" "name" "b" "id" "src.b/b" "file" "src/b.zig" "line" "1" "exported" "true" "module" "src.b"}])

(deftest the-pipeline-promotes-only-the-named-files
  (let [full (pipeline/analyze-project! (->RowsAnalyzer rows) "/root" {})
        one  (pipeline/analyze-project! (->RowsAnalyzer rows) "/root" {:only-files #{"src/b.zig"}})]
    (is (= 2 (count (:outlines (:ok full)))))
    (is (= ["src/b.zig"] (mapv :file (:outlines (:ok one)))))
    (is (= #{"src.b/b"} (set (keys (:entries (:ok one)))))
        "only the named file's declarations become entries")))

(deftest the-boundary-drops-the-barren-walk-under-only-files
  ;; index-scan! is DIP'd, so intercept the deps and read what reached it
  (let [seen (atom nil)]
    (with-redefs [index/index-scan! (fn [deps _scan] (reset! seen deps) {:files 0})]
      (index/scan-polyglot! {:project-id "acme@feat~x" :project-dir "/root"
                             :analyzer (->RowsAnalyzer rows)
                             :opts {:only-files #{"src/b.zig"}}})
      (is (nil? (:walk-fn @seen))
          "a delta scan must not hash the whole tree as barren")
      (index/scan-polyglot! {:project-id "acme" :project-dir "/root"
                             :analyzer (->RowsAnalyzer rows)
                             :opts {}})
      (is (ifn? (:walk-fn @seen)) "a whole-scope scan keeps it"))))
