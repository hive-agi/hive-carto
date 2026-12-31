(ns hive-carto.carto-editing.write-diff-test
  "Unit tests for write-diff/resolve-fn-name-to-location*.

   Exercises the typed-miss taxonomy without requiring a live KG by
   stubbing `bridges/query-memory` + `wdiff/extract-form` via with-redefs.

   Miss tags covered:
     :resolved/qn-not-indexed
     :resolved/no-ns-tag
     :resolved/file-not-on-disk
     :resolved/form-extract-failed"
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.carto-editing.write-diff :as wdiff]
            [hive-carto.carto-editing.bridges :as bridges]))

;; ============================================================
;; Miss: qn not indexed
;; ============================================================

(deftest resolve*-qn-not-indexed
  (testing "Empty KG lookup → :resolved/qn-not-indexed with hint"
    (with-redefs [bridges/query-memory (fn [& _] [])]
      (let [r (wdiff/resolve-fn-name-to-location* "made.up/qn" "some-pid")]
        (is (= :resolved/qn-not-indexed (:resolved/miss r)))
        (is (nil? (:resolved/loc r)))
        (is (= "made.up/qn" (get-in r [:resolved/data :qn])))
        (is (= "some-pid" (get-in r [:resolved/data :project-id])))
        (is (string? (get-in r [:resolved/data :hint])))))))

;; ============================================================
;; Miss: entry without ns: tag
;; ============================================================

(deftest resolve*-no-ns-tag
  (testing "Entry exists but tags lack ns: → :resolved/no-ns-tag"
    (with-redefs [bridges/query-memory (fn [& _]
                                         [{:id "ent-1"
                                           :tags ["carto" "qn:foo/bar"]}])
                  bridges/extract-tag (fn [_ _] nil)]
      (let [r (wdiff/resolve-fn-name-to-location* "foo/bar" "scope")]
        (is (= :resolved/no-ns-tag (:resolved/miss r)))
        (is (= "ent-1" (get-in r [:resolved/data :entry-id])))
        (is (vector? (get-in r [:resolved/data :tags])))))))

;; ============================================================
;; Miss: file not on disk
;; ============================================================

(deftest resolve*-file-not-on-disk
  (testing "ns-tag resolves but no candidate file exists → :resolved/file-not-on-disk"
    (with-redefs [bridges/query-memory (fn [& _]
                                         [{:id "ent-2"
                                           :project-id "no-such-project"
                                           :tags ["carto" "qn:no.such.ns/fn" "ns:no.such.ns"]}])
                  bridges/extract-tag (fn [prefix _]
                                        (when (= prefix "ns:") "no.such.ns"))
                  bridges/try-resolve (fn [_] nil)]
      (let [r (wdiff/resolve-fn-name-to-location* "no.such.ns/fn" "no-such-project")]
        (is (= :resolved/file-not-on-disk (:resolved/miss r)))
        (is (= "no.such.ns" (get-in r [:resolved/data :ns-tag])))
        (is (vector? (get-in r [:resolved/data :candidates])))
        (is (vector? (get-in r [:resolved/data :roots])))))))

;; ============================================================
;; Miss: short-name not in file (extract-form returns nil)
;; ============================================================

(defn- write-tmp-clj!
  "Create a tmp project-dir/src/<ns-path>.clj with `body`. Returns project-dir."
  [ns-path body]
  (let [project-dir (java.io.File/createTempFile "wdiff-test" "")]
    (.delete project-dir)
    (let [src-dir (java.io.File. project-dir (str "src/" ns-path))]
      (.mkdirs (.getParentFile src-dir)))
    (spit (java.io.File. project-dir (str "src/" ns-path ".clj")) body)
    project-dir))

(deftest resolve*-form-extract-failed
  (testing "File exists but anchor short-name absent → :resolved/form-extract-failed"
    (let [project-dir (write-tmp-clj! "tmpns/core" "(ns tmpns.core)\n(defn other [] 1)\n")
          pid         (.getName project-dir)]
      (try
        (with-redefs [bridges/query-memory (fn [& _]
                                             [{:id "ent-3"
                                               :project-id pid
                                               :tags ["carto" "qn:tmpns.core/missing" "ns:tmpns.core"]}])
                      bridges/extract-tag (fn [prefix _]
                                            (when (= prefix "ns:") "tmpns.core"))
                      bridges/try-resolve (fn [_]
                                            (constantly {:project/path (.getAbsolutePath project-dir)}))
                      ;; Force extract-form to return nil — anchor missing in file.
                      wdiff/extract-form (fn [_ _] nil)]
          (let [r (wdiff/resolve-fn-name-to-location* "tmpns.core/missing" pid)]
            (is (= :resolved/form-extract-failed (:resolved/miss r)))
            (is (= "tmpns.core/missing" (get-in r [:resolved/data :qn])))
            (is (string? (get-in r [:resolved/data :file])))))
        (finally
          ;; Best-effort cleanup
          (doseq [^java.io.File f (reverse (file-seq project-dir))]
            (.delete f)))))))

;; ============================================================
;; Hit: happy path
;; ============================================================

(deftest resolve*-happy-path
  (testing "Valid lookup + file + extract → :resolved/loc with file/line/col"
    (let [project-dir (write-tmp-clj! "tmpns2/core"
                                      "(ns tmpns2.core)\n(defn hello [] :ok)\n")
          pid         (.getName project-dir)]
      (try
        (with-redefs [bridges/query-memory (fn [& _]
                                             [{:id "ent-4"
                                               :project-id pid
                                               :tags ["carto" "qn:tmpns2.core/hello" "ns:tmpns2.core"]}])
                      bridges/extract-tag (fn [prefix _]
                                            (when (= prefix "ns:") "tmpns2.core"))
                      bridges/try-resolve (fn [_]
                                            (constantly {:project/path (.getAbsolutePath project-dir)}))
                      wdiff/extract-form (fn [_ _]
                                           {:form-str "(defn hello [] :ok)"
                                            :start-line 2})]
          (let [r (wdiff/resolve-fn-name-to-location* "tmpns2.core/hello" pid)]
            (is (some? (:resolved/loc r)))
            (is (nil? (:resolved/miss r)))
            (is (= 2 (get-in r [:resolved/loc :line])))
            (is (= "ent-4" (get-in r [:resolved/loc :entry-id])))))
        (finally
          (doseq [^java.io.File f (reverse (file-seq project-dir))]
            (.delete f)))))))

(deftest resolve*-file-tag-fast-path
  (testing "Indexed file: tag resolves directly — no ns->path derivation (cljel under nested source root)"
    (let [dir  (java.io.File/createTempFile "wdiff-ftag" "")
          _    (.delete dir)
          _    (.mkdirs (java.io.File. dir "src/cljel/tmpns"))
          f    (java.io.File. dir "src/cljel/tmpns/core.cljel")
          _    (spit f "(ns tmpns.core)\n(defn hello [] :ok)\n")
          path (.getAbsolutePath f)]
      (try
        (with-redefs [bridges/query-memory (fn [& _]
                                             [{:id "ent-ft"
                                               :project-id "no-such-project"
                                               :tags ["carto" "qn:tmpns.core/hello"
                                                      "ns:tmpns.core"
                                                      (str "file:" path) "line:2"]}])]
          (let [r (wdiff/resolve-fn-name-to-location* "tmpns.core/hello" "no-such-project")]
            (is (some? (:resolved/loc r)))
            (is (= path (get-in r [:resolved/loc :file])))
            (is (= 2 (get-in r [:resolved/loc :line])))
            (is (= "ent-ft" (get-in r [:resolved/loc :entry-id])))))
        (finally
          (doseq [^java.io.File g (reverse (file-seq dir))]
            (.delete g)))))))

(deftest resolve*-semantic-content-fast-path
  (testing "Semantic dependency entries resolve from indexed content, not config syntax"
    (let [content "(dependency-call reagent.core/with-let {:source :clj-kondo/lint-as})"]
      (with-redefs [bridges/query-memory
                    (fn [& _]
                      [{:id "semantic-1"
                        :content content
                        :tags ["carto" "qn:reagent.core/with-let"
                               "ns:reagent.core" "source:semantic"]}])]
        (let [r (wdiff/resolve-fn-name-to-location*
                 "reagent.core/with-let" "consumer")]
          (is (= content (get-in r [:resolved/loc :form-text])))
          (is (= "semantic-1" (get-in r [:resolved/loc :entry-id])))
          (is (nil? (get-in r [:resolved/loc :file]))))))))

(deftest resolve*-file-tag-line-fallback
  (testing "edn pseudo-ns entry: short-name never matches, line: tag extraction resolves"
    (let [dir  (java.io.File/createTempFile "wdiff-edn" "")
          _    (.delete dir)
          _    (.mkdirs dir)
          f    (java.io.File. dir "config.edn")
          _    (spit f "{:services {:scheduler {:enabled true}}\n :other 2}\n")
          path (.getAbsolutePath f)]
      (try
        (with-redefs [bridges/query-memory (fn [& _]
                                             [{:id "ent-edn"
                                               :project-id "no-such-project"
                                               :tags ["carto" "qn:config.edn/:services>:scheduler>:enabled"
                                                      "ns:config.edn"
                                                      (str "file:" path) "line:1"]}])]
          (let [r (wdiff/resolve-fn-name-to-location* "config.edn/:services>:scheduler>:enabled" "no-such-project")]
            (is (some? (:resolved/loc r)))
            (is (= path (get-in r [:resolved/loc :file])))
            (is (string? (get-in r [:resolved/loc :form-text])))
            (is (.contains ^String (get-in r [:resolved/loc :form-text]) ":scheduler"))))
        (finally
          (doseq [^java.io.File g (reverse (file-seq dir))]
            (.delete g)))))))

;; ============================================================
;; Wrapper: resolve-fn-name-to-location returns bare loc OR nil
;; ============================================================

(deftest wrapper-returns-loc-or-nil
  (testing "Back-compat wrapper drops typed-miss reason"
    (with-redefs [bridges/query-memory (fn [& _] [])]
      (is (nil? (wdiff/resolve-fn-name-to-location "no/such" "pid"))))))
