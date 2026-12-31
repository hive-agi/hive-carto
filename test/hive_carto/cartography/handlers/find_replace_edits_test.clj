(ns hive-carto.cartography.handlers.find-replace-edits-test
  "find-replace with :edits: several edits to ONE file run as one text
   transaction and the file's tier judges only the final bytes, so a file with
   several merge-conflict hunks can be resolved although no single hunk's edit
   leaves it parseable. an earlier bug report.
   Everything here is a preview: no journal, no index, the file stays as is."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.files-fanout :as fanout]
            [hive-carto.cartography.handlers.text-tx :as text-tx]))

;; Each side of a hunk closes the form, so every unresolved hunk leaves one
;; stray ")" in the file. Resolving ONE hunk still leaves the other's stray
;; ")": only the fully resolved file parses.
(def ^:private hunk-1 "<<<<<<< HEAD\n  1)\n=======\n  2)\n>>>>>>> branch\n")
(def ^:private hunk-2 "<<<<<<< HEAD\n  3)\n=======\n  4)\n>>>>>>> branch\n")

(def ^:private conflicted
  (str "(ns demo)\n(defn a []\n" hunk-1 "(defn b []\n" hunk-2))

(defn- with-file [content f]
  (let [d    (doto (io/file (System/getProperty "java.io.tmpdir")
                            (str "fr-edits-" (System/nanoTime)))
               .mkdirs)
        file (io/file d "demo.clj")]
    (spit file content)
    (try (f (.getPath file))
         (finally (run! #(.delete ^java.io.File %) (reverse (file-seq d)))))))

(deftest edits-compile-to-one-find-replace-op-each
  (is (= [{:op :find-replace :file "/x" :find "a" :replace "b"}
          {:op :find-replace :file "/x" :find "c" :replace "d" :expect 2}]
         (fanout/compile-edit-ops "/x" [{:find "a" :replace "b"}
                                        {"find" "c" "replace" "d" "expect" 2}]))))

(deftest edits-given-needs-a-non-empty-vector
  (is (true? (fanout/edits-given? {:edits [{:find "a" :replace "b"}]})))
  (is (false? (fanout/edits-given? {:edits []})))
  (is (false? (fanout/edits-given? {:edits "x"})))
  (is (false? (fanout/edits-given? {}))))

(deftest one-hunk-alone-is-rejected-by-the-tier-but-both-together-pass
  (with-file conflicted
    (fn [path]
      (testing "the old behaviour: a single hunk's edit leaves the file unparseable"
        (let [out (text-tx/run-text-tx!
                   [{:op :find-replace :file path :find hunk-1 :replace "  1)\n"}]
                   {:preview? true})]
          (is (false? (:ok? out)) (pr-str out))))
      (testing "both hunks in one transaction: only the final bytes are judged"
        (let [out (text-tx/run-text-tx!
                   (fanout/compile-edit-ops path [{:find hunk-1 :replace "  1)\n"}
                                                  {:find hunk-2 :replace "  4)\n"}])
                   {:preview? true})]
          (is (true? (:ok? out)) (pr-str out))
          (is (= 2 (count (:results out))))
          (is (= [path] (:files-changed out))))))))

(deftest handle-edits-previews-and-leaves-the-file-alone
  (with-file conflicted
    (fn [path]
      (let [out (fanout/handle-find-replace
                 {:file path
                  :edits [{:find hunk-1 :replace "  1)\n"}
                          {:find hunk-2 :replace "  4)\n"}]})]
        (is (re-find #"\"ok\?\":true" (:text out)) (pr-str out))
        (is (= conflicted (slurp path)) "preview writes nothing")))))

(deftest a-failing-edit-refuses-the-whole-transaction
  (with-file conflicted
    (fn [path]
      (let [out (text-tx/run-text-tx!
                 (fanout/compile-edit-ops path [{:find hunk-1 :replace "  1)\n"}
                                                {:find "no such text" :replace "x"}])
                 {:preview? true})]
        (is (false? (:ok? out)))
        (is (= 1 (:failed-op out)))
        (is (= conflicted (slurp path)))))))
