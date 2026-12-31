(ns hive-carto.cartography.handlers.form-ops-create-test
  "handle-create-file must self-index the new file. Carto scan enumerates
   source files from LSP var-defs, which lag a just-created file, so the
   create-file command synchronously indexes the one file from its on-disk
   outline. Without that sequencing boundary, a new namespace stays
   unresolved until an asynchronous sidecar catches up.
   (Task: carto new-file indexing.)"
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-dsl.result :as r]))

(defn- tmp-path []
  (str (System/getProperty "java.io.tmpdir")
       "/form-ops-create-" (System/nanoTime) ".clj"))

(def ^:private tmp-scope (System/getProperty "java.io.tmpdir"))

(deftest create-file-indexes-one-file-before-return
  (testing "on success single-file indexing completes before create returns"
    (let [path    (tmp-path)
          rescans (atom [])]
      (binding [form-ops/*create-file-apply* (fn [_patch _opts]
                                              (r/ok {:ops-executed 1
                                                     :files-changed [path]}))
                form-ops/*create-file-index* (fn [ev]
                                              (swap! rescans conj ev)
                                              {:ok? true
                                               :mode :single-file})]
        (form-ops/handle-create-file {:path path
                                      :content "(ns x)\n\n(defn a [] 1)\n"
                                      :scope tmp-scope})
        (is (= 1 (count @rescans)) "exactly one immediate index ran")
        (is (= path (:file (first @rescans))) "index targets the new file")))))

(deftest create-file-preview-does-not-index
  (testing "preview? dry-run dispatches no re-scan (nothing written to index)"
    (let [path    (tmp-path)
          rescans (atom [])]
      (binding [form-ops/*create-file-apply* (fn [_ _] (r/ok {:preview? true}))
                form-ops/*create-file-index* (fn [ev] (swap! rescans conj ev))]
        (form-ops/handle-create-file {:path path :content "(ns x)"
                                      :scope tmp-scope :preview? true})
        (is (empty? @rescans) "no indexing on preview")))))

(deftest create-file-failure-does-not-index
  (testing "a failed apply-patch! dispatches no re-scan"
    (let [path    (tmp-path)
          rescans (atom [])]
      (binding [form-ops/*create-file-apply* (fn [_ _] (r/err :create-file-failed {:reason :x}))
                form-ops/*create-file-index* (fn [ev] (swap! rescans conj ev))]
        (form-ops/handle-create-file {:path path :content "(ns x)" :scope tmp-scope})
        (is (empty? @rescans) "no indexing when creation fails")))))

(deftest create-file-index-failure-is-an-explicit-partial-create
  (testing "file creation is not reported fully successful when indexing fails"
    (let [path (tmp-path)]
      (binding [form-ops/*create-file-apply* (fn [_ _]
                                               (r/ok {:ops-executed 1
                                                      :files-changed [path]}))
                form-ops/*create-file-index* (fn [_]
                                               {:ok? false
                                                :mode :single-file
                                                :error "backend unavailable"})]
        (let [text (:text (form-ops/handle-create-file
                           {:path path :content "(ns x)" :scope tmp-scope}))]
          (is (some? (re-find #"\"ok\?\":false" text)))
          (is (some? (re-find #"\"file-created\?\":true" text)))
          (is (some? (re-find #"not yet guaranteed to resolve" text))))))))

(deftest create-file-accepts-file-alias-alone
  (testing ":file alone addresses the new file — :path is not also required"
    (let [path    (tmp-path)
          rescans (atom [])]
      (binding [form-ops/*create-file-apply* (fn [_ _] (r/ok {:ops-executed 1
                                                               :files-changed [path]}))
                form-ops/*create-file-index* (fn [ev]
                                               (swap! rescans conj ev)
                                               {:ok? true})]
        (let [res (form-ops/handle-create-file {:file    path
                                                :content "(ns x)\n\n(defn a [] 1)\n"
                                                :scope   tmp-scope})]
          (is (nil? (re-find #"Provide 'path'" (:text res)))
              ":file alone must not trip the missing-path refusal")
          (is (some? (re-find (re-pattern (java.util.regex.Pattern/quote
                                           (.getName (java.io.File. ^String path))))
                              (:text res)))
              "the result echoes the :file-addressed path")
          (is (= [path] (mapv :file @rescans))
              "re-scan targets the file named by the :file alias"))))))

(deftest create-file-prefers-path-over-file-alias
  (testing "when both are given :path wins and :file is ignored"
    (let [path    (tmp-path)
          other   (tmp-path)
          rescans (atom [])]
      (binding [form-ops/*create-file-apply* (fn [_ _] (r/ok {:ops-executed 1
                                                               :files-changed [path]}))
                form-ops/*create-file-index* (fn [ev]
                                               (swap! rescans conj ev)
                                               {:ok? true})]
        (form-ops/handle-create-file {:path path :file other
                                      :content "(ns x)\n" :scope tmp-scope})
        (is (= [path] (mapv :file @rescans)) ":path takes precedence")))))

(deftest create-file-refusal-names-both-param-spellings
  (testing "with neither :path nor :file the refusal names the alias too"
    (let [res (form-ops/handle-create-file {:content "(ns x)\n" :scope tmp-scope})]
      (is (some? (re-find #"'path'" (:text res))))
      (is (some? (re-find #"'file'" (:text res)))
          "the error must hint that :file was an option"))))
(def ^:private unmatched-delimiter
  "Readable forms, then one stray `)` -- a prefix-indexing scan accepts it."
  "(ns x)\n\n(defn a [] 1)\n\n(defn b [] (a)))\n")

(deftest create-file-refuses-malformed-clojure-before-any-effect
  (testing "a reader error is reported with line:col, and nothing is written or indexed"
    (let [path    (tmp-path)
          applied (atom [])
          rescans (atom [])]
      (binding [form-ops/*create-file-apply* (fn [p o]
                                               (swap! applied conj [p o])
                                               (r/ok {:ops-executed 1
                                                      :files-changed [path]
                                                      :verified? true}))
                form-ops/*create-file-index* (fn [ev]
                                               (swap! rescans conj ev)
                                               {:ok? true})]
        (let [text (:text (form-ops/handle-create-file
                           {:path path :content unmatched-delimiter
                            :scope tmp-scope}))]
          (is (re-find #"\"ok\?\":false" text))
          (is (re-find #"\"verified\?\":false" text))
          (is (re-find #"\"file-created\?\":false" text))
          (is (re-find #"\"line\":5" text))
          (is (re-find #"\"col\":17" text))
          (is (re-find #"Unmatched delimiter" text))
          (is (empty? @applied) "no patch reached the filesystem")
          (is (empty? @rescans) "the index was not touched")
          (is (not (.exists (java.io.File. ^String path)))
              "file and index agree: neither knows the file"))))))

(deftest create-file-preview-also-refuses-malformed-clojure
  (let [applied (atom 0)]
    (binding [form-ops/*create-file-apply* (fn [_ _] (swap! applied inc) (r/ok {:preview? true}))]
      (let [text (:text (form-ops/handle-create-file
                         {:path (tmp-path) :content "(ns x" :scope tmp-scope
                          :preview? true}))]
        (is (re-find #"\"ok\?\":false" text))
        (is (zero? @applied) "a preview cannot promise a file that will not read")))))

(deftest create-file-does-not-reader-check-other-languages
  (let [path    (str (System/getProperty "java.io.tmpdir")
                     "/form-ops-create-" (System/nanoTime) ".md")
        applied (atom 0)]
    (binding [form-ops/*create-file-apply* (fn [_ _] (swap! applied inc)
                                             (r/ok {:ops-executed 1}))
              form-ops/*create-file-index* (fn [_] {:ok? true})]
      (form-ops/handle-create-file {:path path :content "notes (with a stray )"
                                    :scope tmp-scope})
      (is (= 1 @applied)))))
