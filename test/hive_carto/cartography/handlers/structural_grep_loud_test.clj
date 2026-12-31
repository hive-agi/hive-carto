(ns hive-carto.cartography.handlers.structural-grep-loud-test
  "Loud-failure contract of handle-structural-grep: nonexistent paths and
   zero-file expansions are errors, never a silent count 0."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.handlers.structural :as hs]
            [clojure.string :as str]))

(defn- parse-result
  "Unwraps the text-result/error-result envelope: {:type \"text\" :text <json>}."
  [r]
  (when-let [t (:text r)]
    (json/read-str t :key-fn keyword)))

(deftest nonexistent-path-is-a-loud-error
  (let [r (parse-result
           (hs/handle-structural-grep
            {:paths ["/nope/definitely-missing-dir-sg-loud-test"]}))]
    (is (string? (:error r)))
    (is (re-find #"not found on disk" (:error r)))))

(deftest dir-with-no-clojure-files-is-a-loud-error
  (let [d (.toFile (java.nio.file.Files/createTempDirectory
                    "sg-loud-empty-"
                    (make-array java.nio.file.attribute.FileAttribute 0)))
        r (parse-result
           (hs/handle-structural-grep {:paths [(.getAbsolutePath d)]}))]
    (is (string? (:error r)))
    (is (re-find #"no Clojure source files" (:error r)))))

(deftest file-path-searches-that-single-file
  (let [f (java.io.File/createTempFile "sg-loud-file-" ".clj")]
    (spit f "(ns tmp.one)\n(deftest t1 :x)\n(defn f1 [x] x)")
    (testing "a FILE entry in :paths is a single-file walk with honest file-count"
      (let [r (parse-result
               (hs/handle-structural-grep {:paths [(.getAbsolutePath f)]
                                           :form-type "deftest"}))]
        (is (= 1 (:count r)))
        (is (= 1 (:file-count r)))
        (is (= "t1" (-> r :matches first :name)))))))

(deftest literal-metachar-miss-carries-a-glob-hint
  (let [f  (java.io.File/createTempFile "sg-hint-" ".clj")
        fp (.getAbsolutePath f)]
    (spit f "(ns tmp.two)\n(defn splice-form-at [x] x)")
    (testing "a metachar name-pattern in the default literal mode misses LOUDLY"
      (let [r (parse-result (hs/handle-structural-grep
                             {:paths [fp] :name-pattern "*splice*"}))]
        (is (= 0 (:count r)))
        (is (str/includes? (str (:hint r)) "match-mode"))))
    (testing ":match-mode glob finds it and carries no hint"
      (let [r (parse-result (hs/handle-structural-grep
                             {:paths [fp] :name-pattern "*splice*" :match-mode "glob"}))]
        (is (= 1 (:count r)))
        (is (= "splice-form-at" (-> r :matches first :name)))
        (is (nil? (:hint r)))))))

;; =============================================================================
;; :limit caps the result; an uncapped grep otherwise blows the token budget
;;
;; =============================================================================

(defn- spit-n-defns
  "Write a temp .clj file of `n` distinct defns and return its absolute path."
  [n]
  (let [f (java.io.File/createTempFile "sg-limit-" ".clj")]
    (spit f (str "(ns tmp.many)\n"
                 (str/join "\n" (for [i (range n)]
                                  (str "(defn f" i " [x] x)")))))
    (.getAbsolutePath f)))

(deftest limit-caps-and-reports-truncation
  (let [fp (spit-n-defns 30)]
    (testing "an explicit :limit caps :matches, reports the true :total and :truncated?"
      (let [r (parse-result (hs/handle-structural-grep
                             {:paths [fp] :form-type "defn" :limit 5}))]
        (is (= 5 (:count r)))
        (is (= 5 (count (:matches r))))
        (is (= 30 (:total r)))
        (is (= 5 (:limit r)))
        (is (true? (:truncated? r)))))
    (testing "a :limit at or above the total is not truncated"
      (let [r (parse-result (hs/handle-structural-grep
                             {:paths [fp] :form-type "defn" :limit 100}))]
        (is (= 30 (:count r)))
        (is (= 30 (:total r)))
        (is (false? (:truncated? r)))))))

(deftest omitted-limit-defaults-to-a-cap-never-unbounded
  (let [fp (spit-n-defns 80)]
    (testing "no :limit still caps at the default (50), so the whole scope is never dumped"
      (let [r (parse-result (hs/handle-structural-grep
                             {:paths [fp] :form-type "defn"}))]
        (is (= 50 (:count r)))
        (is (= 50 (:limit r)))
        (is (= 80 (:total r)))
        (is (true? (:truncated? r)))))
    (testing "a junk :limit falls back to the default cap rather than going unbounded"
      (let [r (parse-result (hs/handle-structural-grep
                             {:paths [fp] :form-type "defn" :limit "not-a-number"}))]
        (is (= 50 (:count r)))
        (is (= 50 (:limit r)))))))

;; =============================================================================
;; An AST s-expression pattern belongs to structural-search / carto ask, not
;; structural-grep — passing one silently matched every form before this guard.
;; =============================================================================

(deftest ast-pattern-in-query-or-pattern-is-a-loud-error
  (doseq [k [:query :pattern]]
    (testing (str "structural-grep with an AST " k " errors and points elsewhere")
      (let [r (parse-result (hs/handle-structural-grep
                             {k "(letfn ?bindings ?&body)"
                              :scope "/tmp"}))]
        (is (string? (:error r)))
        (is (re-find #"structural-search|carto ask" (:error r)))
        (is (str/includes? (:error r) (str k)))))))