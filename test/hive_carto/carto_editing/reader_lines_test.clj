;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.carto-editing.reader-lines-test
  "Line counting that cannot drift from the reader: lone carriage returns,
   comment markers inside strings, and bytes that are not UTF-8."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.carto-editing.comment-delete :as cd]
            [hive-carto.carto-editing.leading-comments :as lc]
            [hive-carto.carto-editing.patch-apply :as apply]
            [hive-carto.carto-editing.reader-lines :as rl]
            [hive-carto.cartography.detectors.orphaned-comments :as oc]
            [hive-carto.cartography.handlers.refactor-tx :as tx]
            [hive-dsl.result :as r]))

(deftest reader-line-numbers-agree-with-the-reader
  (let [s  "(ns a)\n;; a\r;; b\r\n(def x 1)\n"
        st (rl/line-starts s)]
    (is (= ["(ns a)" ";; a" ";; b" "(def x 1)" ""]
           (mapv #(rl/line-text s st %) (range (count st)))))
    (is (= {2 1 3 1} (rl/comment-columns s)))))

(deftest a-lone-carriage-return-never-lets-delete-comment-remove-code
  (let [s "(ns a)\n;; a\r;; b\n(def x 1)\n(def keep 2)\n"]
    (testing "the code line the reviewer named is refused"
      (is (nil? (:new-content (cd/plan s {:start-line 3 :expected-text "(def x 1)"}))))
      (is (= :comment/not-a-comment
             (:reason (cd/plan s {:start-line 4 :expected-text "(def x 1)"})))))
    (testing "line 3 is the ;; b comment the reader sees there"
      (is (= "(ns a)\n;; a\r(def x 1)\n(def keep 2)\n"
             (:new-content (cd/plan s {:start-line 3 :expected-text ";; b"})))))))

(deftest detector-findings-cut-the-lines-the-reader-numbered
  (doseq [s ["(ns a)\n(def y \"a\rb\rc\")\n;;; stale\n\n;;; other\n"
             "(ns a)\n(def y \"a\rb\")\n;;; stale\n"
             "(ns a)\r(def y 1)\r;;; stale\r"]]
    (let [findings (oc/source-findings "f" s)]
      (is (seq findings) (pr-str s))
      (doseq [{:keys [line end-line text expected-hash]} findings]
        (is (str/starts-with? text ";;;") (pr-str s))
        (let [planned (cd/plan s {:start-line line :end-line end-line
                                  :expected-hash expected-hash})]
          (is (string? (:new-content planned)) (pr-str [s planned]))
          (is (str/includes? (:new-content planned) "(def y")
              "code survives")
          (is (not (str/includes? (:new-content planned) text))
              "the finding's own heading is the one removed"))))))

(defspec any-stray-carriage-return-keeps-code-out-of-reach 100
  (prop/for-all [pre  (gen/vector (gen/elements ["(def a 1)" ";; c" "" "(def s \"x\ry\")"]) 0 5)
                 sep  (gen/elements ["\n" "\r" "\r\n"])
                 post (gen/vector (gen/elements ["(def b 2)" ";;; h" ""]) 0 5)]
    (let [s     (str "(ns a)" sep (str/join sep pre) sep "(def target 9)" sep
                     (str/join sep post) "\n")
          st    (rl/line-starts s)
          n     (count st)]
      (every? (fn [line]
                (let [p (cd/plan s {:start-line line
                                    :expected-text (cd/range-text s line line)})]
                  (or (:error p)
                      (str/includes? (:new-content p) "(def target 9)"))))
              (range 1 (inc n))))))

(deftest a-heading-inside-a-string-is-never-a-section-heading
  (let [src  "(ns a)\n(def s \"text\n;;; fake\")\n(def x 1)\n"
        prev "(ns a)\n(def s \"text\n;;; fake\")\n"]
    (is (= prev (:new-content (lc/prune-attached src {:deleted-lines [4 4] :new-content prev}
                                                 {:section-heading? true}))))
    (let [src  "(ns a)\n(def s \"text\n;; fake\")\n(def x 1)\n"
          prev "(ns a)\n(def s \"text\n;; fake\")\n"]
      (is (= prev (:new-content (lc/prune-attached src {:deleted-lines [4 4] :new-content prev}
                                                   {:leading-comments? true})))
          "the older ;; opt-in has the same guard"))))

(deftest section-heading-with-lone-carriage-returns
  (is (= "(ns a)\r"
         (:new-content (lc/prune-attached "(ns a)\r;;; Sec\r;; doc\r(def x 1)\r"
                                          {:deleted-lines [4 4] :new-content "(ns a)\r;;; Sec\r;; doc\r"}
                                          {:section-heading? true :leading-comments? true})))))

(defn- temp-file ^java.io.File [^bytes bytes]
  (let [f (doto (java.io.File/createTempFile "reader-lines-" ".clj") .deleteOnExit)]
    (java.nio.file.Files/write (.toPath f) bytes (make-array java.nio.file.OpenOption 0))
    f))

(defn- delete-target! [^java.io.File f flags]
  (apply/execute-op! ((deref #'tx/spec->patch)
                      (merge {:op :delete-form :qn "comment.example/target"
                              :file (.getAbsolutePath f)}
                             flags)
                      0)))

(deftest delete-form-with-a-string-heading-leaves-a-parseable-file
  (let [src "(ns comment.example)\n(def s \"text\n;;; fake\")\n(defn target [] 1)\n"
        f   (temp-file (.getBytes src "UTF-8"))
        res (delete-target! f {:with-section-heading? true :with-leading-comments? true})
        out (slurp f)]
    (is (r/ok? res))
    (is (rl/parses? out))
    (is (str/includes? out ";;; fake\")"))
    (is (not (str/includes? out "target")))))

(deftest a-file-that-is-not-utf8-is-refused-not-rewritten
  (let [bytes (byte-array (concat (.getBytes "(ns comment.example)\n(def s \"caf" "UTF-8")
                                  [(unchecked-byte 0xE9)]
                                  (.getBytes "\")\n;;; Sec\n(defn target [] 1)\n" "UTF-8")))
        f     (temp-file bytes)
        res   (delete-target! f {:with-section-heading? true})]
    (is (r/err? res))
    (is (= (seq bytes) (seq (java.nio.file.Files/readAllBytes (.toPath f))))
        "every byte is still there")
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"not valid UTF-8"
                          (rl/read-utf8 (.getAbsolutePath f))))))

(defn- loads?
  "True when `load-string` accepts `s`: the check a written file must pass."
  [s]
  (try (binding [*ns* (create-ns 'reader-lines-test.scratch)]
         (load-string s))
       true
       (catch Exception _ false)))

(deftest the-result-is-judged-by-the-reader-that-loads-it
  (testing "rewrite-clj and the Clojure reader disagree on a backslash before a line break"
    (is (not (rl/reads? "(ns n)\n(def c [\\\n1])\n")))
    (is (not (rl/parses? "(ns n)\n(def c [\\\n1])\n")))
    (is (rl/parses? "(ns n)\n(def c [\\\n;; note\n1])\n")))
  (testing "reading is features-aware, resolves nothing and evaluates nothing"
    (is (rl/parses? (str "(ns a (:require [x.y :as y]))\n::y/k ::k `(f ~x) #'v @v\n"
                         "#?(:cljs (js/x) :clj 1) #js {:a 1} #inst \"2020-01-01\"\n"
                         "#:a{:b 1} #::{:c 2} #\"\\d\" #?(:cljs 1)\n")))
    (is (not (rl/parses? "(ns a)\n#=(java.lang.System/exit 1)\n")))))

(deftest a-comment-delete-that-glues-a-char-literal-is-refused
  (doseq [nl ["\n" "\r" "\r\n"]]
    (let [s (str "(ns n)" nl "(def c [\\" nl ";; note" nl "1])" nl)]
      (is (loads? s))
      (is (= :comment/breaks-source
             (:reason (cd/plan s {:start-line 3 :expected-text ";; note"})))
          (pr-str s)))))

(deftest delete-form-never-writes-a-file-that-does-not-load
  (doseq [[src flags] [["(ns comment.example)\n\\\n;; L\n(defn target [] 1) 3\n"
                        {:with-leading-comments? true}]
                       ["(ns comment.example)\n\\\n;;; Sec\n(defn target [] 1) 3\n"
                        {:with-section-heading? true}]]]
    (let [f   (temp-file (.getBytes ^String src "UTF-8"))
          res (delete-target! f flags)
          out (slurp f)]
      (is (loads? out) (pr-str [flags out]))
      (when (r/err? res)
        (is (= src out) "a refusal leaves every byte in place")))))
