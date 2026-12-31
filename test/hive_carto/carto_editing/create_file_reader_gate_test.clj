(ns hive-carto.carto-editing.create-file-reader-gate-test
  "A :patch/create-file op must not write Clojure the canonical reader
   rejects. The scan reader is tolerant -- it keeps the forms before a stray
   delimiter -- so indexing a prefix once passed for proof that the whole file
   read, and create-file answered created and verified for a file with an
   unmatched `)`. Task 20260905234337-5909ea37."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-carto.cartography.source-forms :as source-forms]
            [hive-dsl.result :as r]))

(defn- tmp-dir []
  (let [d (io/file (System/getProperty "java.io.tmpdir")
                   (str "create-file-reader-gate-" (System/nanoTime)))]
    (.mkdirs d)
    d))

(defn- create-op [file content]
  (patch/carto-patch :patch/create-file {:file (str file) :ns-form content}))

(def ^:private trailing-paren
  "Well-formed forms followed by one stray closing delimiter -- the shape
   that slipped through: every form before it reads."
  "(ns sample.bad)\n\n(defn a [] 1)\n\n(defn b [] (a)))\n")

(deftest read-diagnostic-accepts-valid-source
  (testing "syntax that needs no loaded namespace or reader fn still reads"
    (is (nil? (source-forms/read-diagnostic
               (str "(ns x (:require [a.b :as ab]))\n"
                    "(def k ::ab/foo)\n(def j ::bar)\n"
                    "#inst \"2020-01-01\" #my/tag [1]\n"
                    "#?(:cljs #js {:a 1} :clj 2)\n"
                    "`(foo ~y) #\"re\" #(inc %)\n"))))))

(deftest read-diagnostic-locates-the-first-reader-error
  (testing "a stray delimiter after readable forms is reported at its line:col"
    (is (= {:line 5, :col 17}
           (select-keys (source-forms/read-diagnostic trailing-paren)
                        [:line :col])))
    (is (re-find #"Unmatched delimiter"
                 (:message (source-forms/read-diagnostic trailing-paren)))))
  (testing "an unclosed form is an EOF error, not a silent prefix"
    (is (some? (source-forms/read-diagnostic "(ns x)\n(defn a [] (let [y 1] y)\n"))))
  (testing "the tolerant scan reader alone would have hidden it"
    (is (= 3 (count (source-forms/read-forms trailing-paren))))))

(deftest create-file-diagnostic-only-checks-clojure-syntax
  (is (nil? (patch-apply/create-file-diagnostic "/x/README.md" "(((")))
  (is (nil? (patch-apply/create-file-diagnostic "/x/ok.cljc" "(ns ok)\n")))
  (is (= "/x/bad.clj:5:17"
         (:location (patch-apply/create-file-diagnostic "/x/bad.clj" trailing-paren))))
  (is (some? (patch-apply/create-file-diagnostic "/x/bad.edn" "{:a 1 :b}"))))

(deftest valid-create-writes-the-exact-content
  (let [f       (io/file (tmp-dir) "sample" "good.clj")
        content "(ns sample.good)\n\n(defn a [] 1)\n"
        result  (patch-apply/apply-patch! (create-op f content) {})]
    (is (r/ok? result))
    (is (.exists f))
    (is (= content (slurp f)))
    (is (nil? (source-forms/read-diagnostic (slurp f)))
        "what landed on disk reads whole")))

(deftest malformed-create-writes-nothing-and-says-where
  (let [f      (io/file (tmp-dir) "sample" "bad.clj")
        result (patch-apply/apply-patch! (create-op f trailing-paren) {})]
    (is (r/err? result))
    (is (= :create-file-malformed (:reason result)))
    (is (= {:line 5 :col 17 :location (str f ":5:17")}
           (select-keys (:detail result) [:line :col :location])))
    (is (not (.exists f)) "no file, so no index entry can describe it")))

(deftest malformed-create-rolls-back-the-whole-patch
  (testing "an earlier valid create in the same patch is undone too"
    (let [d      (tmp-dir)
          good   (io/file d "good.clj")
          bad    (io/file d "bad.clj")
          result (patch-apply/apply-patch!
                  (patch/carto-patch :patch/concat
                                     {:patches [(create-op good "(ns good)\n")
                                                (create-op bad trailing-paren)]})
                  {})]
      (is (r/err? result))
      (is (= :create-file-malformed (:reason result)))
      (is (not (.exists good)))
      (is (not (.exists bad))))))
