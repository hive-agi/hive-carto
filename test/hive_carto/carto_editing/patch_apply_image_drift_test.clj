(ns hive-carto.carto-editing.patch-apply-image-drift-test
  "CARTO-TX-SPLICE-REVERT: a whole-file rewrite built from a stale image
   silently reverted an earlier write to the same file, and the call-edge
   iso-gate could not see it. The transaction now (1) threads each op's
   post-image into the next and refuses when disk drifted from it, (2) refuses
   a replace-form that changed lines outside the span it addressed, and
   (3) reports a per-file hunk count."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as pa]))

(defn- tmp-file [content]
  (let [f (java.io.File/createTempFile "drift" ".clj")]
    (.deleteOnExit f)
    (spit f content)
    (.getAbsolutePath f)))

(def ^:private src
  "(ns demo.git\n  (:require [clojure.string :refer [join]]))\n\n(defn tool-def [] 1)\n\n(defn other [] 2)\n")

(deftest require-then-write-form-in-one-tx-keeps-both
  (let [f   (tmp-file src)
        res (pa/apply-patch!
             (patch/concat-patch
              (patch/carto-patch :patch/add-require {:file f :ns "clojure.set" :as "cset"})
              (patch/carto-patch :patch/replace-form
                                 {:qn "demo.git/tool-def" :file f
                                  :new-body "(defn tool-def [] (cset/union))"}))
             {})
        out (slurp f)]
    (is (r/ok? res))
    (is (str/includes? out "[clojure.set :as cset]"))
    (is (str/includes? out "(cset/union)"))
    (is (pos-int? (get-in res [:ok :hunks f])))))

(deftest out-of-span-write-is-detected
  (let [check  #'pa/outside-span-violation
        before src
        ;; op 1 (add-require) already landed; op 2 rewrote from the PRE-op-1
        ;; image, so the ns lines revert while it edits lines 5..5
        op1    (str/replace src "[join]]))" "[join]]\n            [clojure.set :as cset]))")
        stale  (str/replace src "(defn tool-def [] 1)" "(defn tool-def [] 42)")]
    (testing "a faithful replace leaves the rest intact"
      (is (nil? (check op1 (str/replace op1 "(defn tool-def [] 1)" "(defn tool-def [] 42)")
                       [5 5]))))
    (testing "a replace built on a stale image reverts the require"
      (is (= :changed-before-span (:reason (check op1 stale [5 5])))))
    (testing "text after the span changed"
      (is (= :changed-after-span
             (:reason (check before (str/replace before "(defn other [] 2)" "(defn other [] 3)")
                             [4 4])))))))

(deftest image-drift-is-detected
  (let [drift #'pa/image-drift
        f     (tmp-file src)]
    (is (empty? (drift {f src} [f])))
    (spit f (str src "\n(def intruder 1)\n"))
    (let [[d] (drift {f src} [f])]
      (is (= f (:file d)))
      (is (not= (:expected-hash d) (:actual-hash d))))
    (testing "files the transaction has no image for are not judged"
      (is (empty? (drift {} [f]))))))
