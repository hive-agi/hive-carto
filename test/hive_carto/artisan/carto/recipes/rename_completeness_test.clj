(ns hive-carto.artisan.carto.recipes.rename-completeness-test
  "CARTO-RENAME-DANGLING-CALLER: a rename whose caller discovery missed a
   reference must not report success. Caller discovery runs off KG edges, so a
   caller the index has not yet seen produces no patch and its reference to the
   old name survives — the defining file is left uncompilable."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.artisan.carto.recipes.rename :as rename]))

(def ^:private src
  (str "(ns my.app.core)\n\n"
       "(defn old-fn [x] (inc x))\n\n"
       "(defn caller [y] (old-fn y))\n"))

(deftest rename-complete?-detects-a-surviving-reference
  (testing "the exact shape that shipped a broken file: defn renamed, caller not"
    (let [half (str "(ns my.app.core)\n\n"
                    "(defn new-fn [x] (inc x))\n\n"
                    "(defn caller [y] (old-fn y))\n")]
      (is (false? (rename/rename-complete? half "old-fn" "new-fn"))
          "a surviving call site means the rename is NOT complete")))

  (testing "a fully renamed file is complete"
    (let [done (rename/rename-all-in-text src "old-fn" "new-fn" nil)]
      (is (true? (rename/rename-complete? done "old-fn" "new-fn")))))

  (testing "a file that never mentioned the name is trivially complete"
    (is (true? (rename/rename-complete? "(ns other)\n(defn f [] 1)\n"
                                        "old-fn" "new-fn")))))

(deftest rename-complete?-does-not-fire-on-non-references
  (testing "strings, comments and keywords are not references"
    (let [decoys (str "(ns my.app.core)\n"
                      ";; old-fn in a comment\n"
                      "(def s \"old-fn in a string\")\n"
                      "(def k :old-fn)\n")]
      (is (true? (rename/rename-complete? decoys "old-fn" "new-fn"))
          "matching the substitution's own matcher keeps detection free of false positives"))))

(deftest rename-complete?-agrees-with-the-substitution
  (testing "complete? is exactly 'the rename is now a no-op' — the two cannot disagree"
    (doseq [content [src
                     "(ns a)\n(defn old-fn [] 1)\n"
                     "(ns a)\n(defn f [] (my.other/old-fn 1))\n"
                     "(ns a)\n(defn f [] (al/old-fn 1))\n"
                     "(ns a)\n(defn f [] 1)\n"]]
      (let [renamed (rename/rename-all-in-text content "old-fn" "new-fn" nil)]
        (is (= (= content renamed)
               (rename/rename-complete? content "old-fn" "new-fn")))
        (is (true? (rename/rename-complete? renamed "old-fn" "new-fn"))
            "renaming twice must be idempotent")))))
