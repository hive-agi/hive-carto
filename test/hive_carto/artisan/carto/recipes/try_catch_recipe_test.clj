(ns hive-carto.artisan.carto.recipes.try-catch-recipe-test
  "The defrecipe `replace-silent-try-catch` must rewrite every documented
   silent-fallback literal — including `false`, which was historically dropped
   from the compose (documented but un-rewritten). Asserts the emitted
   CartoPatch ops (no disk mutation)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-carto.artisan.carto.recipes.try-catch]
            [hive-carto.carto-editing.recipe :as recipe]
            [hive-carto.artisan.carto.kernel.patch :as patch]))

(defn- temp-clj [content]
  (let [f (doto (java.io.File/createTempFile "try-catch-recipe-" ".clj") .deleteOnExit)]
    (spit f content)
    (.getAbsolutePath f)))

(def ^:private fixture
  (str "(ns app.x)\n\n"
       "(defn a [] (try (do-thing) (catch Exception _ nil)))\n"
       "(defn b [] (try (do-thing) (catch Exception _ false)))\n"
       "(defn c [] (try (do-thing) (catch Exception _ {})))\n"
       "(defn d [] (try (do-thing) (catch Exception _ [])))\n"))

(defn- rewrite-bodies [path]
  (->> (patch/flatten-patch (recipe/run-recipe :replace-silent-try-catch {:paths [path]}))
       (filter #(= :patch/replace-form (:adt/variant %)))
       (mapv (comp str :new-body))))

(deftest rewrites-all-silent-fallbacks-including-false
  (testing "all four documented fallbacks become r/rescue — false included"
    (let [bodies (rewrite-bodies (temp-clj fixture))]
      (is (= 4 (count bodies)) "every silent catch is rewritten")
      (is (some #(str/includes? % "(r/rescue nil ")   bodies))
      (is (some #(str/includes? % "(r/rescue false ") bodies)
          "the false fallback is no longer dropped (regression guard)")
      (is (some #(str/includes? % "(r/rescue {} ")    bodies))
      (is (some #(str/includes? % "(r/rescue [] ")    bodies)))))

(deftest composes-mixed-fallbacks-inside-one-enclosing-form
  (testing "one callback strategy folds every accepted fallback into one defn patch"
    (let [path (temp-clj
                (str "(ns app.mixed)\n\n"
                     "(defn both [] [(try (a) (catch Exception _ nil)) "
                     "(try (b) (catch Exception _ false))])\n"))
          ops  (patch/flatten-patch
                (recipe/run-recipe :replace-silent-try-catch {:paths [path]}))
          replacements (filterv #(= :patch/replace-form (:adt/variant %)) ops)
          body (:new-body (first replacements))]
      (is (= 1 (count replacements)))
      (is (str/includes? body "(r/rescue nil (a))"))
      (is (str/includes? body "(r/rescue false (b))")))))

(deftest adds-hive-dsl-result-require
  (testing "the rewrite injects the hive-dsl.result require"
    (let [ops (patch/flatten-patch
               (recipe/run-recipe :replace-silent-try-catch {:paths [(temp-clj fixture)]}))]
      (is (some #(and (= :patch/add-require (:adt/variant %))
                      (= "hive-dsl.result" (str (:ns %))))
                ops)))))

(deftest leaves-complex-catch-bodies-alone
  (testing "named exception var / non-literal handler is NOT auto-rewritten"
    (let [path   (temp-clj (str "(ns app.y)\n\n"
                                "(defn f [] (try (do-thing) (catch Exception e (handle e))))\n"))
          bodies (rewrite-bodies path)]
      (is (empty? bodies) "complex handlers need manual review — left untouched"))))
