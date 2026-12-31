(ns hive-carto.artisan.carto.recipes.rename-single-file-test
  "CARTO-RENAME-FALLBACK: KG-free single-file rename. Covers the recipe
   `single-file-rename` (pure transform) plus the handler's single-file branch
   (writes when :file given and the KG can't resolve the qn)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-carto.artisan.carto.recipes.rename :as rename]
            [hive-carto.cartography.handlers.composites :as handlers]))

(defn- temp-clj-file [content]
  (let [f (doto (java.io.File/createTempFile "rename-sf-" ".clj") .deleteOnExit)]
    (spit f content)
    (.getAbsolutePath f)))

(defn- result-text [r]
  (or (:text r) (some-> r :content first :text) (pr-str r)))

(def ^:private src-fn
  (str "(ns my.app.core)\n\n"
       "(defn old-fn [x] (inc x))\n\n"
       "(defn caller [y] (+ (old-fn y) (old-fn (inc y))))\n"))

(def ^:private src-record
  (str "(ns my.app.money)\n\n"
       "(defrecord Money [amount currency])\n\n"
       "(defn make [a c] (->Money a c))\n\n"
       "(defn from-map [m] (map->Money m))\n\n"
       "(defn amount-of [m] (:amount m))\n"))

;; =============================================================================
;; Recipe: single-file-rename (pure)
;; =============================================================================

(deftest renames-def-and-same-file-callers
  (testing "every reference to the short name is renamed across the whole file"
    (let [r (rename/single-file-rename
             {:qn "my.app.core/old-fn" :new-name "new-fn"
              :file (temp-clj-file src-fn)})]
      (is (:ok r))
      (is (:changed? r))
      (is (str/includes? (:new-content r) "(defn new-fn [x]"))
      (is (= 2 (count (re-seq #"\(new-fn " (:new-content r)))) "both call sites renamed")
      (is (not (str/includes? (:new-content r) "old-fn"))))))

(deftest renames-defrecord-and-generated-constructors
  (testing "renaming a record type also fixes ->Type and map->Type ctor sites"
    (let [r (rename/single-file-rename
             {:qn "my.app.money/Money" :new-name "Currency"
              :file (temp-clj-file src-record)})
          out (:new-content r)]
      (is (str/includes? out "(defrecord Currency"))
      (is (str/includes? out "(->Currency a c)") "positional constructor renamed")
      (is (str/includes? out "(map->Currency m)") "map constructor renamed")
      (is (str/includes? out "(:amount m)") "keyword fields untouched")
      (is (not (str/includes? out "Money"))))))

(deftest reports-no-change-when-symbol-absent
  (testing "a qn with no occurrences returns changed? false, no error"
    (let [r (rename/single-file-rename
             {:qn "my.app.core/ghost" :new-name "x"
              :file (temp-clj-file src-fn)})]
      (is (:ok r))
      (is (false? (:changed? r))))))

(deftest carries-cross-file-caveat
  (testing "single-file mode advertises that cross-file callers are not updated"
    (let [r (rename/single-file-rename
             {:qn "my.app.core/old-fn" :new-name "new-fn"
              :file (temp-clj-file src-fn)})]
      (is (str/includes? (:caveat r) "cross-file")))))

(deftest errors-without-file
  (testing "single-file-rename requires :file"
    (is (:error (rename/single-file-rename {:qn "a/b" :new-name "c"})))))

;; =============================================================================
;; Handler: single-file fallback branch
;; =============================================================================

(deftest handler-single-file-writes-when-file-given
  (testing "handle-rename-symbol falls back to single-file mode + writes to disk"
    (let [path (temp-clj-file src-fn)
          text (result-text (handlers/handle-rename-symbol
                             {:qn "my.app.core/old-fn" :new-name "renamed"
                              :file path}))]
      (is (str/includes? text "single-file") "reports single-file mode")
      (is (str/includes? (slurp path) "(defn renamed [x]") "edit persisted to disk")
      (is (not (str/includes? (slurp path) "old-fn"))))))

(deftest handler-preview-does-not-write
  (testing "preview? returns proposed content without touching disk"
    (let [path   (temp-clj-file src-fn)
          before (slurp path)
          text   (result-text (handlers/handle-rename-symbol
                              {:qn "my.app.core/old-fn" :new-name "renamed"
                               :file path :preview? true}))]
      (is (str/includes? text "renamed") "preview shows new content")
      (is (= before (slurp path)) "file unchanged in preview mode"))))
