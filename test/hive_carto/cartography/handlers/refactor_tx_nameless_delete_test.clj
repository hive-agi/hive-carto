(ns hive-carto.cartography.handlers.refactor-tx-nameless-delete-test
  "CARTO-TX-NAMELESS-DELETE: refactor-tx :delete-form addressed by
   :file + :target-line, with no qn.

   A nameless top-level form ((declare ...), (m/=> ...)) has no qn to name it.
   The kernel deletes it positionally, but the handler's blank-qn guard used to
   refuse the op before it reached the kernel."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.handlers.refactor-tx :as rtx]))

(def ^:private src-nameless
  (str "(ns my.app.core)\n\n"                        ; 1-2
       "(declare beta)\n\n"                           ; 3-4
       "(defn alpha [x] (beta x))\n\n"                ; 5-6
       "(m/=> alpha [:=> [:cat :int] :int])\n\n"      ; 7-8
       "(defn beta [y] (dec y))\n"))                  ; 9

(defn- temp-clj
  "Write `content` to core.clj inside a fresh temp directory, which doubles
   as the write scope (see `scope-of`). Returns the absolute path."
  [content]
  (let [dir (java.nio.file.Files/createTempDirectory
             "refactor-tx-nameless-" (make-array java.nio.file.attribute.FileAttribute 0))
        d   (doto (.toFile dir) .deleteOnExit)
        f   (doto (java.io.File. d "core.clj") .deleteOnExit)]
    (spit f content)
    (.getAbsolutePath f)))

(defn- scope-of [path]
  (.getParent (java.io.File. ^String path)))

(defn- decode [result]
  (let [text (or (:text result) (pr-str result))]
    (try
      (let [parsed (json/read-str text :key-fn keyword)]
        (if (map? parsed) parsed {:text text}))
      (catch Exception _ {:text text}))))

(defn- delete-at! [path line]
  (decode (rtx/handle-refactor-tx
           {:scope (scope-of path)
            :ops   [{:op :delete-form :file path :target-line line}]})))

(deftest happy-delete-nameless-form-by-file-and-target-line
  (testing "a (declare ...) and an (m/=> ...) are each deleted by :file + :target-line"
    (let [path  (temp-clj src-nameless)
          ;; bottom-up, so line 3 is still line 3 for the second delete
          d1    (delete-at! path 7)
          d2    (delete-at! path 3)
          after (slurp path)]
      (is (true? (:ok? d1)) (str "expected :ok? true, got " d1))
      (is (true? (:ok? d2)) (str "expected :ok? true, got " d2))
      (is (not (str/includes? after "m/=>")))
      (is (not (str/includes? after "(declare beta)")))
      (is (str/includes? after "(defn alpha [x] (beta x))") "neighbours kept")
      (is (str/includes? after "(defn beta [y] (dec y))") "neighbours kept"))))

(deftest sad-nameless-delete-after-a-shifting-op-is-refused-as-stale
  (testing "a positional delete behind an earlier same-file delete stays refused"
    (let [path (temp-clj src-nameless)
          d    (decode (rtx/handle-refactor-tx
                        {:scope (scope-of path)
                         :ops [{:op :delete-form :file path :target-line 7}
                               {:op :delete-form :file path :target-line 3}]}))]
      (is (false? (:ok? d)) (pr-str d))
      (is (= "stale-position-target" (:error d)))
      (is (= src-nameless (slurp path)) "nothing written"))))

(deftest evil-delete-form-with-file-but-no-line-or-qn-still-refused
  (testing ":file alone names no form, so the op is still refused before any I/O"
    (let [path (temp-clj src-nameless)
          d    (decode (rtx/handle-refactor-tx
                        {:scope (scope-of path)
                         :ops [{:op :delete-form :file path}]}))]
      (is (some? (:error d)) (pr-str d))
      (is (str/includes? (str (:error d)) ":target-line"))
      (is (= src-nameless (slurp path))))))
