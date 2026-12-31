(ns hive-carto.cartography.handlers.write-form-position-test
  "CARTO-WRITE-FORM-CLOBBER: positional intent must never replace the anchor.

   1. write-form {:qn X :position \"after\"} REPLACED X (the key was ignored).
   2. refactor-tx :insert-form {:qn X :position \"after\"} appended at EOF
      (only :after was read).
   3. refactor-tx :add-require {:alias a} wrote the require without :as a.

   Every case runs in preview / on a temp file; no KG and no stubs needed."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-test.sandbox :as sandbox]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-carto.cartography.handlers.refactor-tx :as rtx]))

(def ^:private src
  (str "(ns my.app.core)\n\n"
       "(def anchor-a 1)\n\n"
       "(def anchor-b 2)\n"))

(defn- decode [result]
  (let [text (or (:text result) (pr-str result))]
    (try (let [p (json/read-str text :key-fn keyword)]
           (if (map? p) p {:text text}))
         (catch Exception _ {:text text}))))

(defn- index-of [^String s ^String sub] (.indexOf s sub))

(deftest write-form-position-after-inserts-and-keeps-anchor
  (sandbox/with-sandbox [sb {"src/my/app/core.clj" src}]
    (let [path ((:file sb) "src/my/app/core.clj")
          d    (decode (form-ops/handle-write-form
                        {:file path :qn "my.app.core/anchor-a" :position "after"
                         :new-body "(def new-x 10)" :scope (:dir sb) :preview? true}))
          out  (:new-content d)]
      (is (true? (:ok d)) (pr-str d))
      (is (str/includes? out "(def anchor-a 1)") "anchor survives")
      (is (< (index-of out "anchor-a") (index-of out "new-x") (index-of out "anchor-b"))
          "new form lands right after the anchor")
      (is (nil? (:replaced-lines d)) "nothing was replaced")
      (is (= src (slurp path)) "preview writes nothing"))))

(deftest write-form-position-before-inserts-and-keeps-anchor
  (sandbox/with-sandbox [sb {"src/my/app/core.clj" src}]
    (let [path ((:file sb) "src/my/app/core.clj")
          d    (decode (form-ops/handle-write-form
                        {:file path :qn "my.app.core/anchor-b" :position "before"
                         :new-body "(def new-x 10)" :scope (:dir sb) :preview? true}))
          out  (:new-content d)]
      (is (true? (:ok d)) (pr-str d))
      (is (str/includes? out "(def anchor-b 2)"))
      (is (< (index-of out "anchor-a") (index-of out "new-x") (index-of out "anchor-b"))))))

(deftest write-form-unknown-position-is-refused
  (sandbox/with-sandbox [sb {"src/my/app/core.clj" src}]
    (let [path ((:file sb) "src/my/app/core.clj")
          d    (decode (form-ops/handle-write-form
                        {:file path :qn "my.app.core/anchor-a" :position "sideways"
                         :new-body "(def new-x 10)" :scope (:dir sb)}))]
      (is (string? (:error d)) (pr-str d))
      (is (= src (slurp path)) "refused write leaves the file untouched"))))

(deftest refactor-tx-insert-form-honours-qn-position
  (testing ":insert-form anchored by :qn + :position lands after the anchor, not at EOF"
    (sandbox/with-sandbox [sb {"src/my/app/core.clj" src}]
      (let [path ((:file sb) "src/my/app/core.clj")
            d    (decode (rtx/handle-refactor-tx
                          {:scope (:dir sb)
                           :ops   [{:op :insert-form :file path :qn "my.app.core/anchor-a"
                                    :position "after" :body "(def new-x 10)"}]}))
            out  (slurp path)]
        (is (true? (:ok? d)) (pr-str d))
        (is (< (index-of out "anchor-a") (index-of out "new-x") (index-of out "anchor-b"))
            out)))))

(deftest refactor-tx-insert-form-position-before
  (sandbox/with-sandbox [sb {"src/my/app/core.clj" src}]
    (let [path ((:file sb) "src/my/app/core.clj")
          d    (decode (rtx/handle-refactor-tx
                        {:scope (:dir sb)
                         :ops   [{:op :insert-form :file path :qn "my.app.core/anchor-a"
                                  :position "before" :body "(def new-x 10)"}]}))
          out  (slurp path)]
      (is (true? (:ok? d)) (pr-str d))
      (is (< (index-of out "new-x") (index-of out "anchor-a")) out))))

(deftest refactor-tx-insert-form-bad-position-is-refused
  (sandbox/with-sandbox [sb {"src/my/app/core.clj" src}]
    (let [path ((:file sb) "src/my/app/core.clj")
          d    (decode (rtx/handle-refactor-tx
                        {:scope (:dir sb)
                         :ops   [{:op :insert-form :file path :qn "my.app.core/anchor-a"
                                  :position "sideways" :body "(def new-x 10)"}]}))]
      (is (string? (:error d)) (pr-str d))
      (is (= src (slurp path))))))

(deftest refactor-tx-add-require-honours-alias-spelling
  (sandbox/with-sandbox [sb {"src/my/app/core.clj" src}]
    (let [path ((:file sb) "src/my/app/core.clj")
          d    (decode (rtx/handle-refactor-tx
                        {:scope (:dir sb)
                         :ops   [{:op :add-require :file path
                                  :ns "clojure.string" :alias "str"}]}))
          out  (slurp path)]
      (is (true? (:ok? d)) (pr-str d))
      (is (str/includes? out "[clojure.string :as str]") out))))
