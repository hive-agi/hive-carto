(ns hive-carto.cartography.handlers.form-address-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.common :as handler-common]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-shape.parse.address :as address]
            [hive-carto.artisan.carto.read.definition :as definition]))

(defn- temp-source-file
  [content]
  (let [file (doto (java.io.File/createTempFile "form-address-" ".clj")
               .deleteOnExit)]
    (spit file content)
    (.getAbsolutePath file)))

(defn- result-text
  [result]
  (or (:text result)
      (some-> result :content first :text)
      (pr-str result)))

(defn- address-of
  [file source predicate]
  (some->> (address/addressable-syntax file source)
           (some #(when (predicate %) %))
           :address
           :syntax
           address/structural-id))

(deftest handlers-read-write-and-delete-any-addressed-syntax
  (let [source (str "(ns address.fixture)\n"
                    "(defn calculate []\n"
                    "  ;; removable\n"
                    "  (+ 1 2))\n")
        file (temp-source-file source)
        call-id (address-of file source #(= "(+ 1 2)" (:body-str %)))]
    (with-redefs [handler-common/try-resolve (constantly nil)]
      (testing "read accepts an address in :address or qn position"
        (is (str/includes?
             (result-text
              (form-ops/handle-read-form {:address call-id :file file}))
             "(+ 1 2)"))
        (is (str/includes?
             (result-text
              (form-ops/handle-read-form {:qn call-id :file file}))
             "structural")))
      (testing "preview is pure"
        (let [text (result-text
                    (form-ops/handle-write-form
                     {:address call-id
                      :file file
                      :new-body "(inc 2)"
                      :preview? true}))]
          (is (str/includes? text "(inc 2)"))
          (is (= source (slurp file)))))
      (testing "apply replaces only the nested node"
        (let [text (result-text
                    (form-ops/handle-write-form
                     {:address call-id :file file :new-body "(inc 2)"}))]
          (is (str/includes? text "structural"))
          (is (str/includes? (slurp file) "(inc 2)"))
          (is (str/includes? (slurp file) ";; removable"))))
      (testing "a stale fingerprint is refused without another write"
        (let [before (slurp file)
              text (result-text
                    (form-ops/handle-write-form
                     {:address call-id :file file :new-body "(dec 2)"}))]
          (is (str/includes? text "fingerprint is stale"))
          (is (= before (slurp file)))))
      (testing "delete reaches anonymous reader/CST nodes"
        (let [current (slurp file)
              comment-id (address-of
                          file current
                          #(= :comment
                              (get-in % [:address :syntax :tag])))
              text (result-text
                    (form-ops/handle-delete-form
                     {:address comment-id :file file}))]
          (is (str/includes? text "structural"))
          (is (not (str/includes? (slurp file) "removable")))
          (is (str/includes? (slurp file) "(inc 2)")))))))

(deftest structural-addresses-name-their-source-boundary
  (let [text (result-text
              (form-ops/handle-read-form {:address "@0~deadbeef"}))]
    (is (str/includes? text "require an explicit 'file'"))))

(deftest definition-resolves-structural-addresses-without-the-kg
  (let [source "(ns definition.fixture)\n{:anonymous [1 2 3]}\n"
        file (temp-source-file source)
        map-id (address-of file source #(= "{:anonymous [1 2 3]}"
                                              (:body-str %)))
        result (definition/carto-definition
                {:address map-id :file file :scope "unused"})
        row (first result)]
    (is (= "{:anonymous [1 2 3]}" (:content row)))
    (is (= :structural (:mode row)))
    (is (= file (:file row)))
    (is (zero? (:caller-count row)))))