(ns hive-carto.cartography.handlers.structural-grep-characterization-test
  "Behaviour characterization for handle-structural-grep. Index reads use the
   existing runtime store port and path-anchor dynamic var, never redefs."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.cartography.handlers.structural :as hs]
            [hive-carto.cartography.identity :as cid]
            [hive-carto.cartography.path-anchor :as anchor]
            [hive-carto.cartography.read-model :as read-model]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.ports :as memory]))

(use-fixtures :each
  (fn [t]
    (read-model/clear!)
    (resolve/clear-qn-cache!)
    (try (t)
         (finally
           (read-model/clear!)
           (resolve/clear-qn-cache!)))))

(defn- result [request]
  (let [response (hs/handle-structural-grep request)]
    (is (= "text" (:type response)))
    (json/read-str (:text response) :key-fn keyword)))

(defn- temp-source []
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                      "qh3-grep-" (make-array java.nio.file.attribute.FileAttribute 0)))
        source-dir (java.io.File. dir "src")
        file (java.io.File. source-dir "fixture.clj")]
    (.mkdirs source-dir)
    (spit file "(ns fixture.alpha)\n(defn first-match [x] x)\n(defn second-match [x] x)\n")
    {:dir dir :source-dir source-dir :file file :path (.getAbsolutePath file)}))

(defn- delete-fixture! [{:keys [dir source-dir file]}]
  (.delete file)
  (.delete source-dir)
  (.delete dir))

(deftest successful-result-preserves-the-public-response-shape
  (let [{:keys [path] :as fixture} (temp-source)]
    (try
      (let [r (result {:file path
                       :form-type :defn
                       :name-pattern "first-match"
                       :match-mode "literal"
                       :arity "1"
                       :scope ""
                       :scope-source :derived-from-cwd})]
        (is (= #{:command :paths :ns-pattern :form-type :name-pattern :match-mode
                 :arity :scope :scope-source :file-count :limit :total :truncated?
                 :count :hint :matches}
               (set (keys r))))
        (is (= {:command "structural-grep"
                :paths [path]
                :ns-pattern nil
                :form-type "defn"
                :name-pattern "first-match"
                :match-mode "literal"
                :arity "1"
                :scope ""
                :scope-source "derived-from-cwd"
                :file-count 1
                :limit 50
                :total 1
                :truncated? false
                :count 1
                :hint nil}
               (dissoc r :matches)))
        (is (= #{{:line 2 :col 1 :form-type "defn" :name "first-match"
                  :arities [1] :file path}}
               (set (map #(dissoc % :match-str) (:matches r)))))
        (is (str/starts-with? (-> r :matches first :match-str)
                              "(defn first-match")))
      (finally (delete-fixture! fixture)))))

(deftest errors-are-text-envelopes-with-only-an-error-key
  (testing "an s-expression :pattern routes to structural-search, which refuses missing paths"
    (let [r (result {:pattern "(letfn ?bindings ?&body)" :paths ["/also/missing"]})]
      (is (= [:error] (keys r)))
      (is (str/includes? (:error r) ":pattern"))
      (is (str/includes? (:error r) "/also/missing"))))
  (testing "a missing literal namespace with no scope explains the index failure"
    (let [r (result {:ns-pattern "qh3.no.such.namespace"})]
      (is (= [:error] (keys r)))
      (is (= (str "structural-grep: namespace \"qh3.no.such.namespace\" is not in "
                  "the carto index and no :scope/:paths/:file was given. Run "
                  "`carto scan :scope <dir>` first, or pass :file/:paths/:scope.")
             (:error r)))))
  (testing "a bare request does not walk the server cwd"
    (let [r (result {})]
      (is (= [:error] (keys r)))
      (is (str/includes? (:error r) "refusing to walk the server working directory"))))
  (testing "empty paths are different from nonexistent paths"
    (let [r (result {:paths []})]
      (is (= {:error "structural-grep: no Clojure source files under [] - nothing was searched."}
             r)))
    (let [r (result {:paths ["/qh3/missing-a" "/qh3/missing-b"]})]
      (is (= [:error] (keys r)))
      (is (str/includes? (:error r)
                         "[\"/qh3/missing-a\" \"/qh3/missing-b\"]")))))

(deftest zero-hits-preserve-derived-and-explicit-scope-hints
  (let [{:keys [path] :as fixture} (temp-source)]
    (try
      (let [derived (result {:name-pattern "absent"
                             :scope (.getAbsolutePath (:dir fixture))
                             :scope-source :derived-from-cwd})
            explicit (result {:file path
                              :scope "fixture.scope"
                              :scope-source :derived-from-cwd
                              :name-pattern "*literal*"})]
        (is (= 0 (:count derived)) (pr-str derived))
        (is (str/includes? (:hint derived) "INFERRED"))
        (is (= 0 (:count explicit)))
        (is (not (str/includes? (str (:hint explicit)) "INFERRED")))
        (is (str/includes? (:hint explicit) "matched LITERALLY")))
      (finally (delete-fixture! fixture)))))

(deftest truncation-normalizes-numeric-and-string-limits
  (let [{:keys [path] :as fixture} (temp-source)]
    (try
      (doseq [requested [1 "1"]]
        (let [r (result {:file path :form-type "defn" :limit requested})]
          (is (= 1 (:limit r)))
          (is (= 2 (:total r)))
          (is (= 1 (:count r)))
          (is (true? (:truncated? r)))
          (is (= ["first-match"] (mapv :name (:matches r))))))
      (finally (delete-fixture! fixture)))))

(defn- index-entry [root qn]
  (let [path (str root "/src/fixture.clj")]
    {:id (cid/canonical-id qn "qh3-fixture")
     :project-id "qh3-fixture"
     :tags ["carto" "ns:fixture.alpha" (str "qn:" qn) "form:defn"
            "vis:public" (str "file:" path) "line:2"]}))

(deftest literal-namespace-resolution-uses-only-exact-index-rows
  (let [{:keys [dir path] :as fixture} (temp-source)
        entries [(index-entry (.getAbsolutePath dir) "fixture.alpha/first-match")
                 (index-entry "/qh3/not-this-file" "fixture.alpha.child/second-match")
                 (index-entry "/qh3/not-this-file" "unqualified")
                 (index-entry "/qh3/not-this-file" "fixture.alpha/missing-file")
                 {:id "no-location" :project-id "qh3-fixture"
                  :tags ["carto" "ns:fixture.alpha" "qn:fixture.alpha/no-file"]}]
        queries (atom [])
        store (reify memory/IMemoryStore
                (query-entries [_ opts]
                  (swap! queries conj opts)
                  (filterv (fn [entry]
                             (every? (set (:tags entry)) (:tags opts)))
                           entries)))
        path-anchor (reify anchor/IPathAnchor
                      (-root [_ pid]
                        (when (= "qh3-fixture" pid) (.getAbsolutePath dir)))
                      (-exists? [_ path]
                        (.isFile (java.io.File. (str path)))))]
    (try
      (let [r (ports/with-ports {:memory/store (bound-fn [_] store)}
                (binding [anchor/*anchor* path-anchor]
                  (result {:ns-pattern "fixture.alpha"
                           :scope "qh3-fixture"
                           :form-type "defn"})))]
        (is (nil? (:error r)))
        (is (= [path] (:paths r)))
        (is (= 1 (:file-count r)))
        (is (= ["first-match" "second-match"] (mapv :name (:matches r))))
        (is (= "qh3-fixture" (:scope r)))
        (is (= ["carto"] (-> @queries first :tags))))
      (finally (delete-fixture! fixture)))))
