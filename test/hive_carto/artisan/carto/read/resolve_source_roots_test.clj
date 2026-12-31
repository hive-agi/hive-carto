(ns hive-carto.artisan.carto.read.resolve-source-roots-test
  "Regression net for `snippet->location` source-root resolution.

   Fixture is this repo itself: `.hive-project.edn` declares
   :carto :source-roots [\"dev\" \"dev-typed\" \"proofs\" \"resources\" \"src\"
   \"test\" \"test-recife\"] while deps.edn :paths is only [\"src\" \"resources\"],
   so `proofs/` is a live example of an indexed source root outside src/test.

   Before the fix `snippet->location` searched a hardcoded [\"src\" \"test\"]
   root list and ignored the entry's own `file:` tag, so every qn under
   proofs/ (or dev/, dev-typed/, test-recife/) resolved to nil — which is what
   made `carto definition` answer found? true with file/line/content all null."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-carto.artisan.carto.read.resolve :as rsl]))

(def ^:private repo-dir (System/getProperty "user.dir"))

(def ^:private proofs-qn "hive-carto.proofs.locate-algebra/install!")
(def ^:private proofs-ns "hive-carto.proofs.locate-algebra")
(def ^:private proofs-rel "proofs/hive_carto/proofs/locate_algebra.clj")

(defn- proofs-file ^java.io.File [] (io/file repo-dir proofs-rel))

(defn- snippet
  "A carto snippet entry as the indexer stores it: tag vector only."
  [tags]
  {:id "e-proofs" :project-id repo-dir :tags tags})

(defn- line-at
  "1-based source line `n` of `file`, or nil."
  [file n]
  (nth (str/split-lines (slurp file)) (dec n) nil))

(defn- defined-name
  "The symbol a def-form source string actually defines — parses `form-text`
   as code, so a commented-out or truncated body cannot pass."
  [form-text]
  (let [form (read-string form-text)]
    (when (and (seq? form) (= 'defn (first form)))
      (second form))))

(deftest fixture-is-a-real-source-root-outside-deps-paths
  (testing "the proofs/ fixture exists on disk and is NOT under deps.edn :paths"
    (is (.isFile (proofs-file))
        (str "fixture missing — run the suite from the repo root; looked for "
             (.getPath (proofs-file))))
    (is (not (.isFile (io/file repo-dir "src/hive_carto/proofs/locate_algebra.clj")))
        "the same ns must NOT also live under src/, or the test proves nothing")
    (is (not (.isFile (io/file repo-dir "test/hive_carto/proofs/locate_algebra.clj")))
        "…nor under test/")))

;; =============================================================================
;; (2) declared :carto :source-roots participate in candidate search
;; =============================================================================

(deftest ns-tag-under-a-declared-source-root-resolves
  (testing "a qn whose only locator is its ns: tag resolves under proofs/"
    (let [loc (rsl/snippet->location
               (snippet ["carto" (str "ns:" proofs-ns) (str "qn:" proofs-qn)])
               repo-dir)]
      (is (some? loc) "was nil: the hardcoded [\"src\" \"test\"] root list is back")
      (is (= (.getCanonicalPath (proofs-file))
             (.getCanonicalPath (io/file (:file loc))))
          "resolved to the proofs/ file, not a src/ or test/ lookalike")
      (is (pos-int? (:line loc)))
      (is (str/starts-with? (str/triml (line-at (:file loc) (:line loc)))
                            "(defn install!")
          ":line points at the real definition line")
      (is (= 'install! (defined-name (:form-text loc)))
          ":form-text is the live install! form, parsed as code"))))

;; =============================================================================
;; (1) the entry's own file: tag is trusted first
;; =============================================================================

(deftest file-tag-short-circuits-root-discovery
  (testing "an on-disk file: tag resolves even when the ns: tag names nothing"
    (let [loc (rsl/snippet->location
               (snippet ["carto"
                         "ns:no.such.namespace.anywhere"
                         (str "qn:" proofs-qn)
                         (str "file:" (.getPath (proofs-file)))])
               repo-dir)]
      (is (some? loc)
          "only the file: fast path can answer here — the ns: fallback cannot")
      (is (= (.getCanonicalPath (proofs-file))
             (.getCanonicalPath (io/file (:file loc)))))
      (is (= 'install! (defined-name (:form-text loc)))))))

(deftest semantic-dependency-content-needs-no-source-file
  (let [content "(defmacro with-let [bindings & body] `(let ~bindings ~@body))"
        loc (rsl/snippet->location
             {:id "dependency-macro"
              :content content
              :tags ["carto" "source:semantic" "source:dependency"
                     "ns:reagent.core" "qn:reagent.core/with-let"]}
             repo-dir)]
    (is (= content (:form-text loc)))
    (is (= 1 (:line loc)))
    (is (nil? (:file loc)))))

(deftest qn-resolution-hydrates-semantic-content
  (let [content "(defmacro with-let [bindings & body] `(let ~bindings ~@body))"
        projected {:id "dependency-macro"
                   :project-id "consumer"
                   :tags ["carto" "source:semantic" "source:dependency"
                          "ns:reagent.core" "qn:reagent.core/with-let"]}
        hydrated (assoc projected :content content)]
    (with-redefs [rsl/query-memory (fn [& _] [projected])
                  rsl/get-entry (fn [_] hydrated)]
      (let [resolved (rsl/resolve-qn-raw "reagent.core/with-let" "consumer")]
        (is (= content (get-in resolved [:snippet :content])))
        (is (= content (get-in resolved [:location :form-text])))))))

(deftest stale-file-tag-falls-through-to-ns-search
  (testing "a file: tag that is not on disk does not poison the ns: fallback"
    (let [loc (rsl/snippet->location
               (snippet ["carto" (str "ns:" proofs-ns) (str "qn:" proofs-qn)
                         "file:/nonexistent/ghost/locate_algebra.clj"])
               repo-dir)]
      (is (= (.getCanonicalPath (proofs-file))
             (.getCanonicalPath (io/file (:file loc)))))
      (is (= 'install! (defined-name (:form-text loc)))))))

;; =============================================================================
;; Control — src/ was never broken and must stay unbroken
;; =============================================================================

(deftest src-tagged-qn-still-resolves
  (testing "a src/ qn keeps resolving with file+line+form-text"
    (let [loc (rsl/snippet->location
               (snippet ["carto"
                         "ns:hive-carto.artisan.carto.read.resolve"
                         "qn:hive-carto.artisan.carto.read.resolve/snippet->location"])
               repo-dir)]
      (is (str/ends-with? (:file loc) "src/hive_carto/artisan/carto/read/resolve.clj"))
      (is (pos-int? (:line loc)))
      (is (= 'snippet->location (defined-name (:form-text loc)))))))

(deftest unlocatable-entry-still-answers-nil
  (testing "no ns: tag and no file: tag -> nil (honest miss, not a stub map)"
    (is (nil? (rsl/snippet->location (snippet ["carto" (str "qn:" proofs-qn)])
                                     repo-dir)))
    (is (nil? (rsl/snippet->location
               (snippet ["carto" "ns:no.such.namespace.anywhere" "qn:no.such.namespace.anywhere/f"])
               repo-dir)))))
