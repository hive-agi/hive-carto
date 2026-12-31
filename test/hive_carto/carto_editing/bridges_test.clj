(ns hive-carto.carto-editing.bridges-test
  "Characterization net for file-path->ns-name — the path->namespace derivation
   used by read-file + snippet-cache. Pins the source-root stripping so test/dev/
   test-int paths do NOT leak a leading dot (the .captioning.* bug)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.bridges :as b]
            [clojure.java.io :as io]
            [hive-shape.fs.source-exts :as ext]
            [hive-carto.artisan.carto.apply.propagation.common :as pcommon]))

(deftest file-path->ns-name-strips-roots-cleanly
  (testing "src root (5-char marker)"
    (is (= "foo.bar.baz" (b/file-path->ns-name "/x/src/foo/bar/baz.clj"))))

  (testing "test root must NOT leak a leading dot (the reported bug)"
    (is (= "captioning.engine.adapters.segmenter.stub-test"
           (b/file-path->ns-name
            "/home/charlie/PP/captioning/captioning-engine/test/captioning/engine/adapters/segmenter/stub_test.clj"))))

  (testing "dev + test-int roots"
    (is (= "foo.dev-helper" (b/file-path->ns-name "/x/dev/foo/dev_helper.clj")))
    (is (= "foo.itest" (b/file-path->ns-name "/x/test-int/foo/itest.clj"))))

  (testing "earliest root wins — a nested 'test' dir under src is preserved"
    (is (= "foo.test.bar" (b/file-path->ns-name "/x/src/foo/test/bar.clj"))))

  (testing "dialect extensions stripped"
    (is (= "a.b" (b/file-path->ns-name "/x/src/a/b.cljc")))
    (is (= "a.b" (b/file-path->ns-name "/x/test/a/b.cljs"))))

  (testing "no known root / nil -> nil"
    (is (nil? (b/file-path->ns-name "/x/other/foo.clj")))
    (is (nil? (b/file-path->ns-name nil)))))

(deftest ns-derivation-strips-EVERY-dialect-extension
  ;; Universe from the registry, not a list spelled here. Measured 2026-09-14:
  ;; the literal #"\.clj[cs]?$" both sites carried stripped only .clj/.cljc/
  ;; .cljs, so seven dialects derived a namespace with the extension still on
  ;; it (demo.my-file.cljd). That names nothing and throws nothing.
  (doseq [e ext/clojure-syntax-exts]
    (testing e
      (let [p (str "/x/src/demo/my_file" e)]
        (testing "bridges/file-path->ns-name"
          (is (= "demo.my-file" (b/file-path->ns-name p))))
        (testing "propagation.common/derive-ns-from-file-path"
          (is (= "demo.my-file" (pcommon/derive-ns-from-file-path p)))))))
  (testing "longest-match-first: .cljrs is not read as .cljr plus a stray s"
    (is (= "demo.my-file" (b/file-path->ns-name "/x/src/demo/my_file.cljrs")))
    (is (= "demo.my-file" (pcommon/derive-ns-from-file-path "/x/src/demo/my_file.cljrs"))))
  (testing "a non-source extension is left alone rather than guessed at"
    (is (= "demo.notes.md" (b/file-path->ns-name "/x/src/demo/notes.md")))))

(deftest query-memory-uses-carto-facade-keyword-args
  (let [seen (atom nil)
        fake (fn [& {:as opts}]
               (reset! seen opts)
               [{:id "e" :tags (:tags opts) :content "body"}])]
    (with-redefs [b/try-resolve (fn [sym]
                                  (when (= sym 'hive-carto.cartography.vectordb-facade/query-entries)
                                    fake))]
      (is (= [{:id "e" :tags ["carto" "qn:x/y"] :content "body"}]
             (b/query-memory ["carto" "qn:x/y"] "pid" :limit 7)))
      (is (= {:tags ["carto" "qn:x/y"]
              :limit 7
              :project-id "pid"
              :include-content? true}
             @seen)))))

(deftest scope-bucket-falls-back-to-raw-scope-when-resolver-absent
  (with-redefs [b/try-resolve (fn [_] nil)]
    (is (= ["some-scope"] (b/scope-bucket "some-scope"))
        "cold/leaf mode: raw spelling only (today's exact-match behavior)")
    (is (= [nil] (b/scope-bucket nil))
        "nil scope stays a single no-filter query")))

(deftest scope-bucket-unions-raw-pid-and-aliases
  (with-redefs [b/try-resolve (fn [sym]
                                (when (= sym 'hive-carto.cartography.scope/resolve-scope)
                                  (fn [_] {:pid "proj" :scopes ["proj" "/abs/proj"]})))]
    (is (= ["/somewhere/proj" "proj" "/abs/proj"]
           (b/scope-bucket "/somewhere/proj"))
        "raw spelling first, then canonical pid, then stored aliases, deduped")))

(deftest query-memory-reads-the-whole-scope-bucket
  (let [seen    (atom [])
        entries {"proj"      [{:id "a" :tags ["carto"]}]
                 "/abs/proj" [{:id "b" :tags ["carto"]}]}
        fake-q  (fn [& {:as opts}]
                  (let [spellings (or (seq (:project-ids opts)) [(:project-id opts)])]
                    (swap! seen conj (vec spellings))
                    (vec (mapcat #(get entries % []) spellings))))
        fake-rs (fn [_] {:pid "proj" :scopes ["proj" "/abs/proj"]})]
    (with-redefs [b/try-resolve (fn [sym]
                                  (case sym
                                    hive-carto.cartography.vectordb-facade/query-entries fake-q
                                    hive-carto.cartography.scope/resolve-scope           fake-rs
                                    nil))]
      (is (= [{:id "a" :tags ["carto"]} {:id "b" :tags ["carto"]}]
             (b/query-memory ["carto"] "proj" :limit 10))
          "entries indexed under ANY equivalent spelling are unioned")
      (is (= [["proj" "/abs/proj"]] @seen)
          "ONE facade query names every bucket spelling")
      (is (= 1 (count (b/query-memory ["carto"] "proj" :limit 1)))
          ":limit caps the merged result"))))

;; =============================================================================
;; Declared :carto :source-roots — the sibling of the snippet->location root fix
;; =============================================================================

(def ^:private repo-dir (System/getProperty "user.dir"))

(deftest file-path->ns-name-recovers-declared-source-roots
  (testing "proofs/ is declared in .hive-project.edn :carto :source-roots but is
            absent from deps.edn :paths — the ns must still be derivable"
    (let [file (.getPath (io/file repo-dir "proofs/hive_carto/proofs/locate_algebra.clj"))]
      (is (.isFile (io/file file))
          (str "fixture missing — run the suite from the repo root; looked for " file))
      (is (= "hive-carto.proofs.locate-algebra" (b/file-path->ns-name file))
          "arity 1 walks up to the project manifest and discovers proofs/")
      (is (= "hive-carto.proofs.locate-algebra" (b/file-path->ns-name file repo-dir))
          "arity 2 uses the supplied project-dir"))))

(deftest file-path->ns-name-keeps-default-roots-fast-and-first
  (testing "a src/ path never needs discovery and is unaffected by it"
    (let [file (.getPath (io/file repo-dir "src/hive_carto/carto_editing/bridges.clj"))]
      (is (= "hive-carto.carto-editing.bridges" (b/file-path->ns-name file)))
      (is (= "hive-carto.carto-editing.bridges" (b/file-path->ns-name file repo-dir))))))

(deftest file-path->ns-name-does-not-invent-roots
  (testing "a root nobody declares stays unresolvable"
    (is (nil? (b/file-path->ns-name "/x/proofs/foo/bar.clj" "/no/such/project/dir"))
        "an undiscoverable project-dir degrades to the default markers only")
    (is (nil? (b/file-path->ns-name (.getPath (io/file repo-dir "no_root_here/foo/bar.clj"))
                                    repo-dir))
        "hive-carto declares no such root")))

(deftest source-root-markers-fold-onto-discover-source-roots
  (testing "arity 0 is the static default set"
    (is (= ["/src/" "/test-int/" "/test/" "/dev/" "/resources/"]
           (b/source-root-markers))))

  (testing "arity 1 appends every root hive-shape discovers, deduped"
    (let [markers (b/source-root-markers repo-dir)]
      (is (= ["/src/" "/test-int/" "/test/" "/dev/" "/resources/"]
             (take 5 markers))
          "defaults stay first — the common case does no extra scanning")
      (is (contains? (set markers) "/proofs/")
          "the declared :carto :source-roots entry reaches the marker set")
      (is (contains? (set markers) "/dev-typed/"))
      (is (= (count markers) (count (distinct markers)))
          "no duplicate markers (src/dev/resources are declared AND default)"))))
