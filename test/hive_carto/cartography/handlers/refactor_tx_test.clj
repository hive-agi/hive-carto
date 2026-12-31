(ns hive-carto.cartography.handlers.refactor-tx-test
  "Trifecta tests for handle-refactor-tx — atomic multi-op edit (U1.1).

   HAPPY: preview returns patch summary without touching disk;
          single-op commit applies one CartoPatch leaf end-to-end.
   SAD:   one op fails mid-way → snapshot rollback restores every
          touched file (including those that didn't exist pre-tx).
   EVIL:  bad spec (empty ops, unknown op kw, missing required keys,
          non-sequential ops) → early reject with :error in :text.

   `error-result` returns {:type \"text\" :text json-with-:error},
   no :isError marker — assertions read the JSON `:error` key."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-test.sandbox :as sandbox]
            [hive-carto.cartography.handlers.refactor-tx :as rtx]
            [hive-carto.artisan.carto.apply.propagation :as propagation]
            [hive-shape.parse.address :as form-address]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(def ^:private src-alpha
  (str "(ns my.app.core)\n\n"
       "(defn alpha [x] (inc x))\n"))

(def ^:private src-alpha-beta
  (str "(ns my.app.core)\n\n"
       "(defn alpha [x] (inc x))\n\n"
       "(defn beta  [y] (dec y))\n"))

(defn- temp-clj
  "Write `content` to a fresh temp .clj file inside its OWN temp directory.
   Auto-deleted on JVM exit. Returns the absolute path.

   The containing directory doubles as the write scope: carto contains every
   patch path to its scope's canonical root and refuses escapees as
   :patch/outside-scope (879f7e4), so a fixture must sit under the scope it is
   edited with. Pair with `scope-of`."
  ([] (temp-clj src-alpha))
  ([content]
   (let [dir (java.nio.file.Files/createTempDirectory
              "refactor-tx-" (make-array java.nio.file.attribute.FileAttribute 0))
         d   (doto (.toFile dir) .deleteOnExit)
         f   (doto (java.io.File. d "core.clj") .deleteOnExit)]
     (spit f content)
     (.getAbsolutePath f))))

(defn- scope-of
  "The write scope for a fixture produced by `temp-clj`: its parent directory."
  [path]
  (.getParent (java.io.File. ^String path)))

(defn- decode
  "Read the JSON-encoded :text payload back as a Clojure map with keyword
   keys. error-result + text-result both serialize via clojure.data.json
   with default string keys; we round-trip with :key-fn keyword so tests
   can assert on (:error d) / (:ok? d) directly."
  [result]
  (let [text (or (:text result) (pr-str result))]
    (try
      (let [parsed (json/read-str text :key-fn keyword)]
        (if (map? parsed) parsed {:text text}))
      (catch Exception _ {:text text}))))

(defn- normalize-op
  [spec]
  ((deref #'rtx/spec->patch*) spec 7))

(deftest normalize-op-dispatch-characterization
  (testing "write-form and replace-form normalize the same replacement"
    (doseq [op [:write-form :replace-form "replace-form" ":write-form"]]
      (let [patch (normalize-op {:op op :qn "demo.core/a" :file "core.clj"
                                 :new-body "(defn a [] 1)" :target-line 2 :target-col 3})]
        (is (= {:qn "demo.core/a" :address nil :new-body "(defn a [] 1)"
                :file "core.clj" :target-line 2 :target-col 3}
               (dissoc patch :adt/variant :adt/type :target)))
        (is (= "demo.core/a" (get-in patch [:target :qn]))))
      (is (= {:err "op #7: :qn, :address, or :target with qn required for :replace-form/:write-form"}
             (normalize-op {:op op :new-body "x"})))
      (is (= {:err "op #7: :file required with :address"}
             (normalize-op {:op op :address "@1~abc" :new-body "x"})))
      (is (= {:err "op #7: :new-body required for :replace-form/:write-form"}
             (normalize-op {:op op :qn "demo.core/a"})))))
  (testing "insert-form accepts either body spelling and preserves anchors"
    (is (= {:err "op #7: :file required for :insert-form"}
           (normalize-op {:op :insert-form :body "(def a 1)"})))
    (is (= {:err "op #7: :body/:new-body required for :insert-form"}
           (normalize-op {:op :insert-form :file "core.clj"})))
    (let [patch (normalize-op {:op :insert-form :file "core.clj"
                               :new-body "(def a 1)" :after "a" :before "b"})]
      (is (= :patch/insert-form (:adt/variant patch)))
      (is (= "(def a 1)" (:body patch)))
      (is (= "a" (:after patch)))
      (is (= "b" (:before patch)))))
  (testing "delete-form accepts named, addressed, and positional targets"
    (is (= {:err (str "op #7: :qn, :address, :target with qn, or :file + :target-line"
                      " required for :delete-form")}
           (normalize-op {:op :delete-form})))
    (is (= {:err "op #7: :file required with :address"}
           (normalize-op {:op :delete-form :address "@1~abc"})))
    (let [patch (normalize-op {:op :delete-form :file "core.clj" :target-line 2})]
      (is (= {:adt/variant :patch/delete-form :adt/type :CartoPatch
              :qn nil :address nil :file "core.clj"
              :target {:adt/variant :target/file-position :adt/type :CodeTarget
                       :file "core.clj" :line 2 :col nil}}
             patch))))
  (testing "create-file keeps its validation order and ns-form alias"
    (is (= {:err "op #7: :file required for :create-file"}
           (normalize-op {:op :create-file :content "x"})))
    (is (= {:err "op #7: :ns-form/:content required for :create-file"}
           (normalize-op {:op :create-file :file "fresh.clj"})))
    (is (= {:adt/variant :patch/create-file :adt/type :CartoPatch
            :file "fresh.clj" :ns-form "(ns fresh)"}
           (normalize-op {:op :create-file :file "fresh.clj" :ns-form "(ns fresh)"}))))
  (testing "require operations preserve aliases, refers, and exact errors"
    (doseq [op [:add-require :remove-require]]
      (is (= {:err (str "op #7: :file required for " op)}
             (normalize-op {:op op :ns "clojure.set"})))
      (is (= {:err (str "op #7: :ns required for " op)}
             (normalize-op {:op op :file "core.clj"}))))
    (is (= {:adt/variant :patch/add-require :adt/type :CartoPatch
            :file "core.clj" :ns "clojure.set" :as "set" :refer ['union]}
           (normalize-op {:op :add-require :file "core.clj" :ns "clojure.set"
                          :alias 'set :refer ['union]})))
    (is (= {:adt/variant :patch/remove-require :adt/type :CartoPatch
            :file "core.clj" :ns "clojure.set"}
           (normalize-op {:op :remove-require :file "core.clj" :ns "clojure.set"})))))

(deftest normalize-op-domain-operations-characterization
  (testing "alias-def keeps defaults and exact validation text"
    (doseq [[spec message] [[{:target-qn "demo/a" :name "a"} ":file required for :alias-def"]
                            [{:file "core.clj" :target-qn "demo/a"} ":name required for :alias-def"]
                            [{:file "core.clj" :name "a"} ":target-qn required for :alias-def"]]]
      (is (= {:err (str "op #7: " message)} (normalize-op (assoc spec :op :alias-def)))))
    (is (= {:adt/variant :patch/alias-def :adt/type :CartoPatch
            :file "core.clj" :name "a" :target-qn "demo/a"
            :visibility :private :anchor-before "b"}
           (normalize-op {:op :alias-def :file "core.clj" :name "a"
                          :target-qn "demo/a" :anchor-before "b"}))))
  (testing "insert-declare normalizes names and after-ns? without side effects"
    (is (= {:err "op #7: :file required for :insert-declare"}
           (normalize-op {:op :insert-declare :names ["a"]})))
    (doseq [names [nil [] {} "a"]]
      (is (= {:err (str "op #7: :names required for :insert-declare "
                        "(non-empty seq of strings)")}
             (normalize-op {:op :insert-declare :file "core.clj" :names names}))))
    (is (= {:adt/variant :patch/insert-declare :adt/type :CartoPatch
            :file "core.clj" :names ["a" "b"] :after-ns? false}
           (normalize-op {:op :insert-declare :file "core.clj"
                          :names '("a" "b") :after-ns? false}))))
  (testing "EDN operations preserve all validation and normalized patch fields"
    (doseq [[op suffix] [[:edn-assoc-in ":edn-assoc-in"] [:edn-dissoc-in ":edn-dissoc-in"]]]
      (is (= {:err (str "op #7: :file required for " suffix)}
             (normalize-op {:op op :key-path [:a] :new-body "1"})))
      (is (= {:err (str "op #7: " suffix " requires a .edn file")}
             (normalize-op {:op op :file "config.clj" :key-path [:a] :new-body "1"})))
      (doseq [path [nil [] [:a] '(:a)] :when (not= path [:a])]
        (is (= {:err (str "op #7: non-empty :key-path vector required for " suffix)}
               (normalize-op {:op op :file "config.edn" :key-path path :new-body "1"})))))
    (is (= {:err "op #7: :new-body required for :edn-assoc-in"}
           (normalize-op {:op :edn-assoc-in :file "config.edn" :key-path [:a]})))
    (is (= {:adt/variant :patch/edn-assoc-in :adt/type :CartoPatch
            :file "config.edn" :key-path [:a] :new-body "1"}
           (normalize-op {:op :edn-assoc-in :file "config.edn" :key-path [:a] :new-body "1"})))
    (is (= {:adt/variant :patch/edn-dissoc-in :adt/type :CartoPatch
            :file "config.edn" :key-path [:a]}
           (normalize-op {:op :edn-dissoc-in :file "config.edn" :key-path [:a]}))))
  (testing "unknown and missing operations reproduce the default error exactly"
    (doseq [op [:unknown nil 42]]
      (is (= {:err (str "op #7: unknown :op '" (pr-str op) "' -- valid: "
                        ":write-form/:replace-form, :insert-form, :delete-form, :create-file, "
                        ":add-require, :remove-require, :alias-def, :insert-declare, "
                        ":edn-assoc-in, :edn-dissoc-in; text ops (a transaction "
                        "of their own): :raw-splice, :find-replace, :coll-insert")}
             (normalize-op {:op op}))))))

;; =============================================================================
;; EVIL — input validation
;; =============================================================================

(deftest evil-empty-ops
  (testing "empty :ops vec rejected"
    (let [r (rtx/handle-refactor-tx {:ops []})
          d (decode r)]
      (is (some? (:error d)) "decoded payload carries :error key")
      (is (str/includes? (str (:error d)) "empty")))))

(deftest evil-missing-ops
  (testing "no :ops key rejected"
    (let [r (rtx/handle-refactor-tx {})
          d (decode r)]
      (is (some? (:error d)))
      (is (str/includes? (str (:error d)) "required")))))

(deftest evil-non-sequential-ops
  (testing ":ops as a map (not sequential) rejected"
    (let [r (rtx/handle-refactor-tx {:ops {:foo :bar}})
          d (decode r)]
      (is (some? (:error d))))))

(deftest evil-unknown-op
  (testing "unknown :op kw rejected with op index"
    (let [r (rtx/handle-refactor-tx
             {:ops [{:op :write-form :qn "ns/x" :new-body "(defn x [])"}
                    {:op :nope :file "/tmp/x"}]})
          d (decode r)]
      (is (some? (:error d)))
      (is (str/includes? (str (:error d)) "unknown"))
      (is (str/includes? (str (:error d)) "#1")))))

(deftest evil-missing-required-key-write-form
  (testing ":write-form without :qn rejected"
    (let [r (rtx/handle-refactor-tx {:ops [{:op :write-form :new-body "(defn x [])"}]})
          d (decode r)]
      (is (some? (:error d)))
      (is (str/includes? (str (:error d)) ":qn")))))

(deftest evil-missing-required-key-insert-form
  (testing ":insert-form without :body rejected"
    (let [r (rtx/handle-refactor-tx {:ops [{:op :insert-form :file "/tmp/x"}]})
          d (decode r)]
      (is (some? (:error d)))
      (is (str/includes? (str (:error d)) ":body")))))

(deftest evil-non-map-op-spec
  (testing "non-map entry inside :ops rejected"
    (let [r (rtx/handle-refactor-tx {:ops ["not-a-map"]})
          d (decode r)]
      (is (some? (:error d))))))

;; =============================================================================
;; HAPPY — preview short-circuits all I/O
;; =============================================================================

(deftest happy-preview-multi-op
  (testing "preview mode returns summary without writing"
    (let [path (temp-clj)
          orig (slurp path)
          r    (rtx/handle-refactor-tx
                {:ops [{:op :insert-form :file path
                        :body "(defn beta [y] y)" :after "alpha"}
                       {:op :add-require :file path
                        :ns "clojure.set" :as "set"}]
                 :preview? true})
          d    (decode r)]
      (is (= "refactor-tx" (:command d)))
      (is (true? (:ok? d)) (str "expected :ok? true, got " d))
      (is (true? (:preview? d)))
      (is (= orig (slurp path)) "file unchanged in preview")
      (is (= 2 (get-in d [:summary :ops])))
      (is (= 1 (get-in d [:summary :inserts])))
      (is (= 1 (get-in d [:summary :requires-added]))))))

(deftest happy-preview-touches-all-variants
  (testing "preview accepts every supported op variant without disk writes"
    (let [path (temp-clj src-alpha-beta)
          new-path (str path ".new")
          orig (slurp path)
          r    (rtx/handle-refactor-tx
                {:ops [{:op :write-form :qn "my.app.core/alpha"
                        :new-body "(defn alpha [x] (* x 2))" :file path}
                       {:op :insert-form :file path
                        :body "(defn gamma [z] z)" :after "beta"}
                       {:op :delete-form :qn "my.app.core/beta" :file path}
                       {:op :add-require :file path :ns "clojure.set" :as "set"}
                       {:op :remove-require :file path :ns "stale.lib"}
                       {:op :create-file :file new-path
                        :ns-form "(ns my.app.new)\n"}
                       {:op :alias-def :file path :name "doubler"
                        :target-qn "clojure.core/+"}
                       {:op :insert-declare :file path
                        :names ["forward-x" "forward-y"]}]
                 :preview? true})
          d    (decode r)]
      (is (true? (:ok? d)))
      (is (= 8 (get-in d [:summary :ops])))
      (is (= orig (slurp path)) "source unchanged in preview")
      (is (not (.exists (io/file new-path))) "new file NOT created in preview"))))

(deftest add-require-before-same-file-form-edits-is-atomic
  (sandbox/with-sandbox
    [sb {"src/demo/core.clj"
         (str "(ns demo.core)\n\n"
              "(defn a [] 1)\n"
              "(defn b [] 2)\n"
              "(defn c [] 3)\n"
              "(defn d [] 4)\n")}]
    (let [path ((:file sb) "src/demo/core.clj")
          out  (rtx/handle-refactor-tx
                {:scope (:dir sb)
                 :ops [{:op :add-require :file path
                        :ns "clojure.set" :as "set"}
                       {:op :write-form :file path :qn "demo.core/a"
                        :new-body "(defn a [] 10)"}
                       {:op :write-form :file path :qn "demo.core/b"
                        :new-body "(defn b [] 20)"}
                       {:op :delete-form :file path :qn "demo.core/c"}
                       {:op :delete-form :file path :qn "demo.core/d"}]})
          data (decode out)
          after (slurp path)]
      (is (true? (:ok? data)) (pr-str data))
      (is (= 5 (:ops-executed data)))
      (is (str/includes? after "[clojure.set :as set]"))
      (is (str/includes? after "(defn a [] 10)"))
      (is (str/includes? after "(defn b [] 20)"))
      (is (not (str/includes? after "(defn c")))
      (is (not (str/includes? after "(defn d"))))))

;; CARTO-TX-SPLICE-REVERT instance 3: add-require on a namespace ALREADY
;; required matched by :ns alone, wrote nothing, and still reported
;; requires-added 1. The three outcomes are now explicit.

(defn- add-require-tx
  "Run a single :add-require of hive-mcp.tools.core :as core against a sandbox
   file holding `ns-src`. Returns [decoded-payload before after]."
  [ns-src]
  (let [content (str ns-src "\n\n(defn f [] (mcp-error))\n")]
    (sandbox/with-sandbox
      [sb {"src/demo/git.clj" content}]
      (let [path ((:file sb) "src/demo/git.clj")
            out  (rtx/handle-refactor-tx
                  {:scope (:dir sb)
                   :ops   [{:op :add-require :file path
                            :ns "hive-mcp.tools.core" :as "core"}]})]
        [(decode out) content (slurp path)]))))

(deftest add-require-merges-alias-into-existing-refer-entry
  (let [[d _ after] (add-require-tx
                     "(ns demo.git\n  (:require [hive-mcp.tools.core :refer [mcp-error]]))")]
    (is (true? (:ok? d)) (pr-str d))
    (is (str/includes? after "[hive-mcp.tools.core :as core :refer [mcp-error]]")
        "alias merged, :refer kept")
    (is (= 1 (get-in d [:summary :requires-added])))
    (is (nil? (:noop-ops d)) "a merge is an edit, not a no-op")))

(deftest add-require-with-alias-already-present-is-a-noop
  (let [[d before after] (add-require-tx
                          "(ns demo.git\n  (:require [hive-mcp.tools.core :as core :refer [mcp-error]]))")]
    (is (true? (:ok? d)) (pr-str d))
    (is (= before after) "file untouched")
    (is (= [{:op-index 0 :reason "already-required"}] (:noop-ops d)))
    (is (= 0 (get-in d [:summary :requires-added]))
        "a require the file already held is not counted as added")
    (is (= 1 (get-in d [:summary :requires-unchanged])))))

(deftest add-require-with-different-alias-is-refused
  (let [[d before after] (add-require-tx
                          "(ns demo.git\n  (:require [hive-mcp.tools.core :as tc :refer [mcp-error]]))")]
    (is (false? (:ok? d)) (pr-str d))
    (is (= before after) "nothing kept")
    (is (str/includes? (str (:detail d)) "alias-conflict") (pr-str d))))

;; =============================================================================
;; SAD — rollback on mid-tx failure
;; =============================================================================
;;
;; Strategy: queue a valid op followed by an op that targets a phantom
;; file. Phase-1 of the tx writes the first op's content; the second op
;; fails inside execute-op!; apply-patch! rolls every snapshot file back
;; to pre-tx content. Asserts the source file is byte-identical to its
;; original.

(deftest sad-rollback-on-second-op-failure
  (testing "rollback restores first file when second op references phantom path"
    (let [path  (temp-clj src-alpha-beta)
          orig  (slurp path)
          ;; phantom sits INSIDE the scope root, so the tx fails on the
          ;; missing file (the behaviour under test) rather than being
          ;; refused up-front as :patch/outside-scope.
          ghost (str (scope-of path) "/phantom_" (rand-int 999999) ".clj")
          r     (rtx/handle-refactor-tx
                 {:scope (scope-of path)
                  :ops [{:op :insert-form :file path
                         :body "(defn gamma [z] z)" :after "alpha"}
                        ;; This op targets a file that does NOT exist —
                        ;; insert-form-file will error → apply-patch! rolls
                        ;; back the snapshot it took before phase 1.
                        {:op :insert-form :file ghost
                         :body "(defn delta [w] w)" :after "alpha"}]})
          d     (decode r)]
      (is (false? (:ok? d)) (str "expected :ok? false, got " d))
      (is (some? (:error d)) "error key present")
      (is (= orig (slurp path))
          "first file restored to pre-tx content after rollback")
      (is (not (.exists (io/file ghost)))
          "phantom file remains absent")
      (is (contains? d :rollback-ok?)
          "response surfaces :rollback-ok? marker"))))

;; =============================================================================
;; HAPPY — single-op commit (real disk write)
;; =============================================================================

(deftest happy-single-insert-commit
  (testing "single :insert-form applied to disk and reflected in result"
    (let [path (temp-clj)
          r    (rtx/handle-refactor-tx
                {:scope (scope-of path)
                 :ops [{:op :insert-form :file path
                        :body "(defn beta [y] y)" :after "alpha"}]})
          d    (decode r)]
      (is (true? (:ok? d)) (str "expected :ok? true, got " d))
      (is (str/includes? (slurp path) "beta")
          "inserted form persisted to disk")
      (is (= 1 (get-in d [:summary :ops])))
      (is (= 1 (get-in d [:summary :inserts]))))))

(deftest happy-create-file-dispatches-re-scan
  (testing "each committed :create-file triggers a re-scan so the new ns gets indexed"
    (let [dir   (java.nio.file.Files/createTempDirectory
                 "rtx-newfile" (make-array java.nio.file.attribute.FileAttribute 0))
          path  (str dir "/fresh_ns.clj")
          calls (atom [])]
      (with-redefs [propagation/dispatch-re-scan! (fn [ev] (swap! calls conj ev) nil)]
        (let [d (decode (rtx/handle-refactor-tx
                         {:scope (str dir)
                          :ops [{:op :create-file :file path
                                 :content "(ns fresh-ns)\n\n(defn f [x] x)\n"}]}))]
          (is (true? (:ok? d)) (str "expected :ok? true, got " d))
          (is (= [path] (mapv :file @calls))
              "created-but-never-indexed is the CARTO-NEWFILE incident class")))))
  (testing "preview dispatches no re-scan"
    (let [dir   (java.nio.file.Files/createTempDirectory
                 "rtx-newfile" (make-array java.nio.file.attribute.FileAttribute 0))
          path  (str dir "/fresh_ns.clj")
          calls (atom [])]
      (with-redefs [propagation/dispatch-re-scan! (fn [ev] (swap! calls conj ev) nil)]
        (rtx/handle-refactor-tx
         {:scope (str dir)
          :ops [{:op :create-file :file path :content "(ns fresh-ns)\n"}]
          :preview? true})
        (is (empty? @calls) "preview must not dispatch")))))

(deftest worktree-root-reanchors-containment-and-skips-re-scan
  (testing "a :root aims the tx at a tree the scoped index does not describe"
    (let [canonical (java.nio.file.Files/createTempDirectory
                     "rtx-canonical" (make-array java.nio.file.attribute.FileAttribute 0))
          worktree  (java.nio.file.Files/createTempDirectory
                     "rtx-worktree" (make-array java.nio.file.attribute.FileAttribute 0))
          path      (str worktree "/fresh_ns.clj")
          calls     (atom [])]
      (with-redefs [propagation/dispatch-re-scan! (fn [ev] (swap! calls conj ev) nil)]
        (let [d (decode (rtx/handle-refactor-tx
                         {:scope (str canonical)
                          :root  (str worktree)
                          :ops [{:op :create-file :file path
                                 :content "(ns fresh-ns)\n"}]}))]
          (is (true? (:ok? d)) (str "expected :ok? true, got " d))
          (is (.exists (io/file path)) "written inside the supplied root")
          (is (= (str worktree) (:root d))
              "the response names the root it actually anchored on")
          (is (empty? @calls)
              "re-scanning worktree paths under the scope's project id is the
               index pollution :root exists to avoid")
          (is (nil? (:verified? d))
              "the scope-keyed gate abstained -- no verification is claimed")
          (is (str/includes? (str (:verify-skipped d)) "worktree-root")
              "and the abstention is reported, not silent")))))
  (testing "the same op WITHOUT :root is still refused -- the path escapes"
    (let [canonical (java.nio.file.Files/createTempDirectory
                     "rtx-canonical" (make-array java.nio.file.attribute.FileAttribute 0))
          worktree  (java.nio.file.Files/createTempDirectory
                     "rtx-worktree" (make-array java.nio.file.attribute.FileAttribute 0))
          path      (str worktree "/fresh_ns.clj")
          d         (decode (rtx/handle-refactor-tx
                             {:scope (str canonical)
                              :ops [{:op :create-file :file path
                                     :content "(ns fresh-ns)\n"}]}))]
      (is (false? (:ok? d)) (str "expected :ok? false, got " d))
      (is (str/includes? (str (:error d)) "outside-scope"))
      (is (not (.exists (io/file path)))
          "refused before any filesystem effect"))))
(deftest evil-address-without-file
  (testing "an address carries no scope of its own — :file is mandatory"
    (let [path (temp-clj)
          orig (slurp path)
          d    (decode (rtx/handle-refactor-tx
                        {:scope (scope-of path)
                         :ops [{:op :write-form
                                :address "my.app.core/defn:alpha"
                                :new-body "(defn alpha [x] (+ x 2))"}]}))]
      (is (some? (:error d)) (str "expected an :error, got " d))
      (is (str/includes? (str (:error d)) ":file required with :address"))
      (is (= orig (slurp path)) "refused before any filesystem effect"))))

(deftest happy-preview-address-replace-writes-nothing
  (testing "an address-keyed replace previews like any other op"
    (let [path (temp-clj src-alpha-beta)
          orig (slurp path)
          d    (decode (rtx/handle-refactor-tx
                        {:scope (scope-of path)
                         :preview? true
                         :ops [{:op :write-form :file path
                                :address "my.app.core/defn:alpha"
                                :new-body "(defn alpha [x] (+ x 2))"}]}))]
      (is (true? (:ok? d)) (str "expected :ok? true, got " d))
      (is (true? (:preview? d)))
      (is (= 1 (get-in d [:summary :replaces])))
      (is (= orig (slurp path)) "file unchanged in preview"))))

(deftest happy-address-replace-and-delete-commit
  (testing "replace and delete addressed by name commit atomically"
    (let [path (temp-clj src-alpha-beta)
          d    (decode (rtx/handle-refactor-tx
                        {:scope (scope-of path)
                         :ops [{:op :write-form :file path
                                :address "my.app.core/defn:alpha"
                                :new-body "(defn alpha [x] (+ x 2))"}
                               {:op :delete-form :file path
                                :address "my.app.core/defn:beta"}]}))
          out  (slurp path)]
      (is (true? (:ok? d)) (str "expected :ok? true, got " d))
      (is (= 2 (:ops-executed d)))
      (is (= [path] (:files-changed d)))
      (is (str/includes? out "(defn alpha [x] (+ x 2))") "replacement landed")
      (is (not (str/includes? out "beta")) "deletion landed")
      (is (str/includes? out "(ns my.app.core)")
          "the untouched forms survive both splices"))))

(deftest sad-rollback-restores-an-address-write
  (testing "a later failing op un-does the address splice that already ran"
    (let [path  (temp-clj src-alpha-beta)
          orig  (slurp path)
          ghost (str (scope-of path) "/phantom_" (rand-int 999999) ".clj")
          d     (decode (rtx/handle-refactor-tx
                         {:scope (scope-of path)
                          :ops [{:op :write-form :file path
                                 :address "my.app.core/defn:alpha"
                                 :new-body "(defn alpha [x] (+ x 2))"}
                                {:op :insert-form :file ghost
                                 :body "(defn delta [w] w)" :after "alpha"}]}))]
      (is (false? (:ok? d)) (str "expected :ok? false, got " d))
      (is (true? (:rollback-ok? d)))
      (is (= 1 (:ops-before-failure d))
          "the address op had already executed when the tx failed")
      (is (= orig (slurp path))
          "the address splice is rolled back with everything else"))))

(deftest sad-stale-fingerprint-address-is-refused
  (testing "a structural address stops resolving once the form it fingerprinted changes"
    (let [path (temp-clj src-alpha-beta)
          fp   (first (form-address/address-strings
                       (:address (form-address/resolve-address
                                  path (slurp path) "my.app.core/alpha"))))
          _    (is (str/starts-with? fp "@") (str "expected a structural id, got " fp))
          ok   (decode (rtx/handle-refactor-tx
                        {:scope (scope-of path)
                         :ops [{:op :write-form :file path :address fp
                                :new-body "(defn alpha [x] (+ x 9))"}]}))
          after (slurp path)
          replayed (decode (rtx/handle-refactor-tx
                            {:scope (scope-of path)
                             :ops [{:op :write-form :file path :address fp
                                    :new-body "(defn alpha [x] (+ x 99))"}]}))]
      (is (true? (:ok? ok)) (str "first apply should succeed, got " ok))
      (is (str/includes? after "(+ x 9)"))
      (is (false? (:ok? replayed))
          "replaying the spent fingerprint must not hit whatever now sits there")
      (is (= "replace-form-failed" (:reason replayed)))
      (is (str/includes? (str (:detail replayed)) "stale"))
      (is (= after (slurp path)) "the refused replay left the file alone"))))
