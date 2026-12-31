(ns hive-carto.cartography.handlers.preview-no-write-trifecta-test
  "A preview never writes.

   Every write command that advertises a preview leaves its target file
   byte-identical when ANY preview spelling is passed (`:preview? true`,
   `:preview true`, `:dry-run true`), and its answer says it previewed.
   Measured 2026-10-08 before the fix: rename-symbol and refactor-tx read
   `:preview true` as absent and wrote; delete-file deleted under
   `:preview? true :i-mean-it true`."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.handlers.composites :as composites]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-carto.cartography.handlers.refactor-tx :as refactor-tx]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private src
  "(ns scratch.fx)\n\n(defn keep-me [] (drop-me))\n\n(defn drop-me [] 2)\n")

(defn- fixture
  "A fresh scratch project under the temp dir: {:root :file}."
  []
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                       "preview-no-write" (make-array java.nio.file.attribute.FileAttribute 0)))
        dir  (doto (java.io.File. root "src/scratch") .mkdirs)
        f    (java.io.File. dir "fx.clj")]
    (spit f src)
    {:root (.getPath root) :file (.getPath f)}))

(def ^:private commands
  "command -> (fn [fixture preview-params] response).

   extract-namespace is not here: it resolves its source-qns through the
   carto KG or the hive-root ns->file fallback, and neither reaches an
   unindexed temp-dir fixture, so the case would test qn resolution rather
   than the preview. Its preview branch returns `render-preview` before
   `apply-patch!` (handlers.composites/handle-extract-namespace) and reads
   every spelling through `common/preview-requested?`."
  {:delete-form (fn [{:keys [file]} p]
                  (form-ops/handle-delete-form
                   (merge {:qn "scratch.fx/drop-me" :file file} p)))
   :write-form  (fn [{:keys [file]} p]
                  (form-ops/handle-write-form
                   (merge {:qn "scratch.fx/drop-me" :file file
                           :new-body "(defn drop-me [] 3)"} p)))
   :insert-form (fn [{:keys [file]} p]
                  (form-ops/handle-insert-form
                   (merge {:after "scratch.fx/drop-me" :file file
                           :new-body "(defn z [] 3)"} p)))
   :rename-symbol (fn [{:keys [root file]} p]
                    (composites/handle-rename-symbol
                     (merge {:qn "scratch.fx/drop-me" :new-name "gone"
                             :file file :scope root} p)))
   :refactor-tx (fn [{:keys [root file]} p]
                  (refactor-tx/handle-refactor-tx
                   (merge {:ops [{:op :delete-form :qn "scratch.fx/drop-me" :file file}]
                           :root root} p)))
   :delete-file (fn [{:keys [root file]} p]
                  (form-ops/handle-delete-file
                   (merge {:file file :scope root :i-mean-it true} p)))})

(def ^:private spellings
  {:preview?    {:preview? true}
   :preview     {:preview true}
   :dry-run     {:dry-run true}
   :text-true   {:preview? "true"}})

(defn- tree
  "Relative path -> content of every file under `root`."
  [root]
  (let [base (.toPath (java.io.File. ^String root))]
    (into {}
          (for [^java.io.File f (file-seq (java.io.File. ^String root))
                :when (.isFile f)]
            [(str (.relativize base (.toPath f))) (slurp f)]))))

(defn preview-outcome
  "Run `command` with preview spelling `spelling` on a fresh fixture.
   -> {:byte-identical? bool :says-preview? bool}. :byte-identical? holds
   only when the fixture file is unchanged AND no file appeared or vanished
   anywhere under the fixture root (an extract-namespace preview must not
   create its target file)."
  [[command spelling]]
  (let [{:keys [root file] :as fx} (fixture)
        before  (tree root)
        resp    ((get commands command) fx (get spellings spelling))
        f       (java.io.File. ^String file)
        payload (try (json/read-str (:text resp) :key-fn keyword)
                     (catch Exception _ {}))]
    {:byte-identical? (and (.exists f) (= src (slurp f)) (= before (tree root)))
     :says-preview?   (boolean (or (true? (:preview? payload))
                                   (true? (:preview payload))
                                   (true? (:dry-run? payload))))}))

(def ^:private cases
  (into {}
        (for [c (keys commands) s (keys spellings)]
          [(keyword (str (name c) "--" (name s))) [c s]])))

(deftrifecta preview-never-writes
  hive-carto.cartography.handlers.preview-no-write-trifecta-test/preview-outcome
  {:golden-path "test/golden/hive-carto/preview-never-writes.edn"
   :cases       cases
   :gen         (gen/tuple (gen/elements (keys commands))
                           (gen/elements (keys spellings)))
   :pred        #(= {:byte-identical? true :says-preview? true} %)
   :num-tests   20
   :mutations   [["preview-flag-ignored"
                  (fn [[command _]]
                    (let [{:keys [file] :as fx} (fixture)]
                      ((get commands command) fx {})
                      {:byte-identical? (let [f (java.io.File. ^String file)]
                                          (and (.exists f) (= src (slurp f))))
                       :says-preview?   false}))]]})

(deftest preview-requested-reads-every-spelling
  (testing "every dry-run spelling is a preview request; absence and false are not"
    (is (every? common/preview-requested?
                [{:preview? true} {:preview true} {:dry-run "true"} {:dryRun true}
                 {:preview? "true"}]))
    (is (not-any? common/preview-requested?
                  [{} {:preview? false} {:preview "false"} {:preview? "false"}]))))
