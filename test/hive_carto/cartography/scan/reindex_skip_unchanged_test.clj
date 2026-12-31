;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.reindex-skip-unchanged-test
  "The post-write reindex (single-file index leg, then the scan-files! KG
   leg) skips forms whose content-hash is unchanged: a form that only moved
   gets a position write, never an embed. The KG it leaves must equal the KG
   a full rescan of the file into an empty store leaves, for a header
   prepend, a one-form edit and a form add/remove."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [hive-carto.artisan.carto.apply.propagation.common :as common]
            [hive-carto.artisan.carto.apply.propagation.index-file :as index-file]
            [hive-carto.cartography.reconcile.edges :as reconcile-edges]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.adapters :as adapters]
            [hive-carto.cartography.scan.dedupe :as dedupe]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-carto.cartography.scan.edge :as scan-edge]
            [hive-carto.cartography.scan.entry :as entry]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.cartography.test-support.mem-slot :as mem-slot]
            [hive-carto.cartography.vectordb.ids :as ids]
            [hive-carto.runtime.ports :as runtime])
  (:import [clojure.lang LineNumberingPushbackReader]
           [java.io StringReader]))

(def ^:private pid "reindex-skip-fixture")

(def ^:private fixture-ns "bench.fixture")

;; =============================================================================
;; Fixture sources
;; =============================================================================

(defn- defn-src [i]
  (str "(defn f" i "\n  \"Doc " i ".\"\n  [x]\n  "
       (if (pos? i) (str "(f" (dec i) " (inc x))") "x") ")\n\n"))

(defn- source
  "The fixture: an ns form and the defns `ids` (ints, or strings taken
   verbatim), in order."
  [ids]
  (apply str "(ns " fixture-ns ")\n\n"
         (map #(if (string? %) % (defn-src %)) ids)))

(def ^:private base (source (range 30)))

(def ^:private header-prepend
  (str ";; Copyright header line one.\n;; Copyright header line two.\n\n" base))

(def ^:private one-form-edit
  (source (concat (range 10)
                  ["(defn f10\n  \"Doc ten, rewritten\n  over two lines.\"\n  [x]\n  (f9 (inc x)))\n\n"]
                  (range 11 30))))

(def ^:private add-remove
  (source (concat (range 13)
                  ["(defn g\n  \"New.\"\n  [x]\n  (f3 x))\n\n"]
                  (range 13 29))))

;; =============================================================================
;; Analysis double: var-defs and call sites read off the fixture itself
;; =============================================================================

(defn- call-sites
  "Every (fN ...) or (g ...) call in `src` as an LSP-shaped call row."
  [file src]
  (let [rdr (LineNumberingPushbackReader. (StringReader. src))]
    (loop [acc []]
      (let [form (read {:eof ::eof} rdr)]
        (if (= ::eof form)
          acc
          (recur
           (if (and (seq? form) (= 'defn (first form)))
             (let [caller (second form)]
               (into acc
                     (for [sub (tree-seq coll? seq (drop 2 form))
                           :when (and (seq? sub) (symbol? (first sub))
                                      (re-matches #"f\d+|g" (name (first sub))))]
                       {:caller-ns (symbol fixture-ns) :caller-fn caller
                        :callee-ns (symbol fixture-ns) :callee-fn (first sub)
                        :file file :row (:line (meta sub)) :col (:column (meta sub))})))
             acc)))))))

(defn- defined [src]
  (map second (filter #(and (seq? %) (= 'defn (first %)))
                      (read-string (str "[" src "]")))))

;; =============================================================================
;; In-memory index: rows, an embed counter and a position-write counter
;; =============================================================================

(defn- hash-fn
  "The production content hash, which collapses whitespace."
  [content]
  (ids/content-hash content))

(defn- make-index []
  {:rows (atom {}) :embeds (atom 0) :moves (atom 0) :kg (mem-slot/create!)})

(defn- index-chunk! [{:keys [rows embeds]} chunk]
  (swap! embeds + (count chunk))
  (doseq [e chunk]
    (swap! rows assoc (str (:id e))
           (select-keys e [:id :content :content-hash :tags :project-id])))
  (mapv (comp str :id) chunk))

(defn- position-writer [{:keys [rows moves]}]
  (fn [updates]
    (mapv (fn [{:keys [id tags]}]
            (when (contains? @rows id)
              (swap! rows assoc-in [id :tags] (vec tags))
              (swap! moves inc)
              id))
          updates)))

(defn- file-rows [{:keys [rows]} file]
  (filterv #(some #{(str "file:" file)} (:tags %)) (vals @rows)))

(defn- edges-tx! [{:keys [kg]} edges]
  (let [edges (vec edges)]
    (when (seq edges)
      (mem-slot/transact! kg (mapv #(scan-edge/->kg-edge-tx (java.util.Date.) pid %) edges)))
    {:committed (count edges) :requested (count edges)}))

(defn- dedupe-deps [{:keys [rows] :as idx} skip?]
  (cond-> {:find-existing-fn #(get @rows (str %))
           :index-fn         #(index-chunk! idx %)
           :hash-fn          hash-fn
           :gen-id-fn        digest/generate-entry-id
           :scope-fn         (fn [tags _] (vec tags))
           :emit-fn          nil}
    skip? (assoc :find-existing-batch-fn (fn [ids] (keep #(get @rows (str %)) ids))
                 :update-positions-fn    (position-writer idx))))

(defn- scan-ports [{:keys [rows kg] :as idx} file skip?]
  {:scope-resolver-fn (fn [_] {:project-id pid
                               :project-dir (.getParent (java.io.File. ^String file))})
   :lsp-data-fn (fn [_]
                  (let [src (slurp file)]
                    {:var-defs (mapv (fn [n] {:ns (symbol fixture-ns) :name n
                                              :file (str "file://" file)})
                                     (defined src))
                     :call-graph (call-sites file src)}))
   :remap-fn (fn [_ _ _] identity)
   :call-site-usages-fn (constantly [])
   :outline-provider (adapters/->StructuralOutlineProvider common/get-outline)
   :embed-fn (fn [entries project-id]
               (dedupe/batch-add-memory-entries-core* (dedupe-deps idx skip?) entries project-id))
   :edge-writer-fn (fn [edges _] (edges-tx! idx edges))
   :transactor-present-fn (constantly true)
   :snippet-resolver-fn (fn [_ _] {})
   :file-probe (reify ports/IFileProbe
                 (-exists? [_ p] (.exists (java.io.File. (str p))))
                 (-project-has-clj-sources? [_ _] true)
                 (-list-source-files [_ _ _] [])
                 (-list-edn-files [_ _] []))
   :source-path-sync (reify ports/ISourcePathSync
                       (-sync-source-paths! [_ _ _] {}))
   :dependency-entries-fn (constantly {})
   :register-grammars-fn (constantly nil)
   :reconcile-fn (fn [{:keys [scan-start ids aborted? write-ok?]}]
                   (if (and write-ok? (not aborted?))
                     (:retracted (reconcile-edges/sweep-files!
                                  pid ids scan-start (mem-slot/bridges kg)))
                     0))
   :reconcile-file-snippets-fn
   (fn [_ file->keep]
     (let [kept (get file->keep file #{})
           gone (keep (fn [row]
                        (let [qn (some #(when (str/starts-with? % "qn:") (subs % 3)) (:tags row))]
                          (when-not (contains? kept qn) (:id row))))
                      (file-rows idx file))]
       (swap! rows #(apply dissoc % gone))
       {:retracted (count gone) :retracted-ids (vec gone)}))
   :retract-node-edges-fn (fn [_ ids]
                            (reconcile-edges/retract-node-edges! pid ids (mem-slot/bridges kg)))})

(defn- index-ports [idx skip?]
  (cond-> {:outline        common/get-outline
           :prior-rows     (fn [file _] (file-rows idx file))
           :index-entries! #(index-chunk! idx %)
           :add-edges!     #(edges-tx! idx %)
           :content-hash   hash-fn
           :derive-ns      (constantly fixture-ns)}
    skip? (assoc :move-rows! (position-writer idx))))

(defn- reindex!
  "The post-write pass over `file`: the single-file index leg, then the
   scan-files! KG leg. `skip?` turns on the content-hash skip. `legs` :scan
   runs the KG leg alone, so the scan leg's own skip decision is exercised."
  ([idx file skip?] (reindex! idx file skip? :both))
  ([idx file skip? legs]
   (Thread/sleep 5)
   (runtime/with-ports (mem-slot/port-map (:kg idx))
     (let [leg (when (= :both legs)
                 (index-file/index-clojure-file!
                  {:file-path file :project-id pid} (index-ports idx skip?)))
           kg  (scan/scan-files! {:scope pid :files [file]
                                  :ports (scan-ports idx file skip?)
                                  :reconcile-snippets? true})]
       {:index leg :scan kg}))))

(defn- kg-view
  "What the index holds for `file`, timestamps aside: each row's content,
   hash and tags, and each edge's endpoints, relation and coordinate."
  [{:keys [kg] :as idx} file]
  {:rows  (into {} (map (fn [r] [(str (:id r)) (-> (select-keys r [:content :content-hash])
                                                    (assoc :tags (set (:tags r))))]))
                (file-rows idx file))
   :edges (set (mem-slot/q kg '[:find ?from ?to ?rel ?line ?col
                               :where [?e :kg-edge/from ?from] [?e :kg-edge/to ?to]
                                      [?e :kg-edge/relation ?rel]
                                      [(get-else $ ?e :kg-edge/line -1) ?line]
                                      [(get-else $ ?e :kg-edge/col -1) ?col]]))})

(defn- with-fixture [f]
  (let [dir  (.toFile (java.nio.file.Files/createTempDirectory
                       "reindex-skip-" (make-array java.nio.file.attribute.FileAttribute 0)))
        file (str (.getAbsolutePath dir) "/fixture.clj")
        idxs (atom [])]
    (try
      (f file (fn [] (let [i (make-index)] (swap! idxs conj i) i)))
      (finally
        (run! (comp mem-slot/destroy! :kg) @idxs)
        (.delete (java.io.File. file))
        (.delete dir)))))

(defn- after-write
  "Index `before` in full, write `after` to the file and run the post-write
   pass with or without the skip. Answers the view, the counters and the
   wall time of that pass."
  [file new-index before after skip?]
  (let [idx (new-index)]
    (spit file before)
    (reindex! idx file false)
    (reset! (:embeds idx) 0)
    (reset! (:moves idx) 0)
    (spit file after)
    (let [t0  (System/nanoTime)
          out (reindex! idx file skip?)
          ms  (/ (- (System/nanoTime) t0) 1e6)]
      {:view (kg-view idx file) :embeds @(:embeds idx) :moves @(:moves idx)
       :ms ms :out out})))

(defn- full-rescan
  "The KG a full rescan of `src` leaves in an empty index."
  [file new-index src]
  (let [idx (new-index)]
    (spit file src)
    (reindex! idx file false)
    (kg-view idx file)))

;; =============================================================================
;; Isomorphism: skip-reindex KG == full-rescan KG
;; =============================================================================

(deftest skip-reindex-equals-full-rescan
  (with-fixture
    (fn [file new-index]
      (doseq [[label after] [[:header-prepend header-prepend]
                             [:one-form-edit one-form-edit]
                             [:add-remove add-remove]]]
        (testing (name label)
          (let [full (full-rescan file new-index after)
                skip (after-write file new-index base after true)]
            (is (seq (:rows full)) "the full rescan indexed forms")
            (is (seq (:edges full)) "the full rescan projected call edges")
            (is (= (:rows full) (:rows (:view skip))) "same snippet rows")
            (is (= (:edges full) (:edges (:view skip))) "same KG edges")
            (is (:ok? (get-in skip [:out :index])) "the index leg succeeded")
            (is (empty? (get-in skip [:out :scan :errors])) "the KG leg succeeded")))))))

(deftest header-prepend-embeds-nothing
  (with-fixture
    (fn [file new-index]
      (let [skip (after-write file new-index base header-prepend true)
            old  (after-write file new-index base header-prepend false)]
        (testing "every form moved: no embed, one position write per form"
          (is (zero? (:embeds skip)))
          (is (= 31 (:moves skip)))
          (is (= 31 (get-in skip [:out :index :forms-moved]))))
        (testing "without the skip every form is embedded again"
          (is (= 31 (:embeds old)))
          (is (zero? (:moves old))))
        (println (format "header prepend, 30-form file: old pass %.1f ms (%d embeds), skip pass %.1f ms (%d embeds, %d moves)"
                         (:ms old) (:embeds old) (:ms skip) (:embeds skip) (:moves skip)))))))

(deftest one-form-edit-embeds-only-that-form
  (with-fixture
    (fn [file new-index]
      (let [skip (after-write file new-index base one-form-edit true)]
        (is (= 1 (:embeds skip)) "only f10 is embedded")
        (is (= 19 (get-in skip [:out :index :forms-moved])) "f11..f29 moved")
        (is (= 11 (get-in skip [:out :index :forms-skipped])) "ns, f0..f9 unchanged")
        (is (= 31 (get-in skip [:out :index :forms-indexed]))
            "every form still resolves: skipped and moved rows count as indexed")
        (is (= 1 (- (get-in skip [:out :index :forms-attempted])
                    (get-in skip [:out :index :forms-skipped])
                    (get-in skip [:out :index :forms-moved])))
            "one form written")))))

;; =============================================================================
;; Pure delta classification
;; =============================================================================

(defn- scan-leg-after-write
  "Index `before` in full, write `after`, then run the KG leg ALONE with the
   skip on, so the scan leg sees moved and changed rows itself."
  [file new-index before after]
  (let [idx (new-index)]
    (spit file before)
    (reindex! idx file false)
    (reset! (:embeds idx) 0)
    (reset! (:moves idx) 0)
    (spit file after)
    (let [out (reindex! idx file true :scan)]
      {:view (kg-view idx file) :embeds @(:embeds idx) :moves @(:moves idx) :out out})))

(deftest scan-leg-moves-shifted-forms-itself
  (with-fixture
    (fn [file new-index]
      (let [full (full-rescan file new-index header-prepend)
            skip (scan-leg-after-write file new-index base header-prepend)]
        (is (zero? (:embeds skip)) "a shifted form is not embedded")
        (is (= 31 (:moves skip)) "every shifted form gets a position write")
        (is (= (:rows full) (:rows (:view skip))) "rows carry the new lines")
        (is (= (:edges full) (:edges (:view skip))))))))

(deftest scan-leg-writes-a-changed-form-itself
  (with-fixture
    (fn [file new-index]
      (let [full (full-rescan file new-index one-form-edit)
            skip (scan-leg-after-write file new-index base one-form-edit)]
        (is (= 1 (:embeds skip)) "the edited form is embedded")
        (is (= 19 (:moves skip)) "the forms below it are moved")
        (is (= (:rows full) (:rows (:view skip))) "the edited row holds the new content")
        (is (= (:edges full) (:edges (:view skip))))))))

(def ^:private duplicate-qn
  (source (concat (range 5)
                  ["(defn f5\n  \"First f5.\"\n  [x]\n  (f4 x))\n\n"
                   "(defn f5\n  \"Last f5.\"\n  [x]\n  (f4 (inc x)))\n\n"]
                  (range 6 30))))

(deftest a-duplicate-qn-keeps-the-last-definition-and-re-embeds-nothing
  (with-fixture
    (fn [file new-index]
      (let [full (full-rescan file new-index duplicate-qn)
            again (after-write file new-index duplicate-qn duplicate-qn true)
            f5   (fn [view] (some (fn [[_ r]] (when (contains? (:tags r) "qn:bench.fixture/f5") r))
                                  (:rows view)))]
        (is (str/includes? (:content (f5 full)) "Last f5.") "a full rescan keeps the last f5")
        (is (zero? (:embeds again)) "an unchanged file with a duplicate qn embeds nothing")
        (is (= (:rows full) (:rows (:view again))))
        (is (= (:edges full) (:edges (:view again))))))))

(def ^:private docstring-whitespace
  (source (concat (range 7)
                  ["(defn f7\n  \"Doc   7.\"\n  [x]\n  (f6 (inc x)))\n\n"]
                  (range 8 30))))

(deftest a-whitespace-only-docstring-edit-is-written
  (with-fixture
    (fn [file new-index]
      (is (= (hash-fn "Doc 7.") (hash-fn "Doc   7."))
          "the production hash cannot tell the two docstrings apart")
      (let [full (full-rescan file new-index docstring-whitespace)
            f7   (fn [view] (some (fn [[_ r]] (when (contains? (:tags r) "qn:bench.fixture/f7") r))
                                  (:rows view)))]
        (is (str/includes? (:content (f7 full)) "Doc   7."))
        (doseq [[label run] [[:both-legs #(after-write file new-index base docstring-whitespace true)]
                             [:scan-leg  #(scan-leg-after-write file new-index base docstring-whitespace)]]]
          (testing (name label)
            (let [skip (run)]
              (is (= (:content (f7 full)) (:content (f7 (:view skip))))
                  "the stored content matches the file")
              (is (= 1 (:embeds skip)) "only f7 is written"))))))))

(deftest delta-class-separates-position-from-content
  (let [e {:id "a" :content-hash "h1" :tags ["carto" "qn:x/a" "line:10"]}]
    (is (= :absent  (entry/delta-class e nil)))
    (is (= :same    (entry/delta-class e {:content-hash "h1" :tags ["carto" "qn:x/a" "line:10" "scope:global"]})))
    (is (= :moved   (entry/delta-class e {:content-hash "h1" :tags ["carto" "qn:x/a" "line:7"]})))
    (is (= :changed (entry/delta-class e {:content-hash "h2" :tags ["carto" "qn:x/a" "line:10"]})))
    (is (= :changed (entry/delta-class e {:content-hash "h1" :tags ["carto" "qn:x/b" "line:7"]})))
    (is (= :changed (entry/delta-class (dissoc e :content-hash) {:tags (:tags e)}))
        "no hash, no skip")
    (is (= :moved (entry/delta-class {:content-hash "h1" :content "c" :tags ["qn:x/a" "line:3"]}
                                     {:content-hash "keyed:h1" :content "c" :tags ["qn:x/a" "line:9"]}))
        "a store that keeps its own keyed hash is compared on content")
    (is (= :changed (entry/delta-class {:content-hash "h1" :content "Doc   7." :tags ["line:3"]}
                                       {:content-hash "h1" :content "Doc 7." :tags ["line:3"]}))
        "stored content decides over an equal (whitespace-collapsed) hash")
    (is (= :changed (entry/delta-class e {:content-hash "h1" :tags (:tags e)} {:require-content? true}))
        "with require-content? a row without content is never skipped"))
  (testing "a duplicate qn plans its last definition only"
    (is (= [{:qn "x/b" :n 1} {:qn "x/a" :n 2}]
           (index-file/last-wins [{:qn "x/a" :n 0} {:qn "x/b" :n 1} {:qn "x/a" :n 2}]))))
  (testing "a move replaces only the line tag and keeps every other tag of the row"
    (let [e   {:id "a" :project-id "p" :tags ["carto" "qn:x/a" "line:10"]}
          row {:id "a" :tags ["carto" "qn:x/a" "line:7" "scope:global"]}
          up  (entry/position-update e row)]
      (is (= #{"carto" "qn:x/a" "line:10" "scope:global"} (set (:tags up))))
      (is (= :same (entry/delta-class (assoc e :content-hash "h")
                                      (assoc row :content-hash "h" :tags (:tags up))))
          "the moved row covers the entry, so the next pass is a hit"))))

(deftest a-failed-position-write-falls-back-to-a-full-write
  (let [moved [{:id "a" :_qname "x/a"} {:id "b" :_qname "x/b"}]]
    (is (= {:landed [{:id "a" :_qname "x/a"}] :unmoved [{:id "b" :_qname "x/b"}]}
           (dedupe/move-entries! moved (fn [ups] [(:id (first ups)) nil]))))
    (is (= {:landed [] :unmoved moved} (dedupe/move-entries! moved nil))
        "no position port: every moved entry is written in full"))
  (let [plan    [{:qn "x/a" :entry {:id "a"} :action :move}
                 {:qn "x/b" :entry {:id "b"} :action :write}
                 {:qn "x/c" :entry {:id "c"} :action :move}]
        settled (index-file/settle-moves plan ["a" nil])]
    (is (= [:move :write :write] (mapv :action settled)))
    (is (= ["a" "b'" "c'"] (index-file/action-ids settled ["b'" "c'"])))))
