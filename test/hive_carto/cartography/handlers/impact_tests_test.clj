;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.impact-tests-test
  "`carto impact-tests` against a REALLY INDEXED fixture repo.

   Every test scans a temp repo with carto's own scan components
   (`carto-sandbox/run!` :scan? true): the :depends-on edges are the ones the
   edge writer put in the fixture's in-memory :carto slot, the entries are the
   rows the scan minted (ids from `digest/generate-entry-id`, tags as the
   indexer writes them). The handler reads them through its PRODUCTION seams:
   entries through resolve/query-memory over the :memory/store port, edges
   through slots/query, ns declarations from disk. No :entries-fn/:edges-fn
   stub, no redefinition.

   One test goes through the MCP entry (`tools/handle-codebase-map`) with the
   advertised param spelling."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.impact-tests :as sut]
            [hive-carto.cartography.path-anchor :as anchor]
            [hive-carto.cartography.read-model :as read-model]
            [hive-carto.cartography.staleness :as staleness]
            [hive-carto.cartography.test-support.carto-sandbox :as cs]
            [hive-carto.cartography.tools :as tools]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.ports :as memory]))

(def ^:private pid
  "The scope the sandbox scan writes its edges under."
  "carto-sandbox")

(def ^:private fixture-tree
  "One shared fn, a mid layer that calls it, a defmulti with its defmethod in
   another namespace, and tests: one through the call chain, one that only
   :requires the defmethod namespace (two require hops from the defmulti)."
  {".hive-project.edn" (pr-str {:project-id pid})
   "deps.edn" "{:paths [\"src\"]\n :aliases {:test {:extra-paths [\"test\"]}}}\n"
   "src/acme/core.clj" "(ns acme.core)\n\n(defn helper [] :ok)\n"
   "src/acme/mid.clj"
   "(ns acme.mid\n  (:require [acme.core :as core]))\n\n(defn use-helper [] (core/helper))\n"
   "src/acme/disc.clj" "(ns acme.disc)\n\n(defmulti render :kind)\n"
   "src/acme/impl.clj"
   "(ns acme.impl\n  (:require [acme.disc :as disc]))\n\n(defmethod disc/render :pdf [_] :pdf)\n"
   "src/acme/lonely.clj" "(ns acme.lonely)\n\n(defn alone [] 1)\n"
   "test/acme/mid_test.clj"
   "(ns acme.mid-test\n  (:require [clojure.test :refer [deftest is]]\n            [acme.mid :as mid]))\n\n(deftest works (is (= :ok (mid/use-helper))))\n"
   "test/acme/impl_test.clj"
   "(ns acme.impl-test\n  (:require [clojure.test :refer [deftest is]]\n            [acme.impl]))\n\n(deftest loads (is true))\n"})

(defn- rows-of
  "The entry rows the scan minted, as the :carto store holds them."
  [scan bucket]
  (vec (for [[qn e] (:entries scan)]
         {:id (get-in scan [:ids qn]) :project-id bucket :tags (:tags e)})))

(defn- store-of
  "An IMemoryStore over `rows`: tag-subset match, bucket filter by
   :project-id / :project-ids, as the vector store answers."
  [rows]
  (reify memory/IMemoryStore
    (query-entries [_ {:keys [tags project-id project-ids]}]
      (let [buckets (set (or (seq project-ids) (when project-id [project-id])))]
        (filterv (fn [row]
                   (and (every? (set (:tags row)) tags)
                        (or (empty? buckets) (contains? buckets (:project-id row)))))
                 rows)))))

(defn- answer [resp]
  (json/read-str (:text resp) :key-fn keyword))

(defn- indexed
  "Scan `tree` (plus `extra` roots), then call `(f ctx)` with the index served
   to the handler through the production ports. `rows-fn` maps (scan, root) to
   the store's rows (default: the scan's rows under `pid`). Returns f's value;
   throws on a harness error."
  ([f] (indexed fixture-tree {} nil f))
  ([tree extra rows-fn f]
   (let [out (cs/run!
              (cond-> {:tree tree :scan? true :git :clean}
                (seq extra) (assoc :extra-roots extra))
              (fn [{:keys [root roots scan]}]
                (let [rows ((or rows-fn (fn [s _] (rows-of s pid))) scan root)
                      anch (reify anchor/IPathAnchor
                             (-root [_ p] (when (str/starts-with? (str p) pid) root))
                             (-exists? [_ p] (.isFile (io/file (str p)))))]
                  (read-model/clear!)
                  (try
                    (ports/with-ports (merge (ports/snapshot)
                                             {:memory/store (bound-fn [_] (store-of rows))})
                      (binding [anchor/*anchor* anch]
                        (f {:root root :roots roots :scan scan})))
                    (finally (read-model/clear!))))))]
     (when (= :error (:status out))
       (throw (ex-info "fixture failed" (:error out))))
     (:value out))))

(defn- run-handler [root params]
  (answer (sut/handle-impact-tests (merge {:directory root} params))))

;;; ---------------------------------------------------------------------------

(deftest golden-over-the-real-index
  (indexed
   (fn [{:keys [root]}]
     (let [out (run-handler root {:files ["src/acme/core.clj"]})]
       (is (nil? (:error out)) (pr-str out))
       (is (= ["acme.mid-test"] (:tests out)))
       (is (= ["acme.core/helper" "acme.mid/use-helper" "acme.mid-test/works"]
              (-> out :reasons :acme.mid-test first :path)))
       (is (= "qn-closure" (-> out :reasons :acme.mid-test first :via)))
       (is (= [] (:unresolved-files out)))))))

(deftest a-trailing-slash-directory-still-matches-the-index
  (indexed
   (fn [{:keys [root]}]
     (let [out (run-handler (str root "/") {:files ["src/acme/core.clj"]})]
       (is (= ["acme.mid-test"] (:tests out)) (pr-str out))
       (is (pos? (:closure-size out)))))))

(deftest a-defmulti-change-reaches-a-test-of-the-defmethod-namespace
  (indexed
   (fn [{:keys [root]}]
     (let [out (run-handler root {:files ["src/acme/disc.clj"]})]
       (is (= ["acme.impl-test"] (:tests out)) (pr-str out))
       (is (= "ns-require" (-> out :reasons :acme.impl-test first :via)))
       (is (= "acme.impl" (-> out :reasons :acme.impl-test first :required-ns)))))))

(deftest a-new-test-file-is-selected-and-named-unindexed
  (indexed
   (fn [{:keys [root]}]
     (spit (io/file root "test/acme/brand_new_test.clj")
           "(ns acme.brand-new-test\n  (:require [acme.core]))\n")
     (let [out (run-handler root {:files ["test/acme/brand_new_test.clj"]})]
       (is (= ["acme.brand-new-test"] (:tests out)) (pr-str out))
       (is (= "changed-file" (-> out :reasons :acme.brand-new-test first :via)))
       (is (= ["test/acme/brand_new_test.clj"] (:unindexed-files out)))))))

(deftest a-worktree-scope-reads-the-parent-rows-its-edges-point-at
  ;; The worktree re-indexed nothing; every row and edge is the parent's.
  (indexed
   (fn [{:keys [root]}]
     (let [out (run-handler root {:scope (str pid "@feat~x")
                                  :files ["src/acme/core.clj"]})]
       (is (nil? (:error out)) (pr-str out))
       (is (= ["acme.mid-test"] (:tests out)))))))

(deftest a-duplicate-row-for-a-qn-keeps-every-id-resolvable
  (indexed
   (fn [{:keys [scan]}]
     (let [rows  (rows-of scan pid)
           dup   (assoc (first (filter #(some #{"qn:acme.core/helper"} (:tags %)) rows))
                        :id "re-minted-helper-id")
           edges (for [[from to] [["acme.mid/use-helper" "acme.core/helper"]
                                  ["acme.mid-test/works" "acme.mid/use-helper"]]]
                   [(get-in scan [:ids from]) (get-in scan [:ids to])])
           g     (sut/graph-from {:entries (conj rows dup) :edges edges
                                  :ns-deps {} :ns-files {}})]
       (is (= #{"acme.mid/use-helper"} (get-in g [:dependents "acme.core/helper"])))))))

(deftest an-out-of-root-extra-path-is-never-read
  (indexed
   (assoc fixture-tree "deps.edn" "{:paths [\"src\"]}\n")
   {:outside {:tree {"evil/thing_test.clj"
                     "(ns evil.thing-test\n  (:require [acme.core]))\n"}}}
   nil
   (fn [{:keys [root roots]}]
     (let [rel (str (.relativize (.toPath (io/file root)) (.toPath (io/file (:outside roots)))))]
       (spit (io/file root "deps.edn")
             (pr-str {:paths ["src"] :aliases {:test {:extra-paths ["test" rel]}}}))
       (let [out (run-handler root {:files ["src/acme/core.clj"]})]
         (is (nil? (:error out)) (pr-str out))
         (is (not (some #{"evil.thing-test"} (:tests out)))))))))

(deftest edges-without-entries-fail-loud
  (indexed fixture-tree {} (fn [_ _] [])
           (fn [{:keys [root]}]
             (let [out (run-handler root {:files ["src/acme/core.clj"]})]
               (is (string? (:error out)))
               (is (str/includes? (:error out) "no-indexed-entries"))
               (is (not (contains? out :tests)))))))

(deftest a-stale-index-fails-loud
  (indexed
   (fn [{:keys [root]}]
     (let [probe (reify staleness/StalenessProbe
                   (-report [_ _] {:stale? true :files-changed 7}))
           out   (run-handler root {:files ["src/acme/core.clj"]
                                    :staleness-probe probe})]
       (is (str/includes? (str (:error out)) "STALE"))
       (is (not (contains? out :tests)))))))

(deftest a-git-range-runs-through-the-real-git-runner
  (indexed
   (fn [{:keys [root]}]
     (spit (io/file root "src/acme/core.clj") ";; touched\n" :append true)
     (shell/sh "git" "commit" "-qam" "touch core" :dir root)
     (let [out (run-handler root {:base "HEAD~1" :head "HEAD"})]
       (is (= ["src/acme/core.clj"] (:changed-files out)) (pr-str out))
       (is (= "git-range" (:changed-source out)))
       (is (= ["acme.mid-test"] (:tests out)))))))

(deftest a-bad-ref-is-refused-before-git-runs
  (indexed
   (fn [{:keys [root]}]
     (let [out (run-handler root {:base "--exec=evil"})]
       (is (str/includes? (str (:error out)) "not a revision"))))))

(deftest a-file-outside-the-repo-is-an-error
  (indexed
   (fn [{:keys [root]}]
     (is (str/includes? (str (:error (run-handler root {:files "/etc/hosts"}))) "outside")))))

(deftest the-mcp-entry-with-advertised-param-spelling
  (indexed
   (fn [{:keys [root]}]
     (let [resp (tools/handle-codebase-map {:command   "impact-tests"
                                            :directory root
                                            :files     ["src/acme/core.clj"]
                                            :depth     "5"})
           out  (answer resp)]
       (is (= "impact-tests" (:command out)) (pr-str out))
       (is (= ["acme.mid-test"] (:tests out)))
       (testing "the :paths alias as one string, with a 1-hop cap: the closure
                 stops at acme.mid, and the require rule still selects its test"
         (let [one (answer (tools/handle-codebase-map {:command   "impact-tests"
                                                       :directory root
                                                       :paths     "src/acme/core.clj"
                                                       :depth     1}))]
           (is (= ["acme.mid-test"] (:tests one)) (pr-str one))
           (is (= ["ns-require"] (mapv :via (-> one :reasons :acme.mid-test))))))))))

;;; ---------------------------------------------------------------------------
;;; Soundness (re-review N1-N5): every test that can observe a change is
;;; selected, or the answer says loudly that it cannot tell.
;;; ---------------------------------------------------------------------------

(def ^:private not-stale
  "A staleness probe that reports a fresh index: these tests change the repo
   AFTER the scan on purpose (a rename, a delete), as a branch under review
   does."
  (reify staleness/StalenessProbe (-report [_ _] {:stale? false})))

(defn- without-file-rows
  "rows-fn: the scan's rows minus those of files whose path ends in one of
   `suffixes` (an index synced after the file vanished)."
  [& suffixes]
  (fn [scan _]
    (vec (remove (fn [row] (some (fn [t] (and (str/starts-with? (str t) "file:")
                                              (some #(str/ends-with? (str t) %) suffixes)))
                                 (:tags row)))
                 (rows-of scan pid)))))

(def ^:private chain-tree
  "N1 + N4: a macro used at top level two require hops below the test, and a
   helper namespace in a test file required by the test."
  (assoc fixture-tree
         "src/acme/m.clj"    "(ns acme.m)\n\n(defmacro defx [n v] `(def ~n ~v))\n"
         "src/acme/usem.clj" "(ns acme.usem\n  (:require [acme.m :refer [defx]]))\n\n(defx answer 42)\n"
         "src/acme/svc.clj"  "(ns acme.svc\n  (:require [acme.usem :as usem]))\n\n(defn answer [] usem/answer)\n"
         "src/acme/api.clj"  "(ns acme.api\n  (:require [acme.svc :as svc]))\n\n(defn answer [] (svc/answer))\n"
         "test/acme/support.clj" "(ns acme.support\n  (:require [acme.core]))\n\n(defn fixture [] :fx)\n"
         "test/acme/api_test.clj"
         "(ns acme.api-test\n  (:require [clojure.test :refer [deftest is]]\n            [acme.api :as api]\n            [acme.support]))\n\n(deftest answers (is (= 42 (api/answer))))\n"))

(deftest a-macro-used-at-top-level-reaches-the-test-through-two-requires
  (indexed chain-tree {} nil
           (fn [{:keys [root]}]
             (let [out (run-handler root {:files ["src/acme/m.clj"]})]
               (is (nil? (:error out)) (pr-str out))
               (is (= ["acme.api-test"] (:tests out)))
               (is (= "ns-require" (-> out :reasons :acme.api-test first :via)))
               (is (true? (:complete? out)))))))

(deftest a-helper-in-a-test-file-is-not-a-test
  (indexed chain-tree {} nil
           (fn [{:keys [root]}]
             (let [out (run-handler root {:files ["test/acme/support.clj"]})]
               (is (= ["acme.api-test"] (:tests out)) (pr-str out))
               (is (not (some #{"acme.support"} (:tests out))))))))

(deftest a-deleted-source-selects-the-tests-that-still-require-it
  (indexed fixture-tree {} (without-file-rows "src/acme/core.clj")
           (fn [{:keys [root]}]
             (.delete (io/file root "src/acme/core.clj"))
             (let [out (run-handler root {:files ["src/acme/core.clj"] :staleness-probe not-stale})]
               (is (nil? (:error out)) (pr-str out))
               (is (= ["acme.mid-test"] (:tests out)))
               (is (= ["src/acme/core.clj"] (:vanished-files out)))
               (is (= [] (:unresolved-files out)))))))

(deftest a-rename-selects-the-test-left-requiring-the-old-name
  (indexed (assoc fixture-tree "test/acme/old_test.clj"
                  "(ns acme.old-test\n  (:require [clojure.test :refer [deftest is]]\n            [acme.mid]))\n\n(deftest old (is true))\n")
           ;; the index still holds the pre-rename rows (dropping mid's rows
           ;; would leave no resolvable edge, and the handler rightly fails loud)
           {} nil
           (fn [{:keys [root]}]
             (.renameTo (io/file root "src/acme/mid.clj") (io/file root "src/acme/mid2.clj"))
             (spit (io/file root "src/acme/mid2.clj")
                   "(ns acme.mid2\n  (:require [acme.core :as core]))\n\n(defn use-helper [] (core/helper))\n")
             (let [out (run-handler root {:files ["src/acme/mid.clj" "src/acme/mid2.clj"]
                                          :staleness-probe not-stale})]
               (is (some #{"acme.old-test"} (:tests out)) (pr-str out))
               (is (= ["src/acme/mid.clj"] (:vanished-files out)))))))

(deftest a-git-range-rename-lists-the-old-path-through-the-real-git-runner
  (indexed (assoc fixture-tree "test/acme/old_test.clj"
                  "(ns acme.old-test\n  (:require [clojure.test :refer [deftest is]]\n            [acme.mid]))\n\n(deftest old (is true))\n")
           {} nil
           (fn [{:keys [root]}]
             (shell/sh "git" "mv" "src/acme/mid.clj" "src/acme/mid2.clj" :dir root)
             (spit (io/file root "src/acme/mid2.clj")
                   (str/replace (slurp (io/file root "src/acme/mid2.clj")) "(ns acme.mid\n" "(ns acme.mid2\n"))
             (shell/sh "git" "commit" "-qam" "rename mid" :dir root)
             (let [out (run-handler root {:base "HEAD~1" :head "HEAD" :staleness-probe not-stale})]
               (is (= ["src/acme/mid.clj" "src/acme/mid2.clj"] (sort (:changed-files out))) (pr-str out))
               (is (some #{"acme.old-test"} (:tests out)))))))

(deftest an-unplaceable-change-answers-run-all
  (indexed
   (fn [{:keys [root]}]
     (io/make-parents (io/file root "resources/acme/rules.edn"))
     (spit (io/file root "resources/acme/rules.edn") "{:a 1}\n")
     (doseq [files [["resources/acme/rules.edn"] ["scripts/gone.clj"]]]
       (let [out (run-handler root {:files files})]
         (is (nil? (:error out)) (pr-str out))
         (is (= files (:unresolved-files out)))
         (is (false? (:complete? out)))
         (is (true? (:run-all? out)))
         (is (= ["unresolved-files"] (:incomplete out))))))))

(deftest a-degraded-index-with-no-call-edges-fails-loud
  (indexed
   (fn [{:keys [root]}]
     (let [probe (reify staleness/IndexHealthProbe
                   (-index-health [_ _] {:degraded? true :call-edges 0}))
           out   (run-handler root {:files ["src/acme/core.clj"] :index-probe probe})]
       (is (str/includes? (str (:error out)) "degraded-no-edges") (pr-str out))
       (is (not (contains? out :tests)))))))

;;; ---------------------------------------------------------------------------
;;; Round 3 (F1-F5): the reviewer's repros, through the real scan.
;;; ---------------------------------------------------------------------------

(def ^:private r3-tree
  "Loads the call graph does not see: a whole-clause #? require (.cljc), a
   requiring-resolve target, a use-fixtures fixture resolved by
   requiring-resolve, a gen-class class imported with no :require, and an
   in-ns file."
  (assoc fixture-tree
         "src/acme/mac.clj"   "(ns acme.mac)\n\n(defmacro defx [n v] `(def ~n ~v))\n"
         "src/acme/usem.cljc" "(ns acme.usem\n  #?(:clj (:require [acme.mac :refer [defx]])\n     :cljs (:require-macros [acme.mac :refer [defx]])))\n\n(defx answer 42)\n"
         "test/acme/usem_test.cljc" "(ns acme.usem-test\n  (:require [clojure.test :refer [deftest is]] [acme.usem]))\n\n(deftest a (is true))\n"
         "src/acme/rcdep.clj" "(ns acme.rcdep)\n\n(def k 1)\n"
         "src/acme/rcuse.cljc" "(ns acme.rcuse\n  #?(:clj (:require [acme.rcdep]) :cljs (:require [acme.rcdep])))\n\n(def v 2)\n"
         "test/acme/rc_test.cljc" "(ns acme.rc-test\n  (:require [clojure.test :refer [deftest is]] [acme.rcuse]))\n\n(deftest a (is true))\n"
         "src/acme/rmac.clj"  "(ns acme.rmac)\n\n(defmacro m [] 1)\n"
         "src/acme/userm.clj" "(ns acme.userm\n  (:require-macros [acme.rmac]))\n\n(def v 1)\n"
         "test/acme/userm_test.clj" "(ns acme.userm-test\n  (:require [clojure.test :refer [deftest is]] [acme.userm]))\n\n(deftest a (is true))\n"
         "src/acme/dyn.clj"   "(ns acme.dyn)\n\n(defn d [] :dyn)\n"
         "src/acme/disp.clj"  "(ns acme.disp)\n\n(defn run [] ((requiring-resolve 'acme.dyn/d)))\n"
         "test/acme/dyn_test.clj" "(ns acme.dyn-test\n  (:require [clojure.test :refer [deftest is]] [acme.disp :as disp]))\n\n(deftest a (is (= :dyn (disp/run))))\n"
         "test/acme/fx.clj"   "(ns acme.fx)\n\n(defn f [t] (t))\n"
         "test/acme/fx_test.clj" "(ns acme.fx-test\n  (:require [clojure.test :refer [deftest is use-fixtures]]))\n\n(use-fixtures :once (requiring-resolve 'acme.fx/f))\n\n(deftest a (is true))\n"
         "src/acme/main.clj"  "(ns acme.main\n  (:gen-class :name acme.Main))\n\n(defn -main [& _] nil)\n"
         "test/acme/main_test.clj" "(ns acme.main-test\n  (:require [clojure.test :refer [deftest is]])\n  (:import [acme Main]))\n\n(deftest a (is (class? Main)))\n"
         "src/acme/loader.clj" "(in-ns 'acme.loader)\n\n(defn loaded [] 1)\n"))

(defn- selects
  "Change `file` in `tree` and answer the handler's report."
  [tree file]
  (indexed tree {} nil (fn [{:keys [root]}] (run-handler root {:files [file]}))))

(deftest f1-a-whole-clause-reader-conditional-and-require-macros-are-requires
  (doseq [[file t] [["src/acme/mac.clj" "acme.usem-test"] ["src/acme/rcdep.clj" "acme.rc-test"]
                    ["src/acme/rmac.clj" "acme.userm-test"]]]
    (let [out (selects r3-tree file)]
      (is (nil? (:error out)) (pr-str out))
      (is (some #{t} (:tests out)) (str file " " (pr-str (select-keys out [:tests :complete?])))))))

(deftest f2-requiring-resolve-and-a-fixture-resolved-by-it-are-requires
  (doseq [[file t] [["src/acme/dyn.clj" "acme.dyn-test"] ["test/acme/fx.clj" "acme.fx-test"]]]
    (let [out (selects r3-tree file)]
      (is (some #{t} (:tests out)) (str file " " (pr-str (select-keys out [:tests :complete?])))))))

(deftest f2-a-non-literal-load-makes-an-unrequired-change-run-all
  (let [tree (assoc r3-tree
                    "src/acme/plug.clj" "(ns acme.plug)\n\n(defn go [sym] ((requiring-resolve sym)))\n"
                    "src/acme/orphan.clj" "(ns acme.orphan)\n\n(defn o [] 1)\n")
        out  (selects tree "src/acme/orphan.clj")]
    (is (true? (:run-all? out)) (pr-str out))
    (is (false? (:complete? out)))
    (is (some #{"dynamic-load"} (:incomplete out)))
    (is (= ["acme.plug"] (:dynamic-loaders out)))
    (testing "a required change is still bounded by its closure"
      (let [out (selects tree "src/acme/core.clj")]
        (is (true? (:complete? out)) (pr-str (select-keys out [:incomplete :dynamic-loaders])))))))

(deftest f3-an-imported-gen-class-is-a-require
  (let [out (selects r3-tree "src/acme/main.clj")]
    (is (some #{"acme.main-test"} (:tests out)) (pr-str (select-keys out [:tests :complete?])))))

(deftest f4-a-global-file-answers-run-all
  (indexed r3-tree {} nil
           (fn [{:keys [root]}]
             (doseq [[f body] [["src/data_readers.clj" "{acme/t acme.core/helper}\n"]
                               ["src/data_readers.cljc" "{acme/t acme.core/helper}\n"]
                               ["dev/user.clj" "(ns user)\n"]
                               ["test/user.clj" "(ns user)\n"]
                               ["resources/tpl/sample.clj" "(ns tpl.sample)\n"]]]
               (io/make-parents (io/file root f))
               (spit (io/file root f) body)
               (let [out (run-handler root {:files [f] :staleness-probe not-stale})]
                 (is (true? (:run-all? out)) (str f " " (pr-str out)))
                 (is (false? (:complete? out)))
                 (is (some #{"global-file"} (:incomplete out)) f)
                 (is (= [f] (:global-files out)) f))))))

(deftest f5-in-ns-is-unquoted-and-a-deleted-test-is-vanished
  (let [out (selects r3-tree "src/acme/loader.clj")]
    (is (= ["acme.loader"] (:changed-nses out)) (pr-str out)))
  (indexed r3-tree {} (without-file-rows "test/acme/mid_test.clj")
           (fn [{:keys [root]}]
             (.delete (io/file root "test/acme/mid_test.clj"))
             (let [out (run-handler root {:files ["test/acme/mid_test.clj"] :staleness-probe not-stale})]
               (is (= ["test/acme/mid_test.clj"] (:vanished-files out)) (pr-str out))
               (is (= [] (:tests out)))))))
