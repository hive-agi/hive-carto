;; The per-file worktree mask reaches edge reads (callers/callees/impact/refs
;; through `kg-queries/scoped-rows`) and semantic-grep, not only the qn/row
;; reads. A form the worktree deleted from a
;; file it changed must not surface as a caller, a callee site or a semantic
;; hit answered from main's copy of that file.
(ns hive-carto.cartography.worktree-file-mask-edges-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.kg-queries :as kgq]
            [hive-carto.cartography.semantic-grep :as sg]
            [hive-carto.cartography.store-breaker :as breaker]
            [hive-carto.cartography.worktree.file-mask :as fm]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.ports :as memory])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

;; ---------------------------------------------------------------------------
;; Domain
;; ---------------------------------------------------------------------------

(def ^:private mask
  {:pid "acme@feat~x" :main-dir "/main" :worktree-dir "/wt" :delta #{"src/a.clj"}})

(deftest an-edge-row-in-a-parent-delta-file-is-hidden
  (let [gone {:qn "a/gone" :file "/main/src/a.clj" :line 5}
        far  {:qn "b/far" :file "/main/src/b.clj" :line 3}
        own  {:qn "a/kept" :file "/wt/src/a.clj" :line 3}
        bare {:qn "ext/var"}]
    (is (= [far own bare] (fm/mask-edge-rows mask [gone far own bare])))
    (is (= [gone far] (fm/mask-edge-rows nil [gone far])) "no worktree, no mask")
    (testing "an unknown delta masks only the files the worktree's rows cover"
      (let [m (assoc mask :delta nil)]
        (is (= [far own] (fm/mask-edge-rows m [gone far own])))
        (is (= [gone far] (fm/mask-edge-rows m [gone far])))))))

(deftest mask-scope-result-keeps-envelopes-and-opaque-rows
  (is (= {:success? false :error :x} (fm/mask-scope-result "acme" {:success? false :error :x})))
  (is (nil? (fm/mask-scope-result "acme" nil)))
  (is (= [{:id 1} :opaque] (fm/mask-scope-result "acme" [{:id 1} :opaque]))
      "a scope that names no worktree answers its rows untouched"))

;; ---------------------------------------------------------------------------
;; A real worktree
;; ---------------------------------------------------------------------------

(defn- git! [dir & args]
  (let [{:keys [exit err]} (apply sh/sh "git" "-C" (str dir)
                                  "-c" "user.name=t" "-c" "user.email=t@t"
                                  "-c" "commit.gpgsign=false" args)]
    (assert (zero? exit) err)))

(defn- worktree-fixture
  "A main checkout declaring `fme-fixture` with src/a.clj (`kept`, and `gone`
   calling `b/far`) and src/b.clj, and a linked worktree on `feat/x` whose
   copy of a.clj drops `gone`."
  []
  (let [root (.toFile (Files/createTempDirectory "carto-fme" (into-array FileAttribute [])))
        main (io/file root "main")
        wt   (io/file root "wt")]
    (io/make-parents (io/file main "src" "a.clj"))
    (spit (io/file main ".hive-project.edn") (pr-str {:project-id "fme-fixture"}))
    (spit (io/file main "src" "a.clj")
          "(ns a (:require [b]))\n\n(defn kept [] 1)\n\n(defn gone [] (b/far))\n")
    (spit (io/file main "src" "b.clj") "(ns b)\n\n(defn far [] 2)\n")
    (git! main "init" "-q" "-b" "main")
    (git! main "add" ".")
    (git! main "commit" "-q" "-m" "init")
    (git! main "worktree" "add" "-q" "-b" "feat/x" (.getPath wt))
    (spit (io/file wt "src" "a.clj") "(ns a (:require [b]))\n\n(defn kept [] 1)\n")
    {:main (.getCanonicalPath main) :wt (.getCanonicalPath wt)}))

(deftest callers-in-the-worktree-do-not-answer-a-deleted-form-from-main
  (fm/clear-delta-cache!)
  (let [{:keys [main wt]} (worktree-fixture)
        ;; the edge read as the parent's index answers it: `a/gone` (deleted
        ;; in the worktree) sits in main's a.clj; `b/far` in a file the
        ;; worktree never touched
        parent-rows [{:qn "a/gone" :file (str main "/src/a.clj") :line 5 :confidence 1.0}
                     {:qn "b/far" :file (str main "/src/b.clj") :line 3 :confidence 1.0}]
        query-fn    (fn [_] parent-rows)
        ;; the scope ID (not the path, which `rows-in-scope` already bounds)
        ;; names the worktree through its parent's root; pin pwd there
        sid         "fme-fixture@feat~x"
        prev        (System/getProperty "user.dir")]
    (try
      (System/setProperty "user.dir" main)
      (testing "scoped-rows drops the row located in a file the worktree owns"
        (is (= [{:qn "b/far" :file (str wt "/src/b.clj") :line 3 :confidence 1.0}]
               (kgq/scoped-rows parent-rows sid))
            "the unchanged file is rebased, the changed one is not answered from main"))
      (testing "the callers answer, read through its query port, agrees"
        (let [{:keys [rows raw]} (kgq/edge-answer :callers query-fn {:qn "b/far" :scope sid})]
          (is (= ["b/far"] (mapv :qn raw)))
          (is (not-any? #(= "a/gone" (:qn %)) rows))))
      (testing "the parent scope still answers main's edges"
        (is (= parent-rows (kgq/scoped-rows parent-rows main))))
      (finally (System/setProperty "user.dir" prev)))))

;; ---------------------------------------------------------------------------
;; semantic-grep through the :memory/store port (never the live store)
;; ---------------------------------------------------------------------------

(defn- fixture-store
  "A :carto store whose similarity search answers `rows`, as an index built
   from main and never told of the worktree's deletion."
  [rows]
  (reify
    memory/IMemoryStore
    (connect! [_ _] true)
    (disconnect! [_] true)
    (connected? [_] true)
    (health-check [_] {:ok true})
    (add-entry! [_ entry] (:id entry))
    (get-entry [_ _id] nil)
    (update-entry! [_ _id _updates] nil)
    (delete-entry! [_ _id] nil)
    (query-entries [_ _opts] [])
    (search-similar [_ _query _opts] rows)
    (supports-semantic-search? [_] true)
    (cleanup-expired! [_] {:count 0 :deleted-ids []})
    (entries-expiring-soon [_ _days _opts] [])
    (find-duplicate [_ _type _hash _opts] nil)
    (store-status [_] {:status :ok})
    (reset-store! [_] nil)))

(defn- snippet [id qn file line]
  {:id id :project-id "fme-fixture" :content (str "(defn " qn ")") :distance 0.1
   :tags ["carto" (str "ns:" (namespace (symbol qn))) "form:defn" "vis:public"
          (str "qn:" qn) (str "file:" file) (str "line:" line)]})

(deftest semantic-grep-in-the-worktree-does-not-rank-a-deleted-form
  (fm/clear-delta-cache!)
  (let [{:keys [main wt]} (worktree-fixture)
        rows [(snippet "p-gone" "a/gone" (str main "/src/a.clj") 5)
              (snippet "p-far" "b/far" (str main "/src/b.clj") 3)]]
    (binding [breaker/*slots* (atom {})]
      (ports/with-ports {:memory/store (fn [_slot] (fixture-store rows))}
        (testing "the worktree scope hides the parent row of a file it changed"
          (is (= ["b/far"] (mapv :qn (sg/semantic-grep {:query "far" :scope wt})))))
        (testing "the parent scope still ranks both"
          (is (= #{"a/gone" "b/far"}
                 (set (map :qn (sg/semantic-grep {:query "far" :scope main}))))))))))
