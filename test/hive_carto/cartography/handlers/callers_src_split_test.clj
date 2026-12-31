;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.callers-src-split-test
  "[CARTO-AGENT-TRUST] An agent asked for the callers under src/ must read the
   answer, not grep it: rows filter by :paths, counts are call sites split by
   top directory with the distinct caller-fn count named apart, and a zero
   answer never claims coverage it could not verify."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.read.edge-helpers :as eh]
            [hive-carto.cartography.handlers.answer-rows :as ar]
            [hive-carto.cartography.handlers.kg-queries :as kq]
            [hive-carto.cartography.handlers.queries :as queries]
            [hive-carto.cartography.op-schemas :as op-schemas]
            [hive-carto.runtime.ports :as ports]))

(def ^:private rows
  [{:qn "a.core/f" :file "/r/src/a/core.clj" :line 3}
   {:qn "a.core/f" :file "/r/src/a/core.clj" :line 9}
   {:qn "a.util/g" :file "/r/src/a/util.clj" :line 1}
   {:qn "a.core-test/t" :file "/r/test/a/core_test.clj" :line 5}
   {:qn "a.late/h" :file "/r/src/a/late.clj" :line 2 :source-type "quoted-symbol"}])

;; ---------------------------------------------------------------------------
;; (b) one row per call site
;; ---------------------------------------------------------------------------

(defn- edge [from line conf]
  (cond-> {:kg-edge/from from :kg-edge/to "t" :kg-edge/relation :depends-on
           :kg-edge/confidence conf}
    line (assoc :kg-edge/file "/r/src/a.clj" :kg-edge/line line :kg-edge/col 1)))

(deftest two-calls-from-one-fn-are-two-call-sites
  (let [out (eh/dedup-edges [(edge "a" 3 0.85) (edge "a" 3 0.95) (edge "a" 7 0.9)
                             (edge "a" nil 0.99) (edge "b" nil 0.5)])]
    (testing "desired: one row per located site, best confidence kept"
      (is (= [["a" 3 0.95] ["a" 7 0.9] ["b" nil 0.5]]
             (mapv (juxt :kg-edge/from :kg-edge/line :kg-edge/confidence) out))))
    (testing "undesired: a coordinate-less aggregate counted beside its located sites"
      (is (= 2 (count (filter #(= "a" (:kg-edge/from %)) out)))))))

(deftest unlocated-duplicates-still-collapse
  (is (= 2 (count (eh/dedup-edges [(edge "a" nil 0.95) (edge "a" nil 0.85) (edge "b" nil 0.9)])))))

(deftest counts-name-call-sites-and-caller-fns-apart
  (let [c (ar/site-counts #(ar/top-dir "/r" (:file %)) rows)]
    (is (= {:call-sites 4 :caller-fns 3
            :by-root {"src" {:call-sites 3 :caller-fns 2}
                      "test" {:call-sites 1 :caller-fns 1}}}
           c))))

(deftest summary-states-sites-then-distinct-fns
  (let [s (:summary (kq/checked-rows :callers rows {:answer-root "/r"}))]
    (is (str/starts-with? s "4 call sites in 3 ns (src 3, test 1); 3 distinct caller fns"))
    (is (str/includes? s "late-bound"))))

;; ---------------------------------------------------------------------------
;; (a) paths filter + src/test split
;; ---------------------------------------------------------------------------

(deftest paths-resolve-against-the-scope-root
  (is (= ["/r/src" "/abs/x"] (ar/resolve-paths "/r/" ["src" "/abs/x" " " "./test/../src"])))
  (testing "undesired: a relative path with no root guessed against the cwd"
    (is (= [] (ar/resolve-paths nil ["src"])))))

(deftest paths-filter-keeps-src-and-counts-the-rest
  (let [{kept :rows :keys [paths-dropped paths-display]} (kq/paths-filter ["src"] "/r" :file rows)]
    (is (= #{"a.core/f" "a.util/g" "a.late/h"} (set (map :qn kept))))
    (is (= {:outside-paths 1} paths-dropped))
    (is (= ["src"] paths-display))
    (testing "undesired: a sibling dir sharing a string prefix"
      (is (empty? (:rows (kq/paths-filter ["src"] "/r" :file [{:qn "x/y" :file "/r/src2/x.clj"}])))))))

(deftest paths-filter-with-no-paths-is-identity
  (is (= {:rows rows} (kq/paths-filter nil "/r" :file rows)))
  (is (= {:rows rows} (kq/paths-filter [] "/r" :file rows))))

(deftest relative-paths-without-a-root-are-refused
  (is (re-find #"no known root" (:error (kq/paths-filter ["src"] nil :file rows)))))

(deftest a-paths-answer-says-what-it-covers
  (let [{kept :rows :keys [paths-dropped paths-display]} (kq/paths-filter ["src"] "/r" :file rows)
        a (kq/checked-rows :callers kept {:answer-root "/r" :paths-dropped paths-dropped
                                          :paths-display paths-display})]
    (is (= 3 (get-in a [:counts :call-sites])))
    (is (= {"src" {:call-sites 3 :caller-fns 2}} (get-in a [:counts :by-root])))
    (is (str/includes? (:summary a) "under src"))
    (is (str/includes? (:summary a) "outside-paths 1"))))

(deftest a-project-id-scope-still-splits-src-and-test
  (testing "desired: the split reads the project root, not the rows' common prefix"
    (let [a (kq/checked-rows :callers (take 3 rows) {:scope "proj" :answer-root "/r"})]
      (is (= ["src"] (keys (get-in a [:counts :by-root]))))
      (is (str/includes? (:summary a) "(src 3)")))))

(deftest top-dir-files-relative-rows-under-their-top-dir
  (is (= "src" (ar/top-dir "/r" "src/a.clj")))
  (is (= "src" (ar/top-dir "/r/" "/r/src/a.clj")))
  (is (nil? (ar/top-dir "/r" "/elsewhere/a.clj"))))

(deftest the-paths-param-is-advertised
  (op-schemas/install!)
  (doseq [cmd ["carto_callers" "carto_callees" "impact" "carto_refs"]]
    (is (contains? (op-schemas/command-input-properties cmd) :paths) cmd))
  (is (str/includes? (get op-schemas/shared-param-docs :paths) "carto_callers")))

;; ---------------------------------------------------------------------------
;; (c) a zero answer never claims coverage it could not verify
;; ---------------------------------------------------------------------------

(deftest zero-answer-verdicts
  (testing "desired: blind with no forms at all says so"
    (is (= {:indexed? false :reason :no-indexed-forms}
           (kq/zero-answer-verdict [] {:indexed? false} false (constantly false)))))
  (testing "desired: an outside-index reason is kept"
    (is (= :scope-outside-index
           (:reason (kq/zero-answer-verdict [] {:indexed? false :reason :scope-outside-index}
                                            false (constantly false))))))
  (testing "desired: an unprobeable index is undetermined, not complete"
    (is (= {:reason :undetermined} (kq/zero-answer-verdict [] nil false (constantly nil)))))
  (testing "desired: a target with no entry is not a resolved 0"
    (is (= :target-not-indexed
           (:reason (kq/zero-answer-verdict [] {:indexed? true} true (constantly true))))))
  (testing "undesired: a verdict on an answer with rows"
    (is (nil? (kq/zero-answer-verdict rows nil true (constantly false))))))

(deftest unverified-zeros-drop-the-coverage-claim
  (doseq [v [{:indexed? false :reason :no-indexed-forms}
             {:reason :undetermined}
             {:indexed? true :reason :target-not-indexed}]]
    (let [s (ar/answer-summary {:rows []} "call sites" v)]
      (is (str/includes? s "not proof of absence") (pr-str v))
      (is (not (str/includes? s "aliases resolved")) (pr-str v))))
  (is (str/includes? (ar/answer-summary {:rows []} "call sites" {:indexed? false :reason :no-indexed-forms})
                     "no indexed forms")))

(defn- body [res] (json/read-str (:text res) :key-fn keyword))

(deftest callers-on-a-symlinked-empty-scope-answer-blind
  (let [attrs (make-array java.nio.file.attribute.FileAttribute 0)
        real  (.toFile (java.nio.file.Files/createTempDirectory "cte-real" attrs))
        link  (java.io.File. (.toFile (java.nio.file.Files/createTempDirectory "cte-link" attrs)) "l")
        _     (java.nio.file.Files/createSymbolicLink (.toPath link) (.toPath real) attrs)]
    (ports/with-ports {:kg/slot-query (fn [_slot _q _inputs] [])}
      (let [b (body (kq/handle-carto-callers {:qn "a.b/f" :scope (.getPath link)}))]
        (testing "desired: the scope is answered under its canonical spelling"
          (is (= (.getCanonicalPath real) (:scope b))))
        (testing "desired: the empty answer says it is blind"
          (is (= 0 (:count b)))
          (is (false? (get-in b [:index :indexed?])))
          (is (str/includes? (:summary b) "BLIND")))
        (testing "undesired: a completeness claim on a scope with nothing indexed"
          (is (not (str/includes? (:summary b) "aliases resolved"))))))
    (ports/with-ports {}
      (let [b (body (kq/handle-carto-callers {:qn "a.b/f" :scope (.getPath link)}))]
        (testing "desired: no store to probe is UNVERIFIED, never complete"
          (is (str/includes? (:summary b) "not proof of absence"))
          (is (not (str/includes? (:summary b) "aliases resolved"))))))))

(deftest impact-with-unresolvable-relative-paths-is-refused
  (is (re-find #"no known root"
               (:error (body (queries/handle-impact {:qn "a/b" :scope "no-such-project-xyz"
                                                     :paths ["src"]}))))))
