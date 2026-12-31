;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.impact-tests-r4-test
  "Round 4 of `carto impact-tests` (review 20261217174451-23306072): each
   reviewer repro, through the real sandbox scan and the production handler
   (`handle-impact-tests` over the :memory/store port and the :carto slot),
   as in `impact-tests-test`, whose harness this reuses. Before the fix,
   every change here answered a selection missing a test with :complete?
   true."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.impact-tests :as sut]
            [hive-carto.cartography.handlers.impact-tests-test :as it]
            [hive-carto.cartography.staleness :as staleness]))

(def ^:private indexed @#'it/indexed)
(def ^:private run-handler @#'it/run-handler)
(def ^:private fixture-tree @#'it/fixture-tree)

(def ^:private not-stale
  "A fresh-index probe: some tests edit the repo after the scan."
  (reify staleness/StalenessProbe (-report [_ _] {:stale? false})))

(def ^:private r4-tree
  "One shape per false-negative class, beside the base fixture."
  (assoc fixture-tree
         ;; 1. a load fn used as a VALUE
         "src/acme/side.clj"  "(ns acme.side)\n\n(def v 1)\n"
         "src/acme/boot.clj"  "(ns acme.boot)\n\n(run! require '[acme.side])\n"
         "test/acme/boot_test.clj" "(ns acme.boot-test\n  (:require [clojure.test :refer [deftest is]] [acme.boot]))\n\n(deftest a (is true))\n"
         ;; 2. load-file with a literal path
         "dev/acme/script.clj" "(ns acme.script)\n\n(def s 1)\n"
         "test/acme/lf_test.clj" "(ns acme.lf-test\n  (:require [clojure.test :refer [deftest is]]))\n\n(load-file \"dev/acme/script.clj\")\n\n(deftest a (is true))\n"
         ;; 3. a whole-FILE reader conditional around the ns form
         "test/acme/rcns_test.cljc" "#?(:clj (ns acme.rcns-test (:require [clojure.test :refer [deftest is]] [acme.mid]))\n   :cljs (ns acme.rcns-test (:require [cljs.test :refer [deftest is]] [acme.mid])))\n\n(deftest a (is true))\n"
         ;; 4. a custom ns macro
         "test/acme/mac_test.clj" "(acme.testkit/defsuite acme.mac-test\n  (:require [acme.mid]))\n\n(deftest a (is true))\n"
         ;; 5. a gate that reads source as DATA
         "test/acme/gate_test.clj" "(ns acme.gate-test\n  (:require [clojure.java.io :as io] [clojure.test :refer [deftest is]]))\n\n(deftest every-file-parses\n  (is (seq (filter #(.isFile %) (file-seq (io/file \"src\"))))))\n"
         ;; 6. a NON-orphan plugin loaded by name over a data list
         "src/acme/plug.clj"  "(ns acme.plug)\n\n(defn run-plugin [] :ran)\n"
         "src/acme/registry.clj" "(ns acme.registry)\n\n(def plugins [\"acme.plug\"])\n\n(defn run-all [] (mapv #((requiring-resolve (symbol % \"run-plugin\"))) plugins))\n"
         "test/acme/registry_test.clj" "(ns acme.registry-test\n  (:require [clojure.test :refer [deftest is]] [acme.registry :as r]))\n\n(deftest a (is (= [:ran] (r/run-all))))\n"
         "test/acme/plug_test.clj" "(ns acme.plug-test\n  (:require [clojure.test :refer [deftest is]] [acme.plug :as p]))\n\n(deftest a (is (= :ran (p/run-plugin))))\n"))

(defn- select-on
  "Change `file` in `tree` and answer the handler's report."
  ([file] (select-on r4-tree file))
  ([tree file]
   (indexed tree {} nil (fn [{:keys [root]}] (run-handler root {:files [file] :staleness-probe not-stale})))))

(defn- brief [out] (select-keys out [:tests :complete? :incomplete :dynamic-loaders :undeclared-files :error]))

(deftest r4-1-a-load-fn-used-as-a-value-is-a-require
  (let [out (select-on "src/acme/side.clj")]
    (is (nil? (:error out)) (pr-str out))
    (is (some #{"acme.boot-test"} (:tests out)) (pr-str (brief out)))
    (is (= "ns-require" (-> out :reasons :acme.boot-test first :via)))))

(deftest r4-2-a-literal-load-file-is-a-require
  (let [tree (assoc r4-tree "deps.edn" "{:paths [\"src\"]\n :aliases {:test {:extra-paths [\"test\"]} :dev {:extra-paths [\"dev\"]}}}\n")
        out  (select-on tree "dev/acme/script.clj")]
    (is (some #{"acme.lf-test"} (:tests out)) (pr-str (brief out)))
    (is (= "acme.script" (-> out :reasons :acme.lf-test first :required-ns)))))

(deftest r4-3-a-whole-file-reader-conditional-ns-is-read
  (let [out (select-on "src/acme/mid.clj")]
    (is (some #{"acme.rcns-test"} (:tests out)) (pr-str (brief out)))))

(deftest r4-4-a-custom-ns-macro-fails-closed
  (testing "its clauses are read, so its requires select it"
    (let [out (select-on "src/acme/mid.clj")]
      (is (some #{"acme.mac-test"} (:tests out)) (pr-str (brief out)))))
  (testing "a file with no readable declaration is undeclared: run-all, never dropped"
    (indexed r4-tree {} nil
             (fn [{:keys [root]}]
               (spit (io/file root "src/acme/gen.clj") "(defns acme.gen)\n\n(def g 1)\n")
               (let [out (run-handler root {:files ["src/acme/gen.clj"] :staleness-probe not-stale})]
                 (is (true? (:run-all? out)) (pr-str (brief out)))
                 (is (some #{"undeclared-file"} (:incomplete out)))
                 (is (= ["src/acme/gen.clj"] (:undeclared-files out)))
                 (is (not (some #{"user"} (:changed-nses out)))))))))

(deftest r4-5-a-gate-that-reads-src-as-data-is-selected
  (let [out (select-on "src/acme/lonely.clj")]
    (is (some #{"acme.gate-test"} (:tests out)) (pr-str (brief out)))
    (is (= "data-read" (-> out :reasons :acme.gate-test first :via)))
    (is (= "src" (-> out :reasons :acme.gate-test first :read-path)))))

(deftest r4-6-a-non-orphan-plugin-reaches-the-tests-of-its-loader
  (let [out (select-on "src/acme/plug.clj")]
    (is (some #{"acme.plug-test"} (:tests out)) (pr-str (brief out)))
    (is (some #{"acme.registry-test"} (:tests out)) (pr-str (brief out)))
    (is (some #{"acme.registry"} (:dynamic-loaders out)))
    (testing "required statically, so the selection stays bounded"
      (is (true? (:complete? out)) (pr-str (brief out))))))

(deftest r4-8-a-test-namespace-under-any-alias-path-is-read
  ;; Reviewer M4: test-roots kept only test/ (or :test/:dev :extra-paths). An
  ;; alias that names its tree under :paths is not an index root either, so a
  ;; test ns there was read by nothing and never selected.
  (let [tree (assoc fixture-tree
                    "deps.edn" "{:paths [\"src\"]\n :aliases {:test {:extra-paths [\"test\"]} :it {:paths [\"src\" \"it\"]}}}\n"
                    "it/acme/core_it_test.clj" "(ns acme.core-it-test\n  (:require [clojure.test :refer [deftest is]] [acme.core]))\n\n(deftest a (is true))\n")
        out  (select-on tree "src/acme/core.clj")]
    (is (some #{"acme.core-it-test"} (:tests out)) (pr-str (brief out)))))

(deftest r4-7-the-repo-scan-is-cached-by-mtime-and-size
  (indexed
   (fn [{:keys [root]}]
     (let [scan #(#'sut/scan-repo root {})
           one  (scan)
           f    (str (io/file root "src/acme/core.clj"))
           f    (some #(when (= (str (io/file %)) f) %) (keys one))]
       (testing "an unchanged file is served from the cache: the same facts object"
         (is (identical? (get one f) (get (scan) f))))
       (testing "a touched file is read again"
         (spit (io/file f) "(ns acme.core (:require [acme.lonely]))\n(defn helper [] :ok)\n")
         (.setLastModified (io/file f) (+ 5000 (.lastModified (io/file f))))
         (is (= #{"acme.lonely"} (:requires (get (scan) f)))))))))
