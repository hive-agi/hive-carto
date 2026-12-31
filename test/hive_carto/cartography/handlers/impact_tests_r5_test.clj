;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.impact-tests-r5-test
  "Round 5 of `carto impact-tests` (review 20261217213228-0364c506): each
   reviewer repro, through the real sandbox scan and the production handler
   (`handle-impact-tests` over the :memory/store port and the :carto slot),
   on the `impact-tests-test` harness. Before the fix every change here
   answered a selection missing a test with :complete? true. The fix is
   FAIL-CLOSED: a load the reader cannot map makes its file a dynamic loader
   (over-selection), never a silently short list."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.impact-tests-test :as it]
            [hive-carto.cartography.staleness :as staleness]))

(def ^:private indexed @#'it/indexed)
(def ^:private run-handler @#'it/run-handler)
(def ^:private fixture-tree @#'it/fixture-tree)

(def ^:private not-stale
  (reify staleness/StalenessProbe (-report [_ _] {:stale? false})))

(defn- test-ns-src [n & reqs]
  (str "(ns " n "\n  (:require [clojure.test :refer [deftest is]]" (apply str (map #(str " [" % "]") reqs)) "))\n\n(deftest a (is true))\n"))

(def ^:private side-tree
  "acme.side, required statically by acme.other (so it is never an orphan)."
  (assoc fixture-tree
         "src/acme/side.clj"  "(ns acme.side)\n\n(def v 1)\n"
         "src/acme/other.clj" "(ns acme.other (:require [acme.side]))\n"))

(defn- select-on
  "Change `file` in `tree`; the handler's report."
  [tree file]
  (indexed tree {} nil (fn [{:keys [root]}] (run-handler root {:files [file] :staleness-probe not-stale}))))

(defn- brief [out] (select-keys out [:tests :complete? :incomplete :dynamic-loaders :error]))

;;; A. load spellings the literal reader does not follow ----------------------

(def a-tree
  (assoc side-tree
         "src/acme/boot_a.clj" "(ns acme.boot-a (:require [clojure.core :as c]))\n\n(c/require 'acme.side)\n"
         "src/acme/boot_b.clj" "(ns acme.boot-b)\n\n(#'require 'acme.side)\n"
         "src/acme/macros.clj" "(ns acme.macros)\n\n(defmacro load-side [] `(do (require 'acme.side) :ok))\n"
         "src/acme/boot_c.clj" "(ns acme.boot-c (:require [acme.macros :refer [load-side]]))\n\n(load-side)\n"
         "src/acme/boot_d.clj" "(ns acme.boot-d)\n\n(defn go [r] (load-reader r))\n"
         "src/acme/boot_e.clj" "(ns acme.boot-e)\n\n(defn go [] (clojure.main/load-script \"src/acme/side.clj\"))\n"
         "src/acme/boot_f.clj" "(ns acme.boot-f (:import [clojure.java.api Clojure]))\n\n(defn go [] (.invoke (Clojure/var \"clojure.core\" \"require\") (Clojure/read \"acme.side\")))\n"
         "test/acme/boot_a_test.clj" (test-ns-src "acme.boot-a-test" "acme.boot-a")
         "test/acme/boot_b_test.clj" (test-ns-src "acme.boot-b-test" "acme.boot-b")
         "test/acme/boot_c_test.clj" (test-ns-src "acme.boot-c-test" "acme.boot-c")
         "test/acme/boot_d_test.clj" (test-ns-src "acme.boot-d-test" "acme.boot-d")
         "test/acme/boot_e_test.clj" (test-ns-src "acme.boot-e-test" "acme.boot-e")
         "test/acme/boot_f_test.clj" (test-ns-src "acme.boot-f-test" "acme.boot-f")))

(deftest r5-a-a-load-the-reader-cannot-map-fails-closed
  (let [out (select-on a-tree "src/acme/side.clj")]
    (is (nil? (:error out)) (pr-str out))
    (doseq [[v t] [["(a) aliased clojure.core" "acme.boot-a-test"]
                   ["(b) var in head position" "acme.boot-b-test"]
                   ["(c) syntax-quote macro" "acme.boot-c-test"]
                   ["(d) load-reader" "acme.boot-d-test"]
                   ["(e) clojure.main/load-script" "acme.boot-e-test"]
                   ["(f) clojure.java.api.Clojure/var" "acme.boot-f-test"]]]
      (testing v (is (some #{t} (:tests out)) (pr-str (brief out)))))))

;;; B. undeclared scripts are nodes of the require graph ----------------------

(def b-tree
  (assoc side-tree
         "deps.edn" "{:paths [\"src\"]\n :aliases {:test {:extra-paths [\"test\"]} :dev {:extra-paths [\"dev\"]}}}\n"
         "dev/run.clj"  "(require 'acme.side)\n"
         "dev/run2.clj" "(doseq [n [\"acme.side\"]] (require (symbol n)))\n"
         "test/fixtures/run.bb" "(require 'acme.side)\n"
         "test/acme/lfs_test.clj" "(ns acme.lfs-test (:require [clojure.test :refer [deftest is]]))\n\n(load-file \"dev/run.clj\")\n\n(deftest a (is true))\n"
         "test/acme/lfd_test.clj" "(ns acme.lfd-test (:require [clojure.test :refer [deftest is]]))\n\n(load-file \"dev/run2.clj\")\n\n(deftest a (is true))\n"
         "test/acme/lfb_test.clj" "(ns acme.lfb-test (:require [clojure.test :refer [deftest is]]))\n\n(load-file \"test/fixtures/run.bb\")\n\n(deftest a (is true))\n"))

(deftest r5-b-an-undeclared-script-keeps-its-requires
  (let [out (select-on b-tree "src/acme/side.clj")]
    (is (nil? (:error out)) (pr-str out))
    (testing "1. a load-filed script with no ns form that requires the change"
      (is (some #{"acme.lfs-test"} (:tests out)) (pr-str (brief out))))
    (testing "2. a load-filed dynamic loader with no ns form"
      (is (some #{"dev/run2.clj"} (:dynamic-loaders out)))
      (is (some #{"acme.lfd-test"} (:tests out)) (pr-str (brief out))))
    (testing "3. a load-filed .bb fixture"
      (is (some #{"acme.lfb-test"} (:tests out)) (pr-str (brief out))))))

;;; C. two ns forms in one file -----------------------------------------------

(def c-tree
  (assoc side-tree
         "test/acme/multi_test.clj"
         "(ns acme.multi-helper)\n\n(def h 1)\n\n(ns acme.multi-test\n  (:require [clojure.test :refer [deftest is]] [acme.side]))\n\n(deftest a (is true))\n"))

(deftest r5-c-every-ns-of-a-file-is-declared
  (testing "a change the SECOND ns requires selects it"
    (let [out (select-on c-tree "src/acme/side.clj")]
      (is (some #{"acme.multi-test"} (:tests out)) (pr-str (brief out)))))
  (testing "a change to the file selects the test ns in it"
    (let [out (select-on c-tree "test/acme/multi_test.clj")]
      (is (some #{"acme.multi-test"} (:tests out)) (pr-str (brief out))))))

;;; D. gates that enumerate code with no path literal -------------------------

(def d-tree
  (assoc fixture-tree
         "test/acme/gate1_test.clj" "(ns acme.gate1-test (:require [clojure.java.io :as io] [clojure.test :refer [deftest is]]))\n\n(deftest a (is (seq (file-seq (io/file (str \"sr\" \"c\"))))))\n"
         "test/acme/gate2_test.clj" "(ns acme.gate2-test (:require [clojure.test :refer [deftest is]]))\n\n(deftest a (is (seq (file-seq (java.io.File. (System/getProperty \"user.dir\"))))))\n"
         "test/acme/gate3_test.clj" "(ns acme.gate3-test (:require [clojure.string :as str] [clojure.test :refer [deftest is]]))\n\n(deftest a (is (seq (filter #(str/starts-with? (str %) \"acme\") (all-ns)))))\n"
         "src/acme/srcwalk.clj" "(ns acme.srcwalk (:require [clojure.java.io :as io]))\n\n(def src-root \"src\")\n\n(defn files [] (file-seq (io/file src-root)))\n"
         "test/acme/gate4_test.clj" (test-ns-src "acme.gate4-test" "acme.srcwalk")))

(deftest r5-d-a-gate-with-no-path-literal-reads-every-root
  (let [out (select-on d-tree "src/acme/core.clj")]
    (is (nil? (:error out)) (pr-str out))
    (doseq [[v t] [["computed io/file root" "acme.gate1-test"]
                   ["user.dir root" "acme.gate2-test"]
                   ["all-ns" "acme.gate3-test"]
                   ["root literal held by a src helper" "acme.gate4-test"]]]
      (testing v (is (some #{t} (:tests out)) (pr-str (brief out)))))))

;;; E. one handler-level test per rule the mutations left uncovered -----------

(def e-tree
  (assoc side-tree
         "src/acme/hl.clj" "(ns acme.hl)\n\n(defn go [] ((clojure.lang.RT/var \"acme.side\" \"v\")))\n"
         "src/acme/ev.clj" "(ns acme.ev)\n\n(defn go [s] (eval (read-string s)))\n"
         "test/acme/hl_test.clj" (test-ns-src "acme.hl-test" "acme.hl")
         "test/acme/ev_test.clj" (test-ns-src "acme.ev-test" "acme.ev")
         "test/acme/mac2_test.clj" "(acme.testkit/defsuite acme.mac2-test\n  (:require [clojure.test :refer [deftest is]]))\n\n(deftest a (is true))\n"
         "test/acme/dot_test.clj" "(ns acme.dot-test (:require [clojure.java.io :as io] [clojure.test :refer [deftest is]]))\n\n(deftest a (is (seq (file-seq (io/file \"./src/acme/\")))))\n"))

(deftest r5-e-every-fail-closed-rule-is-observable
  (let [out (select-on e-tree "src/acme/side.clj")]
    (is (nil? (:error out)) (pr-str out))
    (testing "Ma: a host loader (RT/var) is a dynamic loader"
      (is (some #{"acme.hl-test"} (:tests out)) (pr-str (brief out))))
    (testing "Mb: eval is a dynamic loader"
      (is (some #{"acme.ev-test"} (:tests out)) (pr-str (brief out))))
    (testing "Me: a custom ns macro declaration is a dynamic loader"
      (is (some #{"acme.mac2-test"} (:tests out)) (pr-str (brief out)))))
  (testing "Md: a ./-prefixed path literal is a data read"
    (let [out (select-on e-tree "src/acme/core.clj")]
      (is (some #{"acme.dot-test"} (:tests out)) (pr-str (brief out)))
      (is (= "src/acme" (-> out :reasons :acme.dot-test first :read-path)) (pr-str (:reasons out))))))

(deftest r5-e-mc-a-test-no-reader-can-place-makes-the-answer-incomplete
  (let [tree (assoc fixture-tree "test/acme/nodecl_test.clj"
                    "(require '[clojure.test :refer [deftest is]])\n\n(deftest a (is true))\n")
        out  (select-on tree "src/acme/core.clj")]
    (is (false? (:complete? out)) (pr-str (brief out)))
    (is (true? (:run-all? out)))
    (is (some #{"undeclared-test"} (:incomplete out)))))
