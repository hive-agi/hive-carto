(ns hive-carto.artisan.carto.recipes.prune-requires-test
  "Regression tests for prune-requires safety: only genuinely-unused aliased/
   refer requires are pruned. Bare requires (possible side-effect loads) and
   fully-qualified usages are never pruned."
  (:require [clojure.test :refer [deftest is]]
            [hive-carto.artisan.carto.recipes.prune-requires :as pr]
            [hive-carto.artisan.carto.kernel.patch :as patch]))

(def ^:private fixture
  "(ns demo
  (:require [clojure.string :as str]
            [clojure.set]
            [my.unused :as un]
            [my.sideeffect]
            [clojure.walk]))

(defn f [] (str/join \",\" (clojure.set/union #{1} #{2})) (clojure.walk/postwalk identity nil))")

(defn- pruned-nses [content]
  (let [tmp (java.io.File/createTempFile "prune-test" ".clj")]
    (.deleteOnExit tmp)
    (spit tmp content)
    (->> (patch/flatten-patch (pr/prune-requires {:file (.getPath tmp) :scope "test"}))
         (keep #(when (= :patch/remove-require (:adt/variant %)) (str (:ns %))))
         set)))

(deftest prunes-only-genuinely-unused-aliased
  (is (= #{"my.unused"} (pruned-nses fixture))
      "only the unused aliased require is pruned"))

(deftest keeps-bare-requires
  (is (not (contains? (pruned-nses fixture) "my.sideeffect"))
      "bare require (possible side-effect load) is never pruned"))

(deftest keeps-fully-qualified-usage
  (let [flagged (pruned-nses fixture)]
    (is (not (contains? flagged "clojure.set")) "ns used fully-qualified (clojure.set/union) is kept")
    (is (not (contains? flagged "clojure.walk")) "ns used fully-qualified (clojure.walk/postwalk) is kept")))

;; =============================================================================
;; :import pruning — an earlier bug report
;;
;; prune-requires reported "Nothing to prune" while clj-kondo flagged an unused
;; :import, because imports were never examined at all.
;; =============================================================================

(def ^:private import-fixture
  "(ns demo
  (:import [java.time LocalDate Instant Duration]
           [java.util UUID]
           java.io.File)
  (:require [clojure.string :as str]))

(defn now [] (Instant/now))
(defn d [] (Duration.))
(defn hint [^java.io.File f] f)
(defn s [x] (str/trim x))")

(defn- pruned-imports [content]
  (let [tmp (java.io.File/createTempFile "prune-import-test" ".clj")]
    (.deleteOnExit tmp)
    (spit tmp content)
    (->> (patch/flatten-patch (pr/prune-requires {:file (.getPath tmp) :scope "test"}))
         (keep #(when (= :patch/remove-import (:adt/variant %)) (str (:class %))))
         set)))

(deftest prunes-only-unreferenced-imports
  (is (= #{"java.time.LocalDate" "java.util.UUID"} (pruned-imports import-fixture))
      "LocalDate and UUID are named nowhere but the ns form"))

(deftest keeps-an-import-used-as-a-static-call
  (is (not (contains? (pruned-imports import-fixture) "java.time.Instant"))
      "Instant/now is a qualified symbol whose namespace part is the class"))

(deftest keeps-an-import-used-as-a-constructor
  (is (not (contains? (pruned-imports import-fixture) "java.time.Duration"))
      "(Duration.) tokenizes as `Duration.` — the trailing dot must be stripped"))

(deftest keeps-an-import-used-only-in-a-type-hint
  (is (not (contains? (pruned-imports import-fixture) "java.io.File"))
      "^java.io.File is metadata; removing it would not compile"))

(deftest an-import-is-not-self-justifying
  (is (= #{"java.util.UUID"}
         (pruned-imports "(ns demo (:import [java.util UUID]))\n(defn f [] 1)"))
      "the ns form names every import — scanning it would mark them all used"))

(def ^:private grouped-list-import-fixture
  "(ns demo
  (:import (java.time LocalDate Instant)
           (java.util UUID)))

(defn now [] (Instant/now))
(defn today [] (LocalDate/now))")

(deftest grouped-list-import-keeps-its-live-classes
  (is (= #{"java.util.UUID"}
         (pruned-imports grouped-list-import-fixture))
      "a parenthesised group expands to FQ class names: LocalDate and Instant
       are referenced and kept, only the unreferenced UUID is pruned"))

(deftest import-classes-reads-every-written-shape
  (is (= ["java.io.File" "java.time.Instant" "java.time.LocalDate" "java.util.UUID"]
         (pr/import-classes
          (str "(ns demo (:import [java.time LocalDate Instant]\n"
               "                  (java.util UUID)\n"
               "                  java.io.File))")))
      "grouped vector, grouped list and bare qualified class all expand")
  (is (= [] (pr/import-classes "(ns demo (:import [java.time]))"))
      "a package with no class yields nothing")
  (is (= [] (pr/import-classes "(ns demo (:require [clojure.string :as str]))"))
      "an ns form with no :import yields nothing")
  (is (= [] (pr/import-classes nil))
      "a nil source yields nothing"))

(deftest requires-and-imports-prune-in-one-patch
  (let [tmp (java.io.File/createTempFile "prune-both-test" ".clj")]
    (.deleteOnExit tmp)
    (spit tmp "(ns demo (:import [java.util UUID]) (:require [my.unused :as un]))\n(defn f [] 1)")
    (let [s (patch/patch-summary (pr/prune-requires {:file (.getPath tmp) :scope "test"}))]
      (is (= 1 (:requires-removed s)))
      (is (= 1 (:imports-removed s)))
      (is (= 2 (:ops s))))))

;; =============================================================================
;; :refer scanning excludes the ns form too
;;
;; Found while adding import pruning: collect-used-bare-symbols read the WHOLE
;; file, so `:refer [foo]` put foo in the token set and made every refer-only
;; require self-justifying. None was ever pruned.
;; =============================================================================

(deftest prunes-a-refer-only-require-nothing-uses
  (is (= #{"my.unused"}
         (pruned-nses (str "(ns demo (:require [my.unused :refer [gone]]\n"
                           "                   [my.used :refer [kept]]))\n"
                           "(defn f [] (kept 1))")))
      "a :refer symbol named only by the ns form does not justify the require"))

(deftest keeps-a-refer-the-body-actually-calls
  (is (not (contains?
            (pruned-nses (str "(ns demo (:require [my.used :refer [kept]]))\n"
                              "(defn f [] (kept 1))"))
            "my.used"))))
