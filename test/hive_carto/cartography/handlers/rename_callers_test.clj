(ns hive-carto.cartography.handlers.rename-callers-test
  "CARTO-RENAME-CALLERS: rename-symbol renamed `hive-k8s.query/compile` and
   reported ok? true while six cross-file callers kept the old name. The old
   name shadowed clojure.core/compile, so the stale callers did not throw;
   they silently resolved to the core var.

   These cases separate the two candidate causes and pin the answer shape:

     - with a FRESH source read, a core-colliding name does not defeat caller
       discovery: the alias caller is found and healed;
     - when caller evidence is unavailable, the rename does not report ok;
     - a rename whose old or new short name is a clojure.core var says so."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.handlers.composites :as composites]
            [hive-carto.cartography.handlers.rename-verdict :as rv]))

(defn- fixture-project!
  "A two-namespace project on disk: fx.a defines `compile` (shadowing
   clojure.core/compile), fx.b calls it through an alias."
  []
  (let [d (str (java.nio.file.Files/createTempDirectory
                "rename-callers" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (.mkdirs (io/file d "src" "fx"))
    (spit (io/file d "deps.edn") "{:paths [\"src\"]}")
    (spit (io/file d "src" "fx" "a.clj") "(ns fx.a)\n\n(defn compile [x] x)\n")
    (spit (io/file d "src" "fx" "b.clj")
          "(ns fx.b (:require [fx.a :as a]))\n\n(defn use-it [y] (a/compile y))\n")
    d))

(def ^:private live-callers #'composites/live-callers)
(def ^:private heal! #'composites/heal-incomplete-rename!)
(def ^:private rename-outcome rv/rename-outcome)

(deftest a-core-colliding-name-does-not-defeat-source-caller-discovery
  (testing "fresh source: the alias caller of fx.a/compile is found and healed"
    (let [d       (fixture-project!)
          b       (str d "/src/fx/b.clj")
          callers (live-callers "fx.a/compile" d)]
      (is (contains? (:files callers) b)
          "clj-kondo finds the caller even though `compile` names a core var")
      (is (contains? (:qns callers) "fx.b/use-it"))
      (let [heal (heal! (:files callers) "fx.a/compile" "compile-matchers")]
        (is (empty? (:still-incomplete heal)))
        (is (some #{b} (:healed heal)) "the caller is healed, not left stale")
        (is (re-find #"a/compile-matchers" (slurp b)))))))

(deftest missing-caller-evidence-is-not-ok
  (testing "live-callers nil: the rename is unverified and says so"
    (let [out (rename-outcome {:applied? true :callers nil
                               :heal {:healed [] :still-incomplete []}
                               :scope "acme" :qn "acme.q/compile"
                               :new-name "compile-matchers"})]
      (is (false? (:ok? out)))
      (is (= :unavailable (:caller-evidence out)))
      (is (= :kg-only (:caller-discovery out)))
      (is (string? (:error out)))))
  (testing "the caller can accept an unverified rename explicitly"
    (let [out (rename-outcome {:applied? true :callers nil
                               :heal {:healed [] :still-incomplete []}
                               :scope "acme" :qn "acme.q/f" :new-name "g"
                               :allow-unverified? true})]
      (is (true? (:ok? out)))
      (is (= :unavailable (:caller-evidence out)))
      (is (nil? (:error out)))))
  (testing "source evidence and a clean heal are ok"
    (let [out (rename-outcome {:applied? true :callers {:files #{} :qns #{}}
                               :heal {:healed [] :still-incomplete []}
                               :scope "acme" :qn "acme.q/f" :new-name "g"})]
      (is (true? (:ok? out)))
      (is (= :source (:caller-discovery out)))
      (is (nil? (:caller-evidence out)))))
  (testing "a surviving reference is listed and not ok"
    (let [out (rename-outcome {:applied? true :callers {:files #{"/x.clj"} :qns #{}}
                               :heal {:healed [] :still-incomplete ["/x.clj"]}
                               :scope "acme" :qn "acme.q/f" :new-name "g"})]
      (is (false? (:ok? out)))
      (is (= ["/x.clj"] (:still-incomplete out))))))

(deftest a-clojure-core-collision-is-warned
  (is (re-find #"compile" (rv/core-collision "acme.q/compile" "compile-matchers")))
  (is (re-find #"run!" (rv/core-collision "acme.q/go" "run!")))
  (is (nil? (rv/core-collision "acme.q/f" "g")))
  (testing "the rename answer carries the warning"
    (let [out (rename-outcome {:applied? true :callers {:files #{} :qns #{}}
                               :heal {:healed [] :still-incomplete []}
                               :scope "acme" :qn "acme.q/compile"
                               :new-name "compile-matchers"})]
      (is (re-find #"clojure.core" (:warning out))))))
