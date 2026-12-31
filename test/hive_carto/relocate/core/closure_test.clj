;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.core.closure-test
  "Manifest assembly — the pure pipeline from PlanInput to RelocationManifest.

   THE HEADLINE is the closure invariant: every swept file lands in exactly one
   of {relocation, unclaimed, unrooted, ignored-referenced}. Total, so nothing
   is silently dropped; disjoint, so nothing is double-counted. A file that no
   rename claims must SURFACE, because the whole point of the closure check is
   to catch the dev/*_scratch.clj class of file a namespace-graph sweep misses.

   The fixture is a synthetic two-repo tree under a self-cleaning temp dir. It
   never touches a real repo, and `build-manifest` performs no IO — the tree
   exists so the paths under test are real absolute paths with real extensions."
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest testing is use-fixtures]]
            [malli.core :as m]
            [hive-carto.cartography.test-support.carto-sandbox :as carto-sandbox]
            [hive-carto.relocate.core.closure :as closure]
            [hive-carto.relocate.core.schema :as schema]
            [hive-carto.relocate.core.sigma :as sigma]))

;; ============================================================================
;; Synthetic two-repo fixture
;; ============================================================================

(def ^:private ^:dynamic *source-root* nil)
(def ^:private ^:dynamic *target-root* nil)

(def ^:private source-tree
  "Relative path -> file body. Covers a claimed .clj, a claimed .cljc (so the
   extension can never be a literal \".clj\"), a namespace-less .edn payload, a
   binary-ish opaque file, a namespace no rename claims, and the ignored-root
   scratch file that the closure check exists to surface."
  {"src/acme/old/core.clj"    "(ns acme.old.core (:require [acme.old.util :as u]))"
   "src/acme/old/util.cljc"   "(ns acme.old.util)"
   "src/acme/old/data.edn"    "{:a 1}"
   "src/acme/keep/other.clj"  "(ns acme.keep.other)"
   "resources/logo.png"       "not-really-a-png"
   "dev/acme/old/scratch.clj" "(ns acme.old.scratch)"})

(defn- setup-repos [f]
  (let [result
        (carto-sandbox/run!
         {:tree source-tree
          :extra-roots {:target {:tree {}}}}
         (fn [{:keys [root roots]}]
           (binding [*source-root* root
                     *target-root* (:target roots)]
             (f))))]
    (when (= :error (:status result))
      (throw (ex-info "relocation sandbox fixture failed" (:error result))))))

(use-fixtures :each setup-repos)

;; ---------------------------------------------------------------------------

(defn- sweep
  "Every regular file under `root`, absolute and sorted — the source-root sweep
   with NO ignore predicate applied (G7)."
  [root]
  (->> (file-seq (io/file root))
       (filter #(.isFile ^java.io.File %))
       (map #(.getAbsolutePath ^java.io.File %))
       sort vec))

(defn- ns-of
  "The namespace declared in `path`, or nil for a file carrying no ns form."
  [path]
  (when-let [[_ n] (re-find #"\(ns\s+([A-Za-z][^\s()]*)" (slurp path))]
    n))

(defn- plan-input
  [{:keys [sigma ns-deps ignored target-roots target-clean?]
    :or   {ns-deps {} ignored [] target-roots ["src"] target-clean? true}}]
  (let [files (sweep *source-root*)]
    {:plan/intent {:intent/mode   :copy
                   :intent/source {:repo/id :relocate-src
                                   :repo/root *source-root*
                                   :repo/source-roots ["src" "dev" "resources"]}
                   :intent/target {:repo/id :relocate-tgt
                                   :repo/root *target-root*
                                   :repo/source-roots target-roots}
                   :intent/sigma  sigma}
     :plan/all-files          files
     :plan/ns-files           (mapv (fn [p] [(ns-of p) p]) files)
     :plan/ns-deps            ns-deps
     :plan/ignored-referenced (vec ignored)
     :plan/target-clean?      target-clean?}))

(def ^:private default-sigma (sigma/prefix-sigma {"acme.old" "acme.new"}))

(defn- default-plan []
  (plan-input {:sigma   default-sigma
               :ns-deps {"acme.old.core" ["acme.old.util"] "acme.old.util" []}
               :ignored [(str *source-root* "/dev/acme/old/scratch.clj")]}))

(defn- buckets
  [manifest]
  {:relocated (set (map :rel/from (:manifest/relocations manifest)))
   :unclaimed (set (:manifest/unclaimed manifest))
   :unrooted  (set (:manifest/unrooted manifest))
   :ignored   (set (:manifest/ignored-referenced manifest))})

(defn- all-buckets
  "Union of every bucket — the set the closure invariant must equal."
  [manifest]
  (apply set/union (vals (buckets manifest))))

;; ============================================================================
;; THE CLOSURE INVARIANT
;; ============================================================================

(deftest closure-invariant-partition-is-total-and-disjoint
  (let [pin      (default-plan)
        swept    (set (:plan/all-files pin))
        manifest (closure/build-manifest pin)
        {:keys [relocated unclaimed unrooted ignored]} (buckets manifest)
        covered  (all-buckets manifest)]

    (testing "the fixture actually swept every file we wrote"
      (is (= (count source-tree) (count swept))))

    (testing "TOTAL — every swept file appears in some bucket; nothing vanishes"
      (is (= swept covered)
          (str "files dropped on the floor: "
               (pr-str (set/difference swept covered)))))

    (testing "DISJOINT — no file is counted twice"
      (doseq [[a b] (for [[ka va] (buckets manifest)
                          [kb vb] (buckets manifest)
                          :when (neg? (compare (name ka) (name kb)))]
                      [[ka va] [kb vb]])]
        (is (empty? (set/intersection (second a) (second b)))
            (str (first a) " and " (first b) " overlap"))))

    (testing "no bucket invents a file that was never swept"
      (is (empty? (set/difference covered swept))))

    (testing "the unclaimed file a rename does NOT reach is surfaced, not dropped"
      (is (contains? unclaimed (str *source-root* "/src/acme/keep/other.clj"))))

    (testing "the ignored-root scratch file is surfaced in its own bucket and is
              never silently relocated"
      (let [scratch (str *source-root* "/dev/acme/old/scratch.clj")]
        (is (contains? ignored scratch))
        (is (not (contains? relocated scratch)))
        (is (not (contains? unclaimed scratch)))))))

(deftest closure-invariant-holds-when-nothing-is-claimed
  (testing "a sigma matching no namespace leaves every file unclaimed"
    (let [pin      (plan-input {:sigma (sigma/prefix-sigma {"zzz.nomatch" "qqq"})})
          swept    (set (:plan/all-files pin))
          manifest (closure/build-manifest pin)
          {:keys [relocated unclaimed ignored]} (buckets manifest)]
      (is (empty? relocated))
      (is (empty? ignored))
      (is (= swept unclaimed))
      (is (= swept (all-buckets manifest))))))

(deftest closure-invariant-holds-when-everything-is-ignored
  (testing "with every file ignored, relocations and unclaimed are both empty and
            the partition still covers the sweep"
    (let [files    (sweep *source-root*)
          pin      (plan-input {:sigma default-sigma :ignored files})
          manifest (closure/build-manifest pin)
          {:keys [relocated unclaimed ignored]} (buckets manifest)]
      (is (empty? relocated))
      (is (empty? unclaimed))
      (is (= (set files) ignored))
      (is (= (set files) (all-buckets manifest))))))

;; ============================================================================
;; Target-root regression — the move_forms.clj:140 bug class
;; ============================================================================

(deftest relocations-land-in-the-TARGET-repo-never-the-source
  (let [manifest (closure/build-manifest (default-plan))
        rels     (:manifest/relocations manifest)]

    (testing "the fixture produced relocations to assert on"
      (is (= 2 (count rels))))

    (testing "every target path is under the TARGET root"
      (is (every? #(str/starts-with? (:rel/to %) (str *target-root* "/")) rels)))

    (testing "NO target path is under the source root"
      (is (not-any? #(str/starts-with? (:rel/to %) (str *source-root* "/")) rels)))

    (testing "every source path is under the SOURCE root"
      (is (every? #(str/starts-with? (:rel/from %) (str *source-root* "/")) rels)))

    (testing "the target file does not already exist — planning writes nothing"
      (is (not-any? #(.exists (io/file (:rel/to %))) rels)))))

(deftest relocations-land-under-a-target-SOURCE-root
  (testing "a target path outside every declared source root would not be on the
            target repo's classpath"
    (let [manifest (closure/build-manifest (default-plan))
          roots    (:repo/source-roots (:intent/target (:plan/intent (default-plan))))]
      (doseq [{:keys [:rel/to]} (:manifest/relocations manifest)]
        (let [under? (boolean (some #(str/starts-with? to (str *target-root* "/" % "/")) roots))]
          (is (true? under?)
              (str to " is under no target source root " (pr-str roots))))))))

(deftest a-relocation-off-the-target-declared-source-roots-is-refused
  (testing "when the target repo's declared source-roots do not include the
            ns-derived root a relocation lands under, the target path would sit
            off the target classpath: surface it in :off-target-layout and refuse"
    (let [pin      (plan-input {:sigma default-sigma :target-roots ["src/main/clojure"]})
          manifest (closure/build-manifest pin)
          v        (first (:manifest/violations manifest))]
      (is (seq (:manifest/off-target-layout manifest)))
      (is (every? #(str/starts-with? % (str *target-root* "/"))
                  (:manifest/off-target-layout manifest)))
      (is (= (set (map :rel/to (:manifest/relocations manifest)))
             (set (:manifest/off-target-layout manifest)))
          "no relocation lands under src/main/clojure, so every one is off-layout")
      (is (= [:rule/on-target-layout] (mapv :rule/id (:manifest/violations manifest))))
      (is (= (:manifest/off-target-layout manifest) (:violation/subjects v))
          "the violation names every target path that would land off the classpath")
      (is (true? (:manifest/refuse? manifest)))
      (is (schema/valid? :relocate/manifest manifest)))))

(deftest a-matching-target-layout-produces-no-off-layout-relocations
  (testing "source and target share the src layout, so no relocation is off-layout"
    (let [manifest (closure/build-manifest (default-plan))]
      (is (empty? (:manifest/off-target-layout manifest)))
      (is (= [] (:manifest/violations manifest))
          "no gate fired, so there is nothing to report")
      (is (false? (:manifest/refuse? manifest))))))

(deftest a-create-target-skips-the-off-layout-guard
  (testing "a target with no declared source-roots adopts the source layout, so the
            off-layout guard never fires even though the source root differs"
    (let [pin      (plan-input {:sigma default-sigma :target-roots nil})
          manifest (closure/build-manifest pin)]
      (is (= :create (:manifest/bootstrap manifest)))
      (is (empty? (:manifest/off-target-layout manifest)))
      (is (false? (:manifest/refuse? manifest))))))

(deftest multi-segment-source-root-is-preserved-whole
  (testing "a file under a multi-segment source root (dev/experiments) carries the
            WHOLE root prefix onto the target — the first-segment heuristic would
            truncate it to dev/ and re-home the namespace off the classpath"
    (let [plan {:plan/intent {:intent/mode :copy
                              :intent/source {:repo/id :s :repo/root "/repo"
                                              :repo/source-roots ["src" "dev/experiments"]}
                              :intent/target {:repo/id :t :repo/root "/tgt"
                                              :repo/source-roots ["src" "dev/experiments"]}
                              :intent/sigma (sigma/prefix-sigma {"acme.old" "acme.new"})}
                :plan/all-files ["/repo/dev/experiments/acme/old/lab.clj"]
                :plan/ns-files  [["acme.old.lab" "/repo/dev/experiments/acme/old/lab.clj"]]
                :plan/ns-deps   {}
                :plan/ignored-referenced []
                :plan/target-clean? true}
          r   (first (:manifest/relocations (closure/build-manifest plan)))]
      (is (= "/tgt/dev/experiments/acme/new/lab.clj" (:rel/to r)))
      (is (not (str/includes? (:rel/to r) "/tgt/dev/acme"))))))

(deftest nested-source-roots-anchor-by-namespace-not-length
  (testing "overlapping roots (src + src/foo): a file's root is the one its NAMESPACE
            sits under, not the longest path-prefix — else foo.bar at src/foo/bar.clj
            doubles to src/foo/foo2/bar.clj, off the target classpath"
    (let [plan {:plan/intent {:intent/mode :copy
                              :intent/source {:repo/id :s :repo/root "/repo"
                                              :repo/source-roots ["src" "src/foo"]}
                              :intent/target {:repo/id :t :repo/root "/tgt"
                                              :repo/source-roots ["src" "src/foo"]}
                              :intent/sigma (sigma/prefix-sigma {"foo" "foo2"})}
                :plan/all-files ["/repo/src/foo/bar.clj"]
                :plan/ns-files  [["foo.bar" "/repo/src/foo/bar.clj"]]
                :plan/ns-deps   {}
                :plan/ignored-referenced []
                :plan/target-clean? true}
          m   (closure/build-manifest plan)
          r   (first (:manifest/relocations m))]
      (is (= "/tgt/src/foo2/bar.clj" (:rel/to r)))
      (is (not (str/includes? (:rel/to r) "/foo/foo2/")))
      (is (false? (:manifest/refuse? m))))))

(deftest a-file-path-inconsistent-with-its-ns-is-refused
  (testing "a claimed file whose path does not match its namespace has no derivable
            source-root, so it is surfaced in :unrooted and the plan refuses rather
            than inventing a target path"
    (let [plan {:plan/intent {:intent/mode :copy
                              :intent/source {:repo/id :s :repo/root "/repo"
                                              :repo/source-roots ["src"]}
                              :intent/target {:repo/id :t :repo/root "/tgt"
                                              :repo/source-roots ["src"]}
                              :intent/sigma (sigma/prefix-sigma {"foo" "foo2"})}
                :plan/all-files ["/repo/src/wrong/place.clj"]
                :plan/ns-files  [["foo.bar" "/repo/src/wrong/place.clj"]]
                :plan/ns-deps   {}
                :plan/ignored-referenced []
                :plan/target-clean? true}
          m   (closure/build-manifest plan)
          v   (first (:manifest/violations m))]
      (is (= ["/repo/src/wrong/place.clj"] (:manifest/unrooted m)))
      (is (empty? (:manifest/relocations m)))
      (is (= [:rule/all-rooted] (mapv :rule/id (:manifest/violations m))))
      (is (= ["/repo/src/wrong/place.clj"] (:violation/subjects v))
          "the violation names the file that cannot be re-homed")
      (is (true? (:manifest/refuse? m))))))

(deftest source-file-outside-the-declared-root-is-refused-not-guessed
  (testing "a claimed file that is not under :repo/root has no source-root
            segment to carry onto the target, so no target path can be derived
            without inventing one: it is surfaced in :manifest/unrooted and the
            plan refuses, rather than landing off the target repo's classpath"
    (let [stray    "/elsewhere/src/acme/old/core.clj"
          pin      (-> (default-plan)
                       (assoc :plan/all-files [stray]
                              :plan/ns-files  [["acme.old.core" stray]]
                              :plan/ns-deps   {}
                              :plan/ignored-referenced []))
          manifest (closure/build-manifest pin)]
      (is (= [stray] (:manifest/unrooted manifest))
          "the unrooted file must be surfaced, not silently dropped")
      (is (empty? (:manifest/relocations manifest))
          "no relocation may be emitted for a file with no derivable target")
      (is (= [:rule/all-rooted] (mapv :rule/id (:manifest/violations manifest)))
          "the plan is refused by the rooted-ness gate, named as such")
      (is (= [stray] (:violation/subjects (first (:manifest/violations manifest)))))
      (is (true? (:manifest/refuse? manifest))
          "an unrooted claimed file must refuse the plan")
      (is (empty? (:manifest/unclaimed manifest))
          "an unrooted file is accounted for, so it must not also be unclaimed")
      (is (schema/valid? :relocate/manifest manifest)))))

(deftest planning-performs-no-writes
  (testing "build-manifest leaves the target repo completely empty"
    (closure/build-manifest (default-plan))
    (is (empty? (sweep *target-root*)))))

;; ============================================================================
;; Extension derivation — never a literal ".clj"
;; ============================================================================

(deftest extension-is-derived-from-the-SOURCE-file
  (let [manifest (closure/build-manifest (default-plan))
        by-ns    (into {} (map (juxt :rel/from-ns identity)) (:manifest/relocations manifest))]

    (testing "a .clj source keeps .clj"
      (let [r (by-ns "acme.old.core")]
        (is (= :clj (:rel/kind r)))
        (is (str/ends-with? (:rel/to r) "/acme/new/core.clj"))))

    (testing "a .cljc source keeps .cljc — the extension is never assumed"
      (let [r (by-ns "acme.old.util")]
        (is (= :cljc (:rel/kind r)))
        (is (str/ends-with? (:rel/to r) "/acme/new/util.cljc"))
        (is (not (str/ends-with? (:rel/to r) ".clj")))))))

(deftest kind-of-classifies-every-dialect
  (testing "known Clojure dialects and edn"
    (is (= :clj   (closure/kind-of "/a/b.clj")))
    (is (= :cljc  (closure/kind-of "/a/b.cljc")))
    (is (= :cljs  (closure/kind-of "/a/b.cljs")))
    (is (= :cljel (closure/kind-of "/a/b.cljel")))
    (is (= :edn   (closure/kind-of "/a/b.edn"))))
  (testing "anything else is :opaque — the classifier never assumes .clj"
    (is (= :opaque (closure/kind-of "/a/b.md")))
    (is (= :opaque (closure/kind-of "/a/b.png")))
    (is (= :opaque (closure/kind-of "/a/README")))
    (is (= :opaque (closure/kind-of "/a.b/README")))))

(deftest ns->target-file-preserves-the-source-extension
  (testing "the munged namespace path carries the SOURCE extension"
    (is (= "/t/src/x/y.edn"
           (closure/ns->target-file "/s/src" "/t/src" {:rel/from "/s/src/a/b.edn" :rel/to-ns "x.y"})))
    (is (= "/t/src/x/y.cljc"
           (closure/ns->target-file "/s/src" "/t/src" {:rel/from "/s/src/a/b.cljc" :rel/to-ns "x.y"})))
    (is (= "/t/src/hive_relocate/core/sigma.clj"
           (closure/ns->target-file "/s/src" "/t/src"
                                    {:rel/from "/s/src/a/b.clj"
                                     :rel/to-ns "hive-relocate.core.sigma"}))
        "dashes become underscores and dots become slashes")))

;; ============================================================================
;; Waves, cycles and refusal
;; ============================================================================

(deftest waves-order-dependencies-before-dependents
  (testing "util has no intra-set dependency, core depends on it"
    (let [manifest (closure/build-manifest (default-plan))]
      (is (= [["acme.old.util"] ["acme.old.core"]] (:manifest/waves manifest)))
      (is (= [] (:manifest/cycles manifest)))
      (is (false? (:manifest/refuse? manifest))))))

(deftest a-dependency-cycle-refuses
  (testing "a cycle among moved namespaces is reported and the plan refuses"
    (let [pin (plan-input {:sigma   default-sigma
                           :ns-deps {"acme.old.core" ["acme.old.util"]
                                     "acme.old.util" ["acme.old.core"]}
                           :ignored [(str *source-root* "/dev/acme/old/scratch.clj")]})
          manifest (closure/build-manifest pin)
          v        (first (:manifest/violations manifest))]
      (is (= [["acme.old.core" "acme.old.util"]] (:manifest/cycles manifest)))
      (is (= [:rule/no-cycles] (mapv :rule/id (:manifest/violations manifest)))
          "only the cycle rule fires — the other three gates are satisfied")
      (is (= ["acme.old.core" "acme.old.util"] (:violation/subjects v))
          "the violation names the namespaces in the cycle")
      (is (true? (:manifest/refuse? manifest))))))

(deftest a-dirty-target-refuses
  (testing "relocating into a repo with uncommitted work is a hard refusal"
    ;; :ignored matches the other fixtures: the source declares dev/ as a source
    ;; root and the target does not, so an un-ignored dev/ file legitimately
    ;; trips :rule/on-target-layout too. Ignoring it isolates the gate under
    ;; test. The chain reports EVERY violation — the old inlined `or`
    ;; short-circuited on the first and hid the rest.
    (let [pin        (plan-input {:sigma default-sigma :target-clean? false
                                  :ignored [(str *source-root* "/dev/acme/old/scratch.clj")]})
          manifest   (closure/build-manifest pin)
          violations (:manifest/violations manifest)]
      (is (false? (:manifest/target-clean? manifest)))
      (is (= [:rule/target-clean] (mapv :rule/id violations))
          "the refusal names WHICH gate rejected the plan, and only that one")
      (is (= [:block] (mapv :rule/severity violations))
          "a dirty target is unwaivable — never downgraded to a warning")
      (is (true? (:manifest/refuse? manifest))))))

(deftest refusal-is-derived-from-the-violation-chain
  (testing "a plan that trips no gate carries an EMPTY violation vector"
    (let [manifest (closure/build-manifest (default-plan))]
      (is (= [] (:manifest/violations manifest)))
      (is (false? (:manifest/refuse? manifest)))))

  (testing "two independent faults produce TWO violations in chain order — the
            single boolean the inlined `or` produced hid every reason but one"
    (let [pin      (plan-input {:sigma         default-sigma
                                :ns-deps       {"acme.old.core" ["acme.old.util"]
                                                "acme.old.util" ["acme.old.core"]}
                                :target-clean? false
                                :ignored       [(str *source-root* "/dev/acme/old/scratch.clj")]})
          manifest (closure/build-manifest pin)]
      (is (= [:rule/target-clean :rule/no-cycles]
             (mapv :rule/id (:manifest/violations manifest))))
      (is (true? (:manifest/refuse? manifest)))
      (is (schema/valid? :relocate/manifest manifest))))

  (testing "refuse? is exactly `some violation blocks`, never an independent
            assertion that could drift from the reported reasons"
    (doseq [pin [(default-plan)
                 (plan-input {:sigma default-sigma :target-clean? false})
                 (plan-input {:sigma default-sigma :target-roots ["src/main/clojure"]})]]
      (let [m (closure/build-manifest pin)]
        (is (= (boolean (some #(= :block (:rule/severity %)) (:manifest/violations m)))
               (:manifest/refuse? m)))))))

(deftest bootstrap-reflects-whether-the-target-already-exists
  (testing "a target with declared source roots already exists"
    (is (= :existing (:manifest/bootstrap
                      (closure/build-manifest (plan-input {:sigma default-sigma}))))))
  (testing "a target with no source roots must be created"
    (is (= :create (:manifest/bootstrap
                    (closure/build-manifest
                     (plan-input {:sigma default-sigma :target-roots nil})))))))

;; ============================================================================
;; Schema conformance
;; ============================================================================

(deftest manifest-conforms-to-the-schema
  (testing "the PlanInput the fixture builds is itself well-formed"
    (is (m/validate schema/PlanInput (default-plan))))
  (testing "build-manifest output validates against RelocationManifest"
    (is (m/validate schema/RelocationManifest (closure/build-manifest (default-plan)))))
  (testing "consumers ships empty in this phase"
    (is (= [] (:manifest/consumers (closure/build-manifest (default-plan))))))
  (testing "every relocation is individually well-formed"
    (is (every? #(m/validate schema/Relocation %)
                (:manifest/relocations (closure/build-manifest (default-plan)))))))

;; ============================================================================
;; apply-renames / unclaimed
;; ============================================================================

(deftest apply-renames-maps-the-whole-set
  (is (= ["acme.new.core" "acme.new.util" "acme.keep.other"]
         (closure/apply-renames default-sigma
                                ["acme.old.core" "acme.old.util" "acme.keep.other"]))))

(deftest unclaimed-is-a-sorted-deduplicated-difference
  (is (= ["/a" "/c"] (closure/unclaimed ["/c" "/a" "/b" "/c"] #{"/b"})))
  (is (= [] (closure/unclaimed [] #{"/b"})))
  (is (= ["/a"] (closure/unclaimed ["/a"] #{}))))
