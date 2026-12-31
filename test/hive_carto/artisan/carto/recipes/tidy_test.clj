(ns hive-carto.artisan.carto.recipes.tidy-test
  "Tests for the tidy recipe: kondo-findings -> require cleanup + sort, the
   :keep waiver, .cljc support, and the tidy-on-write loop guard."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [hive-carto.artisan.carto.recipes.tidy :as tidy]))

;; ---------------------------------------------------------------------------
;; Synthetic clj-kondo findings (matching real shapes verified on nREPL)
;; ---------------------------------------------------------------------------

(defn- unused-ns [ns] {:type :unused-namespace :ns (symbol ns)})
(defn- unused-refer [ns var]
  {:type :unused-referred-var :ns (symbol ns)
   :message (str "#'" ns "/" var " is referred but never used")})

(def ^:private sample
  "(ns foo.bar
  (:require [clojure.string :as str]
            [clojure.set :as set :refer [union difference]]
            [clojure.walk :as walk]
            [clojure.edn :as edn]))

(defn f [x] (str/join \",\" x))
(defn g [a b] (union a b))
")

;; ---------------------------------------------------------------------------
;; Pure transform
;; ---------------------------------------------------------------------------

(deftest removes-unused-namespace-requires
  (let [findings [(unused-ns "clojure.walk") (unused-ns "clojure.edn")]
        {:keys [new-content removed-requires changed?]}
        (tidy/tidy-ns-source sample findings [])]
    (is changed?)
    (is (= #{"clojure.walk" "clojure.edn"} (set removed-requires)))
    (is (not (str/includes? new-content "clojure.walk")))
    (is (not (str/includes? new-content "clojure.edn")))))

(deftest prunes-unused-referred-var-keeping-used-ones
  (let [findings [(unused-refer "clojure.set" "difference")]
        {:keys [new-content removed-refers changed?]}
        (tidy/tidy-ns-source sample findings [])]
    (is changed?)
    (is (= {"clojure.set" ["difference"]} removed-refers))
    (is (str/includes? new-content ":refer [union]")
        "used refer 'union' is kept, alias 'set' preserved")
    (is (str/includes? new-content ":as set"))))

(deftest sorts-require-vector-alphabetically
  (let [{:keys [new-content sorted? changed?]}
        (tidy/tidy-ns-source sample [] [])
        first-line-of-req (->> (str/split-lines new-content)
                               (drop-while #(not (str/includes? % ":require")))
                               first)]
    (is changed?)
    (is sorted?)
    ;; clojure.edn sorts before clojure.set/string/walk
    (is (str/includes? first-line-of-req "clojure.edn"))))

(deftest keep-waiver-never-removes
  (let [findings [(unused-ns "clojure.walk") (unused-ns "clojure.edn")]
        {:keys [new-content removed-requires]}
        (tidy/tidy-ns-source sample findings ["clojure.walk"])]
    (is (str/includes? new-content "clojure.walk")
        "waived ns is retained even though flagged unused")
    (is (not (contains? (set removed-requires) "clojure.walk")))
    (is (contains? (set removed-requires) "clojure.edn"))))

(deftest preserves-exotic-libspec-opts-when-pruning-refer
  (let [src "(ns a.b
  (:require [clojure.set :as set :refer [union difference]]
            [clojure.string :as str :rename {join j}]))
(defn f [a b] (union a b) (set/subset? a b) (str/upper-case \"x\"))
"
        findings [(unused-refer "clojure.set" "difference")]
        {:keys [new-content]} (tidy/tidy-ns-source src findings [])]
    (is (str/includes? new-content ":rename {join j}")
        ":rename opt survives refer pruning")
    (is (str/includes? new-content ":refer [union]"))))

(deftest idempotent-noop-when-sorted-and-all-used
  (let [src "(ns q (:require [a.a :as a] [b.b :as b]))\n(a/x) (b/y)"
        {:keys [new-content changed?]} (tidy/tidy-ns-source src [] [])]
    (is (not changed?))
    (is (= src new-content) "formatting untouched when there is nothing to do")))

(deftest no-require-clause-is-safe
  (let [src "(ns q)\n(def x 1)"
        {:keys [changed? new-content]} (tidy/tidy-ns-source src [(unused-ns "x")] [])]
    (is (not changed?))
    (is (= src new-content))))

(def ^:private two-clause
  "(ns demo.two
  (:require [clojure.set :as set]
            [clojure.string :as str])
  (:require [clojure.walk :as walk]
            [clojure.edn :as edn]))
")

(deftest every-require-clause-is-visited-not-just-the-first
  (testing "an unused require is pruned from the SECOND clause too"
    (let [r (tidy/tidy-ns-source two-clause
                                 [(unused-ns "clojure.string") (unused-ns "clojure.walk")]
                                 [])]
      (is (:changed? r))
      (is (= ["clojure.string" "clojure.walk"] (:removed-requires r)))
      (is (= "(ns demo.two\n  (:require [clojure.set :as set])\n  (:require [clojure.edn :as edn]))\n"
             (:new-content r)))))

  (testing "each clause sorts independently, keeping its own indent"
    (let [r (tidy/tidy-ns-source
             "(ns d\n  (:require [a.z :as z]\n            [a.a :as a])\n  (:require [b.z :as bz]\n            [b.a :as ba]))\n"
             [] [])]
      (is (:sorted? r))
      (is (= "(ns d\n  (:require [a.a :as a]\n            [a.z :as z])\n  (:require [b.a :as ba]\n            [b.z :as bz]))\n"
             (:new-content r)))))

  (testing "the :keep waiver still protects a namespace in a later clause"
    (let [r (tidy/tidy-ns-source
             "(ns d\n  (:require [a.a :as a])\n  (:require [b.b :as b]))\n"
             [(unused-ns "b.b")] ["b.b"])]
      (is (false? (:changed? r)))
      (is (= [] (:removed-requires r)))))

  (testing "a refer is pruned in a later clause and reported once"
    (let [r (tidy/tidy-ns-source
             "(ns d\n  (:require [a.a :as a])\n  (:require [b.b :refer [used gone]]))\n"
             [(unused-refer "b.b" "gone")] [])]
      (is (= {"b.b" ["gone"]} (:removed-refers r)))
      (is (str/includes? (:new-content r) "[b.b :refer [used]]")))))

;; ---------------------------------------------------------------------------
;; Plan with real clj-kondo (integration) — .clj and .cljc
;; ---------------------------------------------------------------------------

(defn- plan-on [content ext]
  (let [tmp (java.io.File/createTempFile "tidy-test" ext)]
    (.deleteOnExit tmp)
    (spit tmp content)
    (tidy/tidy-plan {:file (.getPath tmp) :keep []})))

(deftest tidy-plan-clj-end-to-end
  (let [plan (plan-on sample ".clj")]
    (is (not (:error plan)) (str "kondo lint should succeed: " (:error plan)))
    (is (:changed? plan))
    (is (contains? (set (:removed-requires plan)) "clojure.walk"))
    (is (contains? (set (:removed-requires plan)) "clojure.edn"))
    (is (= {"clojure.set" ["difference"]} (:removed-refers plan)))))

(deftest tidy-plan-cljc-supported
  (let [content "(ns foo.baz
  (:require [clojure.string :as str]
            [clojure.walk :as walk]))
(defn f [x] (str/trim x))
"
        plan (plan-on content ".cljc")]
    (is (not (:error plan)))
    (is (:changed? plan))
    (is (contains? (set (:removed-requires plan)) "clojure.walk"))))

(deftest tidy-plan-rejects-non-clojure-ext
  (let [tmp (java.io.File/createTempFile "tidy-test" ".txt")]
    (.deleteOnExit tmp)
    (spit tmp "hello")
    (is (:error (tidy/tidy-plan {:file (.getPath tmp) :keep []})))))

;; ---------------------------------------------------------------------------
;; tidy-on-write loop guard
;; ---------------------------------------------------------------------------

(deftest should-tidy-on-write-loop-guard
  (testing "a tidy write (requester :carto-tidy) never triggers another tidy"
    (is (false? (tidy/should-tidy-on-write?
                 {:enabled? true :requester :carto-tidy
                  :file-path "/x/a.clj" :wrote? true}))))
  (testing "a normal write with the flag on tidies .clj/.cljc"
    (is (true? (tidy/should-tidy-on-write?
                {:enabled? true :requester :carto-write-form
                 :file-path "/x/a.clj" :wrote? true})))
    (is (true? (tidy/should-tidy-on-write?
                {:enabled? true :requester :carto-insert-form
                 :file-path "/x/a.cljc" :wrote? true}))))
  (testing "disabled flag is off by default"
    (is (false? (tidy/should-tidy-on-write?
                 {:enabled? false :requester :carto-write-form
                  :file-path "/x/a.clj" :wrote? true}))))
  (testing "non-clj/cljc and non-writes are skipped"
    (is (false? (tidy/should-tidy-on-write?
                 {:enabled? true :requester :x :file-path "/x/a.cljs" :wrote? true})))
    (is (false? (tidy/should-tidy-on-write?
                 {:enabled? true :requester :x :file-path "/x/a.clj" :wrote? false})))))
