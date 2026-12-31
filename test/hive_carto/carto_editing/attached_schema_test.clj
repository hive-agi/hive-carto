;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.attached-schema-test
  "Schema-aware move: a moved defn carries its (m/=> ...) contract.

   Pure helpers exercised in-memory; the move integration runs on an
   ISOLATED tmp project skeleton (java.io.tmpdir), never a live scope."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [clojure.java.io :as io]
            [hive-carto.carto-editing.attached-schema :as as]
            [hive-carto.carto-editing.move-forms :as mf]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.config :as cc]
            [rewrite-clj.zip :as z]
            [hive-test.trifecta :refer [deftrifecta]]
            [clojure.test.check.generators :as gen]))

;; =============================================================================
;; Isolated tmp-project fixture (mirrors move-forms-trifecta-test)
;; =============================================================================

(defn- ns->path-seg [ns-str]
  (-> ns-str (str/replace "." "/") (str/replace "-" "_")))

(defn- mk-tmp-project [source-ns target-ns]
  (let [tag      (str (System/currentTimeMillis) "-" (rand-int 1000000))
        project  (str (System/getProperty "java.io.tmpdir") "/asc-" tag)
        src-file (str project "/src/" (ns->path-seg source-ns) ".clj")
        tgt-file (str project "/src/" (ns->path-seg target-ns) ".clj")]
    (io/make-parents src-file)
    (io/make-parents tgt-file)
    {:dir project :src-file src-file :target-file tgt-file}))

(def ^:private empty-cut
  {:internal [] :outbound [] :inbound []
   :requires-needed #{} :callers-to-update #{}})

(defn- with-stubbed-cut [project cut f]
  (with-redefs [cq/compute-cut-edges    (fn [_] {:ok cut})
                cc/resolve-scope-or-pwd (fn [s] s)
                cc/scope->project-dir   (fn [_] project)]
    (f)))

;; =============================================================================
;; Pure helpers
;; =============================================================================

(def ^:private sample-src
  (str "(ns x\n  (:require [malli.core :as m]))\n\n"
       "(defn foo [a] a)\n\n"
       "(defn bar [b] b)\n\n"
       "(m/=> foo [:=> [:cat :any] :any])\n"
       "(m/=> bar [:=> [:cat :any] :any])\n"))

(deftest attached-schemas-associates-by-subject
  (testing "finds the schema whose 2nd child symbol = subject, not by adjacency"
    (let [hits (as/attached-schemas sample-src "foo")]
      (is (= 1 (count hits)))
      (is (= "foo" (:subject (first hits))))
      (is (= "=>" (:head-name (first hits))))
      (is (= "m" (:head-alias (first hits))))
      (is (str/includes? (:text (first hits)) "(m/=> foo"))
      (is (not (str/includes? (:text (first hits)) "bar"))))
    (is (empty? (as/attached-schemas sample-src "nonexistent")))))

(deftest schema-node-info-surfaces-the-function-schema-properties
  (let [src (str "(ns x\n  (:require [malli.core :as m]))\n\n"
                 "(defn plain [a] a)\n\n"
                 "(defn provided [a] a)\n\n"
                 "(m/=> plain [:=> [:cat :any] :any])\n"
                 "(m/=> provided [:=> {:provenance/kind :inferred-runtime\n"
                 "                     :provenance/samples 12}\n"
                 "                [:cat :any] :any])\n"
                 "(s/fdef spec-subject :args (s/cat :a any?))\n")
        by-subject (into {} (map (juxt :subject identity)) (as/all-schemas src))]
    (testing "a schema carrying no properties declares none"
      (is (nil? (:props (by-subject "plain"))))
      (is (contains? (by-subject "plain") :props)
          "the key is always present, so a reader never confuses it with a miss"))
    (testing "the properties map the installer wrote is readable again"
      (is (= {:provenance/kind :inferred-runtime :provenance/samples 12}
             (:props (by-subject "provided")))))
    (testing "a spec fdef has no malli properties to read"
      (is (nil? (:props (by-subject "spec-subject")))))))

(deftest schema-require-resolves-libspec
  (is (= {:ns "malli.core" :as "m"}
         (as/schema-require {:head-alias "m" :head-name "=>"})))
  (is (= {:ns "clojure.spec.alpha" :as "s"}
         (as/schema-require {:head-alias "s" :head-name "fdef"})))
  (is (= {:ns "malli.core" :refer ["=>"]}
         (as/schema-require {:head-alias nil :head-name "=>"})))
  (is (= {:ns "malli.core"}
         (as/schema-require {:head-alias "malli.core" :head-name "=>"}))))

(deftest strip-schemas-removes-only-listed-subjects
  (let [out (as/strip-schemas sample-src #{"foo"})]
    (is (not (str/includes? out "(m/=> foo")))
    (is (str/includes? out "(m/=> bar"))
    (is (str/includes? out "(defn foo"))
    (is (str/includes? out "(defn bar"))))

;; =============================================================================
;; Integration: move carries the attached schema (the spike invariant)
;; =============================================================================

(deftest move-carries-attached-malli-schema
  (testing "moving foo carries (m/=> foo ...) to target + adds [malli.core :as m]"
    (let [src-ns "asc.src-ns"
          tgt-ns "asc.target-ns"
          {:keys [dir src-file target-file]} (mk-tmp-project src-ns tgt-ns)
          src-body (str "(ns " src-ns "\n  (:require [malli.core :as m]))\n\n"
                        "(defn foo [x] (inc x))\n\n"
                        "(defn bar [x] (dec x))\n\n"
                        "(m/=> foo [:=> [:cat :int] :int])\n"
                        "(m/=> bar [:=> [:cat :int] :int])\n")]
      (spit src-file src-body)
      (with-stubbed-cut dir empty-cut
        (fn []
          (let [r (mf/move-forms {:qns       [(str src-ns "/foo")]
                                  :target-ns tgt-ns
                                  :scope     "asc"})]
            (is (contains? r :ok) (str "move failed: " (pr-str r)))
            (let [src' (slurp src-file)
                  tgt' (slurp target-file)]
              ;; foo's schema + defn leave the source; bar's untouched
              (is (not (str/includes? src' "(m/=> foo")) "foo schema left source")
              (is (not (str/includes? src' "(defn foo")))
              (is (str/includes? src' "(m/=> bar") "bar schema stays")
              (is (str/includes? src' "(defn bar"))
              ;; target gains foo's defn + foo's schema + the malli require
              (is (str/includes? tgt' "(defn foo") "foo defn moved")
              (is (str/includes? tgt' "(m/=> foo") "foo schema carried")
              (is (str/includes? tgt' "malli.core") "target requires malli.core")
              (is (str/includes? tgt' ":as m") "alias preserved"))))))))

;; =============================================================================
;; Robustness — pure helpers degrade, never throw (finding: parse-error crash)
;; =============================================================================

(deftest helpers-degrade-on-malformed-source
  (testing "unparseable source yields [] / unchanged, never throws"
    (is (= [] (as/attached-schemas "(defn foo [" "foo")))
    (is (= "(" (as/strip-schemas "(" #{"foo"})))
    (is (= [] (as/attached-schemas nil "foo")))
    (is (= [] (as/ns-requires "(ns broken")))))

;; =============================================================================
;; require-conflict — the alias/refer reconciliation guard
;; =============================================================================

(deftest ns-requires-parses-libspecs
  (let [src "(ns x\n  (:require [malli.core :as m]\n            [clojure.spec.alpha :refer [fdef]]\n            clojure.string))\n"]
    (is (= #{{:ns "malli.core" :as "m"}
             {:ns "clojure.spec.alpha" :refer ["fdef"]}
             {:ns "clojure.string"}}
           (set (as/ns-requires src))))))

(deftest ns-requires-sees-prefix-lists-and-later-clauses
  (testing "a prefix list expands to one libspec per member"
    (is (= #{{:ns "clojure.string" :as "s"}
             {:ns "clojure.set" :as "st"}
             {:ns "clojure.walk"}}
           (set (as/ns-requires
                 "(ns x (:require [clojure [string :as s] [set :as st] walk]))")))))
  (testing "a second :require clause is not invisible"
    (is (= #{{:ns "malli.core" :as "m"} {:ns "extra.late" :as "late"}}
           (set (as/ns-requires
                 "(ns x\n  (:require [malli.core :as m])\n  (:require [extra.late :as late]))")))))
  (testing "a bare libspec is still a require"
    (is (= [{:ns "clojure.walk"}] (as/ns-requires "(ns x (:require clojure.walk))"))))
  (testing "an empty or clause-less ns yields no requires"
    (is (= [] (as/ns-requires "(ns x)")))
    (is (= [] (as/ns-requires "(ns x (:import [java.util Date]))")))))

(deftest ns-requires-reads-the-shapes-carto-used-to-drop
  (testing "ns-requires delegates to hive-shape.parse/extract-ns-declaration
            (pinned 0.2.58). carto's own expander required a VECTOR prefix
            list and read only :as, so each shape below silently vanished
            from the require set. If this test fails, the delegation was
            reverted or the pinned hive-shape regressed — fix it there, not
            by restoring a private expander here."
    (testing "the LIST prefix-list spelling, which the vector-only check dropped"
      (is (= [{:ns "clojure.string" :as "s"}]
             (as/ns-requires "(ns x (:require (clojure [string :as s])))"))))
    (testing "nested to any depth"
      (is (= [{:ns "clojure.spec.alpha" :as "sa"}]
             (as/ns-requires "(ns x (:require [clojure [spec [alpha :as sa]]]))"))))
    (testing ":as-alias binds an alias too"
      (is (= [{:ns "clojure.string" :as "s"}]
             (as/ns-requires "(ns x (:require [clojure.string :as-alias s]))")))))
  (testing "extract-ns-declaration THROWS on unreadable source — ns-requires
            stays total only because it keeps the rescue"
    (is (= [] (as/ns-requires "(ns x (:require [")))))

(deftest require-conflict-detects-mismatch-and-collision
  (testing "clean add — ns absent"
    (is (nil? (as/require-conflict [{:ns "other"}] {:ns "malli.core" :as "m"}))))
  (testing "already present under same alias — ok"
    (is (nil? (as/require-conflict [{:ns "malli.core" :as "m"}] {:ns "malli.core" :as "m"}))))
  (testing "ns present under different alias — mismatch"
    (is (= :alias-mismatch
           (as/require-conflict [{:ns "malli.core" :as "mc"}] {:ns "malli.core" :as "m"}))))
  (testing "ns present bare, need refer — mismatch"
    (is (= :alias-mismatch
           (as/require-conflict [{:ns "malli.core"}] {:ns "malli.core" :refer ["=>"]}))))
  (testing "refer already satisfied — ok"
    (is (nil? (as/require-conflict [{:ns "malli.core" :refer ["=>"]}] {:ns "malli.core" :refer ["=>"]}))))
  (testing "alias bound to a DIFFERENT ns — collision"
    (is (= :alias-collision
           (as/require-conflict [{:ns "clojure.string" :as "s"}] {:ns "clojure.spec.alpha" :as "s"})))))

(deftrifecta schema-alias-reconciliation as/reconcile-schema
  {:golden-path "test/golden/hive-carto/schema-alias-reconciliation.edn"
   :apply? true
   :cases {:mismatch [[{:ns "malli.core" :as "mc"}]
                      {:head-alias "m" :head-name "=>"
                       :text "(m/=> foo [:=> [:cat :int] :int]) ; m/=>"}]
           :collision [[{:ns "other.lib" :as "m"}]
                       {:head-alias "m" :head-name "=>" :text "(m/=> foo :int)"}]
           :refer [[{:ns "malli.core"}]
                   {:head-alias nil :head-name "=>" :text "(=> foo :int)"}]
           :same [[{:ns "malli.core" :as "m"}]
                  {:head-alias "m" :head-name "=>" :text "(m/=> foo :int)"}]}
   :gen (gen/tuple (gen/return [{:ns "malli.core" :as "mc"}])
                   (gen/elements [{:head-alias "m" :head-name "=>" :text "(m/=> foo :int)"}
                                  {:head-alias "m" :head-name "=>" :text "(m/=> foo (m/schema :int))"}]))
   :num-tests 40
   :pred (fn [result]
           (and (= "mc" (get-in result [:schema :head-alias]))
                (= "mc" (get-in result [:require :as]))
                (str/includes? (get-in result [:schema :text]) "(mc/=>")))
   :mutations [["wrong-alias" (fn [_ _] {:schema {:head-alias "m"} :require {:as "m"}})]
               ["drop-conflict" (fn [_ _] {:conflict {:reason :alias-mismatch}})]]})

(deftest schema-alias-rewrite-is-syntax-aware
  (let [text "(m/=> foo [:=> [:cat :m/key \"m/keep\"] (m/schema :int)]) ; m/keep"
        output (as/rewrite-schema-alias text "m" "mc")]
    (is (= "(mc/=> foo [:=> [:cat :m/key \"m/keep\"] (mc/schema :int)]) ; m/keep"
           output)))
  (testing "multiple target aliases are ambiguous, so reconciliation refuses"
    (is (= :alias-mismatch
           (get-in (as/reconcile-schema
                    [{:ns "malli.core" :as "ma"} {:ns "malli.core" :as "mb"}]
                    {:head-alias "m" :head-name "=>" :text "(m/=> foo :int)"})
                   [:conflict :reason])))))

;; =============================================================================
;; Regression guards: qualified subject, and the non-symbol subject guard.
;; an earlier bug report. Both assert MEASURED behaviour, so a change
;; in either direction fails here rather than passing silently.
;; =============================================================================

(deftest attached-schemas-and-a-self-qualified-subject
  (let [src (str "(ns my.ns (:require [malli.core :as m]))\n"
                 "(m/=> my.ns/foo [:=> [:cat :int] :int])\n"
                 "(defn foo [x] x)\n")]
    (testing "the satellite is reachable, so the source parses and the
              subject resolves"
      (is (seq (as/attached-schemas src "my.ns/foo"))))
    (testing "a BARE subject finds a satellite written with the source's own
              namespace qualifier, so a caller that knows only the local name
              carries it on a move. an earlier bug report, fixed in
              hive-shape."
      (is (= ["my.ns/foo"]
             (mapv :subject-qn (as/attached-schemas src "foo")))))
    (testing "the subject is a string, as every caller passes it: a symbol
              matches nothing. Pinned as measured."
      (is (empty? (as/attached-schemas src 'foo))))))

(deftest schema-node-info-refuses-a-non-symbol-subject
  (let [loc-of (fn [subject]
                 (z/of-string (str "(m/=> " subject " [:=> [:cat :int] :int])")
                              {:track-position? true}))]
    (testing "CONTROL: a symbol subject at the same zipper shape IS a schema
              node, so the nil assertions below are not vacuous"
      (is (some? (as/schema-node-info (loc-of "foo")))))
    (testing "a satellite whose subject position is not a symbol yields nil
              rather than throwing, which is what the symbol? guard is for"
      (doseq [subject [":foo" "\"foo\"" "42"]]
        (is (nil? (as/schema-node-info (loc-of subject)))
            (str "subject " subject " must not produce a schema node"))))))

;; =============================================================================
;; Pipeline fail-loud: conflicting target require -> :err + clean rollback
;; =============================================================================

(deftest move-reconciles-conflicting-schema-alias
  (testing "target already aliases malli.core :as mc; only schema symbols are rewritten"
    (let [src-ns "asc.src2" tgt-ns "asc.tgt2"
          {:keys [dir src-file target-file]} (mk-tmp-project src-ns tgt-ns)
          src-body (str "(ns " src-ns "\n  (:require [malli.core :as m]))\n\n"
                        "(defn foo [x] x)\n\n(m/=> foo [:=> [:cat :int] :int])\n")
          tgt-body (str "(ns " tgt-ns "\n  (:require [malli.core :as mc]))\n\n"
                        "(defn pre [y] y)\n")]
      (io/make-parents target-file)
      (spit src-file src-body)
      (spit target-file tgt-body)
      (with-stubbed-cut dir empty-cut
        (fn []
          (let [r (mf/move-forms {:qns [(str src-ns "/foo")] :target-ns tgt-ns :scope "asc"})]
            (is (contains? r :ok) (pr-str r))
            (is (not (str/includes? (slurp src-file) "(m/=> foo")))
            (is (str/includes? (slurp target-file) "(mc/=> foo"))
            (is (not (str/includes? (slurp target-file) "(m/=> foo")))
            (is (str/includes? (slurp target-file) "[malli.core :as mc]"))))))))

(deftest move-refuses-schema-alias-collision
  (testing "a target alias owned by another library still fails with byte-identical rollback"
    (let [src-ns "asc.src-collision" tgt-ns "asc.tgt-collision"
          {:keys [dir src-file target-file]} (mk-tmp-project src-ns tgt-ns)
          src-body (str "(ns " src-ns " (:require [malli.core :as m]))\n"
                        "(defn foo [x] x)\n(m/=> foo [:=> [:cat :int] :int])\n")
          tgt-body (str "(ns " tgt-ns " (:require [clojure.string :as m]))\n")]
      (spit src-file src-body)
      (spit target-file tgt-body)
      (with-stubbed-cut dir empty-cut
        (fn []
          (let [result (mf/move-forms {:qns [(str src-ns "/foo")]
                                       :target-ns tgt-ns :scope "asc"})]
            (is (= :schema-require-conflict (:reason result)))
            (is (true? (:rollback-ok? result)))
            (is (= src-body (slurp src-file)))
            (is (= tgt-body (slurp target-file)))))))))

;; =============================================================================
;; Regression guards — s/fdef carry + multi-schema all-carry/all-strip
;; =============================================================================

(deftest move-carries-spec-fdef
  (testing "s/fdef carried + [clojure.spec.alpha :as s] added to target"
    (let [src-ns "asc.src3" tgt-ns "asc.tgt3"
          {:keys [dir src-file target-file]} (mk-tmp-project src-ns tgt-ns)
          src-body (str "(ns " src-ns "\n  (:require [clojure.spec.alpha :as s]))\n\n"
                        "(defn foo [x] x)\n\n"
                        "(s/fdef foo :args (s/cat :x int?) :ret int?)\n")]
      (spit src-file src-body)
      (with-stubbed-cut dir empty-cut
        (fn []
          (let [r (mf/move-forms {:qns [(str src-ns "/foo")] :target-ns tgt-ns :scope "asc"})]
            (is (contains? r :ok) (str "move failed: " (pr-str r)))
            (let [tgt' (slurp target-file) src' (slurp src-file)]
              (is (str/includes? tgt' "(s/fdef foo"))
              (is (str/includes? tgt' "clojure.spec.alpha"))
              (is (str/includes? tgt' ":as s"))
              (is (not (str/includes? src' "(s/fdef foo"))))))))))

(deftest move-carries-multiple-schemas-per-fn
  (testing "both m/=> and s/fdef on one fn all carry + all strip"
    (let [src-ns "asc.src4" tgt-ns "asc.tgt4"
          {:keys [dir src-file target-file]} (mk-tmp-project src-ns tgt-ns)
          src-body (str "(ns " src-ns "\n  (:require [malli.core :as m]\n            [clojure.spec.alpha :as s]))\n\n"
                        "(defn foo [x] x)\n\n"
                        "(m/=> foo [:=> [:cat :int] :int])\n"
                        "(s/fdef foo :args (s/cat :x int?) :ret int?)\n")]
      (spit src-file src-body)
      (with-stubbed-cut dir empty-cut
        (fn []
          (let [r (mf/move-forms {:qns [(str src-ns "/foo")] :target-ns tgt-ns :scope "asc"})]
            (is (contains? r :ok))
            (let [tgt' (slurp target-file) src' (slurp src-file)]
              (is (str/includes? tgt' "(m/=> foo"))
              (is (str/includes? tgt' "(s/fdef foo"))
              (is (not (str/includes? src' "(m/=> foo")))
              (is (not (str/includes? src' "(s/fdef foo"))))))))))