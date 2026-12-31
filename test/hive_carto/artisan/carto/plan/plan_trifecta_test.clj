;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.plan.plan-trifecta-test
  "Schema-derived facets for the plan stratum (kg-plan, its common /
   form / move / projection parts, ns-form and ns-refs), driven by the
   contracts each namespace registers, plus the hive-carto-02 coverage gate
   over artisan/carto/plan."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-schemas.test :as hst]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.artisan.carto.plan.kg-plan :as kg-plan]
            [hive-carto.artisan.carto.plan.kg-plan.common :as common]
            [hive-carto.artisan.carto.plan.kg-plan.form :as form]
            [hive-carto.artisan.carto.plan.kg-plan.move :as move]
            [hive-carto.artisan.carto.plan.kg-plan.projection :as projection]
            [hive-carto.artisan.carto.plan.ns-form :as ns-form]
            [hive-carto.artisan.carto.plan.ns-refs :as ns-refs]
            [hive-carto.test-support.contract-io :as cio]))

(def ^:private Qn [:enum "a.b/f" "a.b/g" "c.d/h" "x/y/z"])
(def ^:private Body [:enum "(defn f [] 1)" "(defn f [] 2)" "(def g :g)"])

;; --- kg-plan.common ---------------------------------------------------------

;; THEOREM: a qn splits on its LAST slash.
(hst/deftrifecta-from-schema qn->parts-splits-on-the-last-slash
  common/qn->parts
  {:in  [:maybe [:or Qn [:enum "bare" ""]]]
   :out (cio/out #'common/qn->parts)
   :rel (fn [qn out]
          (cond
            (str/blank? qn)              (nil? out)
            (str/includes? qn "/")       (= qn (str (:ns out) "/" (:name out)))
            :else                        (= {:ns nil :name qn} out)))
   :golden-path "test/golden/artisan/carto/plan/qn-parts.edn"
   :num-tests 100})

;; THEOREM: stable ids are deterministic and prefix-tagged.
(hst/deftrifecta-from-schema stable-id-is-deterministic
  common/stable-id
  {:in  [:cat [:enum "form" "ns" "kg-tx"] [:map [:qn Qn] [:n :int]]]
   :out (cio/out #'common/stable-id)
   :rel (fn [[prefix payload] out]
          (and (str/starts-with? out (str prefix ":"))
               (= out (common/stable-id prefix payload))))
   :num-tests 200})

;; --- kg-plan.form -------------------------------------------------------------

;; THEOREM: a replace with an unchanged body keeps its form id and asserts
;; no supersession; a changed body supersedes the old id.
(hst/deftrifecta-from-schema replace-plan-supersedes-only-on-change
  form/replace-plan
  {:in  [:cat [:map [:qn Qn] [:new-body Body]]
         [:map [:file [:enum "src/a.clj"]] [:line [:int {:min 1 :max 9}]] [:old-body Body]]]
   :out (cio/out #'form/replace-plan)
   :rel (fn [[intent resolved] plan]
          (let [changed? (not= (:new-body intent) (:old-body resolved))
                {:keys [old-form-id new-form-id]} (first (:forms plan))]
            (and (= :kg.tx/replace-form (:kg.tx/op plan))
                 (= changed? (not= old-form-id new-form-id))
                 (= (if changed? 1 0) (count (:retracts plan)))
                 (= (if changed? 2 1) (count (:provenance plan))))))
   :golden-path "test/golden/artisan/carto/plan/replace-plan.edn"
   :num-tests 200})

;; THEOREM: delete retracts exactly the one form it plans.
(hst/deftrifecta-from-schema delete-plan-retracts-one-form
  form/delete-plan
  {:in  [:cat [:map [:qn Qn]] [:map [:file [:enum "src/a.clj"]] [:line [:int {:min 1 :max 9}]]]]
   :out (cio/out #'form/delete-plan)
   :rel (fn [[intent _] plan]
          (and (= [(:qn intent)] (mapv :qn (:forms plan)))
               (= 1 (count (:retracts plan)) (count (:adds plan)))))
   :num-tests 100})

;; --- kg-plan.move + projection ---------------------------------------------

(def ^:private MoveIn
  [:cat [:map [:target-ns [:enum "t.core" "u.core"]]]
   [:map [:forms [:vector {:min 1 :max 3} [:map [:qn Qn] [:source Body]]]]
    [:target-file [:enum "src/t/core.clj"]]
    [:requires-needed [:vector {:max 2} [:enum "clojure.string" "clojure.set"]]]]])

;; THEOREM: a move plans one supersede per form and one dependency per
;; required namespace, and compiles to one insert and one delete per form.
(hst/deftrifecta-from-schema move-plan-is-one-step-per-form
  move/plan
  {:in  MoveIn
   :out (cio/out #'move/plan)
   :rel (fn [[_ {:keys [forms requires-needed]}] plan]
          (let [s (patch/patch-summary (projection/compile-patch plan))]
            (and (= (count forms) (count (:forms plan)) (count (:retracts plan)))
                 (= (* 2 (count forms)) (count (:provenance plan)))
                 (= (count forms) (:inserts s) (:deletes s))
                 (= (count requires-needed) (:requires-added s)))))
   :num-tests 100})

;; THEOREM: the facade routes each op to its planner.
(hst/deftrifecta-from-schema kg-plan-routes-by-op
  kg-plan/plan
  {:in  [:cat [:enum :kg.tx/replace-form :kg.tx/insert-form :kg.tx/delete-form]
         [:map [:qn Qn] [:new-body Body] [:file [:enum "src/a.clj"]]]
         [:map [:file [:enum "src/a.clj"]] [:line [:int {:min 1 :max 9}]]]]
   :out (cio/out #'kg-plan/plan)
   :rel (fn [[op _ _] plan] (= op (:kg.tx/op plan)))
   :num-tests 100})

(deftest io-effects-are-one-write-per-atomic-op
  (let [plan    (move/plan {:target-ns "t.core"}
                           {:forms [{:qn "a.b/f" :source "(defn f [] 1)"}]
                            :target-file "src/t/core.clj"
                            :requires-needed ["clojure.string"]
                            :source-files ["src/a/b.clj"]})
        p       (projection/compile-patch plan)
        effects (projection/compile-io-effects plan p)]
    (is (= (patch/patch-count p) (count effects)))
    (is (= {:effects 5 :writes 5 :files ["a.b" "src/a/b.clj" "src/t/core.clj"]}
           (projection/io-effects-summary effects)))
    (is (= {:tx-id (:kg.tx/id plan) :op :kg.tx/move-form :mode :indexed
            :adds 6 :retracts 1 :provenance 2 :forms 1 :files ["src/a/b.clj" "src/t/core.clj"]}
           (common/summarize-plan (update plan :locations conj {:file "src/a/b.clj"}))))))

;; --- ns-form / ns-refs --------------------------------------------------------

(def ^:private Ns [:enum "a.b" "clojure.string" "x.y.z"])

;; THEOREM: an alias defaults to the last segment unless refers are given.
(hst/deftrifecta-from-schema libspec-str-alias-default
  ns-form/libspec-str
  {:in  [:map [:ns Ns]
         [:as {:optional true} [:maybe [:enum "s" "q"]]]
         [:refer {:optional true} [:maybe [:vector {:max 2} [:enum "f" "g"]]]]]
   :out (cio/out #'ns-form/libspec-str)
   :rel (fn [{:keys [ns as refer]} out]
          (let [alias (or as (when-not (seq refer) (last (str/split ns #"\."))))]
            (and (str/starts-with? out (str "[" ns))
                 (= (boolean alias) (str/includes? out (str " :as " alias)))
                 (= (boolean (seq refer)) (str/includes? out ":refer [")))))
   :golden-path "test/golden/artisan/carto/plan/libspec-str.edn"
   :num-tests 200})

;; THEOREM: build-ns-form sorts requires by :ns and names the target.
(hst/deftrifecta-from-schema build-ns-form-sorts-requires
  ns-form/build-ns-form
  {:in  [:cat [:enum "t.core"] [:vector {:max 3} Ns]]
   :out (cio/out #'ns-form/build-ns-form)
   :rel (fn [[target reqs] out]
          (and (str/starts-with? out (str "(ns " target))
               (= (boolean (seq reqs)) (str/includes? out "(:require"))
               (let [idx (map #(str/index-of out (str "[" % " ")) (sort (distinct reqs)))]
                 (= idx (sort idx)))))
   :num-tests 200})

;; THEOREM: only namespace-shaped prefixes survive, never the noise ones.
(hst/deftrifecta-from-schema extract-ns-refs-keeps-ns-shaped-prefixes
  ns-refs/extract-ns-refs
  {:in  [:maybe [:enum "(str/join x)" "(clojure.core/inc 1)" "'(a/b)" "(:k/x m)" "(foo.bar/baz) (q/r)" ""]]
   :out (cio/out #'ns-refs/extract-ns-refs)
   :rel (fn [text out]
          (= out (get {"(str/join x)" #{"str"}
                       "(foo.bar/baz) (q/r)" #{"foo.bar" "q"}}
                      text #{})))
   :golden-path "test/golden/artisan/carto/plan/extract-ns-refs.edn"
   :num-tests 100})

;; THEOREM: an alias reference resolves through the source declaration.
(hst/deftrifecta-from-schema extract-ns-requires-resolves-aliases
  ns-refs/extract-ns-requires
  {:in  [:cat [:enum "(s/join x)" "(clojure.set/union a b)" "(join x)" "(zz/q 1)"]
         [:map [:requires [:vector {:min 1 :max 1} [:map [:ns [:= "clojure.string"]] [:as [:= "s"]]
                                    [:refer [:= ["join"]]]]]]]]
   :out (cio/out #'ns-refs/extract-ns-requires)
   :rel (fn [[text _] out]
          (= out (case text
                   "(s/join x)"              #{{:ns "clojure.string" :as "s"}}
                   "(clojure.set/union a b)" #{{:ns "clojure.set" :as "set"}}
                   "(join x)"                #{{:ns "clojure.string" :as "s" :refer ["join"]}}
                   "(zz/q 1)"                #{})))
   :num-tests 100})

(deftest ns-decl-indexes
  (let [decl {:requires [{:ns "a.b" :as "b"} {:ns "c.d" :refer ["x" "y"]} {:ns "e" :as ""}]}]
    (is (= {"b" {:ns "a.b" :as "b"}} (ns-refs/ns-decl->alias-map decl)))
    (is (= #{"a.b" "c.d" "e"} (set (keys (ns-refs/ns-decl->fq-map decl)))))
    (is (= {"x" "c.d" "y" "c.d"} (ns-refs/ns-decl->refer-map decl)))
    (is (= "b" (ns-refs/derive-alias "a.b")))
    (is (= "/p/src/a/b_c.clj" (ns-refs/ns->file-path "a.b-c" "/p")))
    (is (= #{"f" "x"} (ns-refs/bare-symbol-refs "(f x)")))
    (is (= #{"f" "a"} (ns-refs/collect-bare-tokens "(f a/b)")))
    (is (true? (ns-refs/ns-prefix-shaped? "a.b")))
    (is (false? (ns-refs/ns-prefix-shaped? "!")))
    (is (= {:requires []} (ns-refs/parse-source-ns-decl nil)))
    (testing "publicize strips both spellings of privacy"
      (is (= "(defn x [] 1)" (ns-refs/publicize-form "(defn- x [] 1)")))
      (is (= "(def x 1)" (ns-refs/publicize-form "(def ^:private x 1)"))))))

;; The hive-carto-02 gate for the plan directory: every public fn is
;; contracted, and no exemption is needed.
(deftest-contract-coverage every-plan-fn-is-contracted
  {:paths  ["src/hive_carto/artisan/carto/plan"]
   :exempt {}})
