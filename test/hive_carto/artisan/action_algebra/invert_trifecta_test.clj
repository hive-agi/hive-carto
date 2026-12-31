;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.invert-trifecta-test
  "Trifecta (golden + property + mutation) for the state-aware rename inverse
   — the F2c fix (mems 20260521184727 / 20260521185451). The def op's inverse
   must re-key to the RENAMED qn (the old qn no longer resolves post-rename);
   caller ops keep their qn; the inverse body is the captured old source. Pure
   target (inverse-for / requalify) → all three facets apply with zero IO."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.artisan.action-algebra.invert :as invert]))

;; ---------------------------------------------------------------------------
;; Builders
;; ---------------------------------------------------------------------------

(defn- rename-action [qn new-name]
  {:adt/type :Action :adt/variant :action/rename-symbol :qn qn :new-name new-name})

(defn- rf [qn body]
  (patch/carto-patch :patch/replace-form {:qn qn :new-body body}))

(defn- inv-shape
  "Stable EDN projection of an inverse-for result for golden snapshotting."
  [res]
  (if (r/ok? res)
    {:ok true
     :ops (mapv (fn [op] {:variant (:adt/variant op) :qn (:qn op) :new-body (:new-body op)})
                (patch/flatten-patch (:patch (:ok res))))}
    {:ok false :error (:error res)}))

(defn- rekeyed-no-stale?
  "Inverse re-keys def->new, never the stale old qn, callers unchanged."
  [res]
  (and (r/ok? res)
       (let [qns (set (map :qn (patch/flatten-patch (:patch (:ok res)))))]
         (and (contains? qns "g.ns/new")
              (not (contains? qns "g.ns/old"))
              (every? #{"g.ns/new" "g.ns/caller"} qns)))))

(def ^:private gen-rename-args
  "Arg-vectors [action patch ctx] for a fixed g.ns/old -> g.ns/new rename,
   varying the body and whether a caller form rides along."
  (gen/let [body    (gen/elements ["1" "(+ 1 2)" "[:k :v]" "\"s\""])
            caller? gen/boolean]
    (let [old-qn "g.ns/old"
          def-op (rf old-qn (str "(defn new [] " body ")"))
          ops    (if caller? [def-op (rf "g.ns/caller" "(new)")] [def-op])
          src    (cond-> {old-qn (str "(defn old [] " body ")")}
                   caller? (assoc "g.ns/caller" "(old)"))]
      [(rename-action old-qn "new")
       (apply patch/concat-patch ops)
       {:source src :file-of {old-qn "g/ns.clj"}}])))

;; ---------------------------------------------------------------------------
;; Trifecta: inverse-for rename re-keying
;;   inverse-for-rename-golden     — exact inverse shapes
;;   inverse-for-rename-property   — re-keys def->new, never old, callers kept
;;   inverse-for-rename-mutations  — no-rekey / drop-bodies / echo-forward killed
;; ---------------------------------------------------------------------------

(deftrifecta inverse-for-rename
  hive-carto.artisan.action-algebra.invert/inverse-for
  {:apply?        true
   :golden-path   "test/golden/action-algebra/invert-rename.edn"
   :cases
   {:single-def
    [(rename-action "a.b/foo" "bar")
     (rf "a.b/foo" "(defn bar [] 2)")
     {:source {"a.b/foo" "(defn foo [] 1)"} :file-of {"a.b/foo" "a/b.clj"}}]

    :def-plus-caller
    [(rename-action "a.b/foo" "bar")
     (patch/concat-patch (rf "a.b/foo" "(defn bar [] 2)")
                         (rf "a.b/uses" "(bar)"))
     {:source  {"a.b/foo" "(defn foo [] 1)" "a.b/uses" "(foo)"}
      :file-of {"a.b/foo" "a/b.clj" "a.b/uses" "a/b.clj"}}]

    :nested-ns
    [(rename-action "x.y.z/old-fn" "new-fn")
     (rf "x.y.z/old-fn" "(defn new-fn [] :ok)")
     {:source {"x.y.z/old-fn" "(defn old-fn [] :ok)"} :file-of {"x.y.z/old-fn" "x/y/z.clj"}}]}
   :xf            inv-shape
   :gen           gen-rename-args
   :pred          rekeyed-no-stale?
   :property-type :pred-fn
   :num-tests     200
   :mutations
   [["no-rekey"     (fn [action patch* ctx]
                      (invert/invert-with-state
                       patch* (dissoc (invert/state-for action ctx) :rekey)))]
    ["drop-bodies"  (fn [action patch* ctx]
                      (invert/invert-with-state
                       patch* (assoc (invert/state-for action ctx) :bodies {})))]
    ["echo-forward" (fn [_ patch* _] (r/ok {:patch patch*}))]]})

;; ---------------------------------------------------------------------------
;; Property: the def inverse round-trips the OLD body under the NEW qn
;; ---------------------------------------------------------------------------

(defspec rename-inverse-restores-old-body-under-new-qn 200
  (prop/for-all [ns-seg (gen/elements ["a.b" "x.y.z" "core"])
                 old-nm (gen/elements ["foo" "old" "thing"])
                 new-nm (gen/elements ["bar" "renamed" "fresh"])
                 body   (gen/elements ["1" "(+ 1 2)" "[:k]"])]
    (let [old-qn   (str ns-seg "/" old-nm)
          new-qn   (str ns-seg "/" new-nm)
          old-body (str "(defn " old-nm " [] " body ")")
          action   (rename-action old-qn new-nm)
          fwd      (rf old-qn (str "(defn " new-nm " [] " body ")"))
          ctx      {:source {old-qn old-body} :file-of {old-qn (str ns-seg ".clj")}}
          res      (invert/inverse-for action fwd ctx)
          ops      (when (r/ok? res) (patch/flatten-patch (:patch (:ok res))))
          def-inv  (->> ops (filter #(= (:qn %) new-qn)) first)]
      (and (r/ok? res)
           (= 1 (count ops))
           (some? def-inv)
           (= old-body (:new-body def-inv))
           (not (some #(= (:qn %) old-qn) ops))))))

;; ---------------------------------------------------------------------------
;; Units: non-rename actions are NOT re-keyed; requalify edge cases
;; ---------------------------------------------------------------------------

(deftest make-pure-inverse-not-rekeyed
  (testing "non-rename actions keep the inverse keyed by the same qn"
    (let [action {:adt/type :Action :adt/variant :action/make-pure :qn "a.b/foo"}
          fwd    (rf "a.b/foo" "(defn foo [] :pure)")
          ctx    {:source {"a.b/foo" "(defn foo [] (effect))"} :file-of {"a.b/foo" "a/b.clj"}}
          res    (invert/inverse-for action fwd ctx)
          ops    (patch/flatten-patch (:patch (:ok res)))]
      (is (r/ok? res))
      (is (= ["a.b/foo"] (mapv :qn ops)))
      (is (= "(defn foo [] (effect))" (:new-body (first ops)))))))

(deftest requalify-swaps-name-keeps-ns
  (is (= "a.b/bar" (invert/requalify "a.b/foo" "bar")))
  (is (= "x.y.z/new" (invert/requalify "x.y.z/old" "new")))
  (is (= "bar" (invert/requalify "foo" "bar"))
      "unqualified qn -> bare new name"))

;; ---------------------------------------------------------------------------
;; F2c: the semantic inverse of a rename is a reverse-rename Action
;; ---------------------------------------------------------------------------

(deftest inverse-action-of-rename-is-reverse-rename
  (testing "rename old->new inverts to a rename of new-qn back to old-name"
    (let [inv (invert/inverse-action (rename-action "a.b/foo" "bar"))]
      (is (= {:adt/type    :Action
              :adt/variant :action/rename-symbol
              :qn          "a.b/bar"
              :new-name    "foo"}
             inv)
          "the inverse re-lowers against the live new qn, not a frozen body")))
  (testing "nested ns is preserved through the round-trip"
    (is (= {:adt/type :Action :adt/variant :action/rename-symbol
            :qn "x.y.z/new-fn" :new-name "old-fn"}
           (invert/inverse-action (rename-action "x.y.z/old-fn" "new-fn"))))))

(deftest inverse-action-nil-for-non-rename
  (testing "verbs whose only undo is a snapshot patch have no action-inverse"
    (is (nil? (invert/inverse-action
               {:adt/type :Action :adt/variant :action/make-pure :qn "a.b/foo"})))
    (is (nil? (invert/inverse-action
               {:adt/type :Action :adt/variant :action/move-form
                :qn "a.b/foo" :to-file "x/y.clj"})))))
