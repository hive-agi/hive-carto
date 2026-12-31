;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.undo-test
  "Facets for the ActionLog traversal verbs.

   Every verb is effectful (store + filesystem). The ports are the store's own
   in-memory datahike adapter and a temp directory; commits are made through
   `commit!` with hand-built verdicts (no live carto KG). The golden pins the
   Result each verb answers over one linear history, with the file contents
   after every step, so a verb that answers the wrong arm or leaves the file
   wrong is caught."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [hive-dsl.result :as r]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.artisan.action-algebra.commit :as commit]
            [hive-carto.artisan.action-algebra.store :as store]
            [hive-carto.artisan.action-algebra.undo :as undo]
            [hive-carto.carto-editing.patch :as patch]))

(use-fixtures :each
  (fn [t]
    (store/reset-for-test!)
    (store/set-db-path! (store/make-mem-config (str (java.util.UUID/randomUUID))))
    (store/ensure-conn!)
    (try (t) (finally (store/reset-for-test!)))))

(defn- tmp-file [content]
  (let [dir (java.io.File. (System/getProperty "java.io.tmpdir")
                           (str "aa-undo-" (java.util.UUID/randomUUID)))]
    (.mkdirs dir)
    (let [f (java.io.File. dir "foo.clj")]
      (spit f content)
      (.getPath f))))

(defn- rf [file body]
  (patch/carto-patch :patch/replace-form {:qn "foo/g" :file file :new-body body}))

(defn- commit-body!
  "Commit a replace of foo/g from body `from` to body `to`; return the id."
  [file from to]
  (get-in (commit/commit! {:patch (rf file to) :inverse (rf file from) :law {:ok? true}
                           :action {:adt/type :Action :adt/variant :action/make-pure :qn "foo/g"}
                           :conformal-delta {}}
                          {:file-of {"foo/g" file}})
          [:ok :commit-id]))

(defn- shape
  "Result projected to its arm and the stable keys (ids replaced by labels)."
  [labels res]
  (let [lbl #(get labels % %)]
    (if (r/ok? res)
      {:ok (-> (:ok res)
               (select-keys [:head :undone :redone :via :noop :reverted])
               (update-vals #(if (sequential? %) (mapv lbl %) (lbl %))))}
      {:error (:error res)})))

(deftest-golden linear-history-traversal
  "test/golden/action-algebra/undo-linear-history.edn"
  (let [f    (tmp-file "(ns foo)\n\n(defn g [] 1)\n")
        g    #(re-find #"\(defn g \[\] \d\)" (slurp f))
        c1   (commit-body! f "(defn g [] 1)" "(defn g [] 2)")
        c2   (commit-body! f "(defn g [] 2)" "(defn g [] 3)")
        lbl  {c1 :c1 c2 :c2}
        ctx  {}
        step (fn [label res] [label (shape lbl res) (g)])]
    ;; A vector, so the steps run (and are recorded) in order.
    [(step :undo (undo/undo ctx))
     [:branches (let [b (undo/redo-branches ctx)]
                  {:head     (lbl (get-in b [:ok :head]))
                   :branches (mapv (comp lbl :commit/id) (get-in b [:ok :branches]))})]
     (step :redo-to-unknown (undo/redo-to "no-such" ctx))
     (step :redo (undo/redo ctx))
     (step :redo-nothing (undo/redo ctx))
     (step :undo-to-c1 (undo/undo-to c1 ctx))
     (step :checkout-c2 (undo/checkout c2 ctx))
     (step :checkout-same (undo/checkout c2 ctx))
     (step :checkout-unknown (undo/checkout "no-such" ctx))
     (step :revert-unknown (undo/revert "no-such" ctx))
     (let [[l s file] (step :revert-c2 (undo/revert c2 ctx))]
       ;; the revert-commit id is a fresh UUID: drop it
       [l (update s :ok dissoc :head) file])]))

(deftest empty-log-has-nothing-to-undo-or-redo
  (is (= :nothing-to-undo (:error (undo/undo {}))))
  (is (= :nothing-to-redo (:error (undo/redo {}))))
  (is (= :nothing-to-undo (:error (undo/undo-to "x" {}))))
  (is (= {:head nil :branches []} (:ok (undo/redo-branches {})))))
