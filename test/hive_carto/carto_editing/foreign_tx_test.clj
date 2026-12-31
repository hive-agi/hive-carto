;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.foreign-tx-test
  "The pure half of a foreign-tier transaction, against the toy tier.

   - ops are normalized from every spelling and refused by name
   - a plan applies bottom-up per file, so an upper op never moves a lower
     op's extent, and two files plan independently
   - a rename is a set of splices, last-first, refused when the tier's site
     is not where it said
   - the isomorphism diff ignores what an op owns and what the caller
     declared, and names everything else"
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.carto-editing.foreign-tx :as tx]
            [hive-carto.cartography.lang.stub-tier :as stub]))

;; =============================================================================
;; Ops
;; =============================================================================

(deftest ops-are-normalized-from-every-spelling
  (is (= {:op :write-form :qn "a/b" :new-body "x"}
         (tx/normalize-op {:op "replace-form" :function "a/b" :body "x"})))
  (is (= {:op :insert-form :qn "a/b" :new-body "x"}
         (tx/normalize-op {:op :insert-form :after "a/b" :new-body "x"})))
  (is (= {:op :delete-form :qn "a/b"}
         (tx/normalize-op {:op ":delete-form" :qn "a/b"}))))

(deftest ops-are-refused-by-name
  (is (= :unknown-op (:reason (tx/validate-ops [{:op :add-require :qn "a/b"}]))))
  (is (= :missing-qn (:reason (tx/validate-ops [{:op :write-form :new-body "x"}]))))
  (is (= :missing-body (:reason (tx/validate-ops [{:op :write-form :qn "a/b"}]))))
  (is (nil? (tx/validate-ops [{:op :delete-form :qn "a/b"}])) "a delete carries no body")
  (is (= :duplicate-target
         (:reason (tx/validate-ops [{:op :write-form :qn "a/b" :new-body "x"}
                                    {:op :delete-form :qn "a/b"}])))))

;; =============================================================================
;; The plan
;; =============================================================================

(def ^:private toy-source
  (str "decl one end\n"
       "\n"
       "decl two end\n"
       "\n"
       "decl three end\n"))

(defn- targets [tier]
  {"f/one"   {:qn "f/one"   :file "/repo/f.toy" :line 1 :end-line 1 :tier tier}
   "f/two"   {:qn "f/two"   :file "/repo/f.toy" :line 3 :end-line 3 :tier tier}
   "f/three" {:qn "f/three" :file "/repo/f.toy" :line 5 :end-line 5 :tier tier}
   "g/one"   {:qn "g/one"   :file "/repo/g.toy" :line 1 :end-line 1 :tier tier}})

(deftest a-plan-applies-bottom-up-so-extents-stay-true
  (let [tier (stub/toy-tier)
        plan (tx/plan-tx [{:op :write-form :qn "f/one" :new-body "decl uno end"}
                          {:op :delete-form :qn "f/two"}
                          {:op :write-form :qn "f/three" :new-body "decl tres end"}]
                         (targets tier)
                         {"/repo/f.toy" toy-source})]
    (is (true? (:ok plan)))
    (is (= (str "decl uno end\n" "\n" "\n" "decl tres end\n") (get-in plan [:files "/repo/f.toy"]))
        "each op landed on the declaration it named, whatever the caller's order")
    (testing "the ops record what happened, in application order"
      (is (= ["f/three" "f/two" "f/one"] (map :qn (:ops plan))))
      (is (= "decl two end" (:deleted-text (second (:ops plan))))))
    (is (true? (:verified? plan)))))

(deftest two-files-plan-independently-and-mixed-tiers-are-refused
  (let [tier (stub/toy-tier)
        plan (tx/plan-tx [{:op :write-form :qn "f/one" :new-body "decl uno end"}
                          {:op :write-form :qn "g/one" :new-body "decl g end"}]
                         (targets tier)
                         {"/repo/f.toy" toy-source "/repo/g.toy" "decl one end\n"})]
    (is (= #{"/repo/f.toy" "/repo/g.toy"} (set (keys (:files plan)))))
    (is (= "decl g end\n" (get-in plan [:files "/repo/g.toy"]))))
  (testing "a transaction is one language"
    (let [ts (assoc-in (targets (stub/toy-tier)) ["g/one" :tier] (stub/edit-only-tier))]
      (is (= :mixed-tiers
             (:reason (tx/plan-tx [{:op :delete-form :qn "f/one"} {:op :delete-form :qn "g/one"}]
                                  ts {"/repo/f.toy" toy-source "/repo/g.toy" "decl one end\n"})))))))

(deftest a-refused-op-refuses-the-plan-and-names-itself
  (let [tier (stub/toy-tier)
        plan (tx/plan-tx [{:op :write-form :qn "f/one" :new-body "decl BAD end"}
                          {:op :delete-form :qn "f/three"}]
                         (targets tier)
                         {"/repo/f.toy" toy-source})]
    (is (= :parse-error (:reason plan)))
    (is (= "f/one" (:qn plan)))))

;; =============================================================================
;; Rename splices
;; =============================================================================

(deftest sites-are-spliced-last-first-and-checked-against-their-text
  (let [content "func Save(x Save) Save {\n\treturn Save(x)\n}\n"
        sites   [{:file "a.go" :line 1 :col 6 :end-col 10 :kind :def :text "Save"}
                 {:file "a.go" :line 1 :col 13 :end-col 17 :kind :use :text "Save"}
                 {:file "a.go" :line 1 :col 19 :end-col 23 :kind :use :text "Save"}
                 {:file "a.go" :line 2 :col 9 :end-col 13 :kind :use :text "Save"}]]
    (is (= "func Store(x Store) Store {\n\treturn Store(x)\n}\n"
           (tx/splice-sites content sites "Store")))
    (testing "a site whose text is elsewhere refuses the file"
      (is (= :site-mismatch
             (:reason (tx/splice-sites content [{:line 1 :col 7 :end-col 11 :text "Save"}] "X")))))
    (testing "the terminating newline is kept, and its absence is kept too"
      (is (= "Store\n" (tx/splice-sites "Save\n" [{:line 1 :col 1 :end-col 5 :text "Save"}] "Store")))
      (is (= "Store" (tx/splice-sites "Save" [{:line 1 :col 1 :end-col 5 :text "Save"}] "Store"))))))

(deftest a-renamed-address-keeps-its-receiver
  (is (= "internal.store/Memory.Put" (tx/renamed-qn "internal.store/Memory.Save" "Put")))
  (is (= "internal.store/NewStore" (tx/renamed-qn "internal.store/NewMemory" "NewStore")))
  (is (= "Save" (tx/short-name "internal.store/Memory.Save")))
  (is (= "NewMemory" (tx/short-name "internal.store/NewMemory"))))

(deftest a-rename-follows-satisfaction-from-the-interface-side-only
  (let [answer {:edges [{:from "s/Memory.Save" :to "s/Store.Save" :rel :inherits}
                        {:from "s/Postgres.Save" :to "s/Store.Save" :rel :inherits}
                        {:from "s/Memory" :to "s/Store" :rel :inherits}]}]
    (is (= {:ids ["s/Store.Save" "s/Memory.Save" "s/Postgres.Save"]
            :follows ["s/Memory.Save" "s/Postgres.Save"]}
           (tx/rename-set "s/Store.Save" answer false))
        "renaming the interface method renames every implementer")
    (is (= :implements-interface-method (:reason (tx/rename-set "s/Memory.Save" answer false)))
        "renaming one implementer alone would break satisfaction")
    (is (= {:ids ["s/Memory.Save"] :follows []} (tx/rename-set "s/Memory.Save" answer true))
        "unless forced")
    (is (= {:ids ["s/NewMemory"] :follows []} (tx/rename-set "s/NewMemory" answer false))
        "a plain function follows nothing")))

;; =============================================================================
;; The isomorphism diff
;; =============================================================================

(defn- answer [nodes edges]
  {:nodes (mapv (fn [id] {:id id}) nodes)
   :edges (mapv (fn [[f t r]] {:from f :to t :rel r}) edges)})

(deftest the-diff-ignores-what-an-op-owns-and-names-the-rest
  (let [before (answer ["a/f" "a/g" "a/h" "a/T" "a/I"]
                       [["a/f" "a/g" :calls] ["a/h" "a/g" :calls] ["a/T" "a/I" :inherits]])]
    (testing "a rewritten declaration may call whatever it likes"
      (let [after (answer ["a/f" "a/g" "a/h" "a/T" "a/I"]
                          [["a/f" "a/h" :calls] ["a/h" "a/g" :calls] ["a/T" "a/I" :inherits]])
            d     (tx/edge-diff before after {:touched #{"a/f"}})]
        (is (true? (:ok d)))
        (is (= [["a/f" "a/h" :calls]] (:added d)))
        (is (= [["a/f" "a/g" :calls]] (:removed d)))))
    (testing "a deleted declaration takes its edges with it"
      (let [after (answer ["a/f" "a/h" "a/T" "a/I"] [["a/T" "a/I" :inherits]])
            d     (tx/edge-diff before after {:deleted #{"a/g"}})]
        (is (true? (:ok d)))
        (is (= 2 (count (:removed d))))))
    (testing "an edge that vanished where no op reaches is a violation"
      (let [after (answer ["a/f" "a/g" "a/h" "a/T" "a/I"]
                          [["a/f" "a/g" :calls] ["a/h" "a/g" :calls]])
            d     (tx/edge-diff before after {:touched #{"a/f"}})]
        (is (false? (:ok d)))
        (is (= [["a/T" "a/I" :inherits]] (:violations d))
            "rewriting f cannot make T stop satisfying I, so someone must say so")
        (is (true? (:ok (tx/edge-diff before after {:touched #{"a/f"}
                                                     :allowed #{["a/T" "a/I"]}})))
            "declared by pair, any relation")
        (is (true? (:ok (tx/edge-diff before after {:touched #{"a/f"}
                                                     :allowed #{["a/T" "a/I" :inherits]}}))))))
    (testing "a new declaration's own edges are its business"
      (let [after (answer ["a/f" "a/g" "a/h" "a/T" "a/I" "a/new"]
                          [["a/f" "a/g" :calls] ["a/h" "a/g" :calls] ["a/T" "a/I" :inherits]
                           ["a/new" "a/g" :calls]])]
        (is (true? (:ok (tx/edge-diff before after {}))))))
    (testing "a rename is a relabelling, not a change"
      (let [after (answer ["a/f" "a/g2" "a/h" "a/T" "a/I"]
                          [["a/f" "a/g2" :calls] ["a/h" "a/g2" :calls] ["a/T" "a/I" :inherits]])
            d     (tx/edge-diff before after {:renamed {"a/g" "a/g2"}})]
        (is (true? (:ok d)))
        (is (empty? (:added d)))
        (is (empty? (:removed d)))))))
