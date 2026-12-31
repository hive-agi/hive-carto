;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.foreign-tx-test
  "The transaction boundary, driven through a recording workspace and a tier
   double that indexes, enumerates references and checks a module.

   What must hold: nothing is written on preview; a failed module check or an
   undeclared graph change ROLLS BACK every file; a clean run reindexes; and
   a rename splices every site the tier names, following satisfaction from
   the interface side."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.handlers.foreign-ops :as fo]
            [hive-carto.cartography.handlers.foreign-tx :as ftx]
            [hive-carto.cartography.lang.ports :as ports]
            [hive-carto.cartography.lang.stub-tier :as stub]
            [hive-test.trifecta :as trifecta]
            [hive-carto.carto-editing.operation-events :as ops]
            [hive.events.observer :as observer]
            [clojure.string :as str]
            [hive-carto.cartography.lang.backend :as backend]))

;; =============================================================================
;; The double
;; =============================================================================

(defrecord TxTier [inner answers refs check]
  ports/ILangDialect
  (language [_] (ports/language inner))
  (claims-extension? [_ e] (ports/claims-extension? inner e))
  ports/ILangRender
  (form-data? [_ v] (ports/form-data? inner v))
  (render-node [_ n] (ports/render-node inner n))
  ports/ILangParse
  (parse-source [_ s] (ports/parse-source inner s))
  ports/ILangEdit
  (declaration-extent [_ s l o] (ports/declaration-extent inner s l o))
  (edit-declaration [_ op s l t o]
    (if (= :delete op)
      ;; The toy tier deletes by replacing with nothing.
      (let [e (ports/declaration-extent inner s l o)]
        (if (:error e)
          e
          (let [lines (vec (clojure.string/split-lines s))
                keep  (concat (subvec lines 0 (dec (:start-line e)))
                              (subvec lines (min (count lines) (inc (:end-line e)))))]
            {:ok true
             :source (str (clojure.string/join "\n" keep) (when (clojure.string/ends-with? s "\n") "\n"))
             :deleted-text (clojure.string/join "\n" (subvec lines (dec (:start-line e)) (:end-line e)))})))
      (ports/edit-declaration inner op s l t o)))
  (verify-source [_ s] (ports/verify-source inner s))
  ports/ILangIndex
  (index-module [_ _ opts]
    (if (:probe? opts) {:available? true} (let [[a & more] @answers] (when more (reset! answers more)) a)))
  ports/ILangRefs
  (refs-of [_ _ id _] (get refs id {:error (str "no refs for " id) :reason :refs-failed}))
  ports/ILangCheck
  (check-module [_ _ files _] (check files)))

(defn- tier
  [& {:keys [before after refs check]
      :or   {check (fn [_] {:ok true :runs [{:gate "toy vet" :ok true}]})}}]
  (->TxTier (stub/toy-tier) (atom [before (or after before)]) (or refs {}) check))

(def ^:private f-source "decl one end\n\ndecl two end\n")
(def ^:private g-source "decl gee end\n")

(defn- targets [t]
  {"f/one" {:qn "f/one" :file "/repo/f.toy" :line 1 :end-line 1 :tier t}
   "f/two" {:qn "f/two" :file "/repo/f.toy" :line 3 :end-line 3 :tier t}
   "g/gee" {:qn "g/gee" :file "/repo/g.toy" :line 1 :end-line 1 :tier t}})

(def ^:private before
  {:nodes [{:id "f/one"} {:id "f/two"} {:id "g/gee"}]
   :edges [{:from "g/gee" :to "f/one" :rel :calls} {:from "f/two" :to "f/one" :rel :calls}]})

(defn- body [result] (json/read-str (:text result) :key-fn keyword))

(defmacro with-tx
  [[t ws] & forms]
  `(binding [fo/*workspace* ~ws
             fo/*locate*    (fn [qn# _#] (get (targets ~t) qn#))
             ftx/*root-of*  (constantly "/repo")]
     ~@forms))

;; =============================================================================
;; refactor-tx
;; =============================================================================

(deftest a-transaction-with-no-foreign-op-falls-through
  (binding [fo/*locate* (fn [_ _] nil) ftx/*root-of* (constantly "/repo")]
    (is (nil? (ftx/refactor-tx {:ops [{:op :write-form :qn "clj.ns/f" :new-body "(defn f [])"}]
                                :scope "s"})))))

(deftest mixed-targets-are-refused
  (let [t (tier :before before)]
    (with-tx [t (stub/workspace {"/repo/f.toy" f-source})]
      (let [out (body (ftx/refactor-tx {:ops [{:op :delete-form :qn "f/one"}
                                              {:op :delete-form :qn "clj.ns/x"}]
                                        :scope "s"}))]
        (is (re-find #"one language" (:error out)))))))

(deftest preview-writes-nothing
  (let [t  (tier :before before)
        ws (stub/workspace {"/repo/f.toy" f-source})]
    (with-tx [t ws]
      (let [out (body (ftx/refactor-tx {:ops [{:op :write-form :qn "f/one" :new-body "decl uno end"}]
                                        :scope "s" :preview? true}))]
        (is (true? (:preview? out)))
        (is (= "decl uno end\n\ndecl two end\n" (get (:new-content out) (keyword "/repo/f.toy"))))
        (is (empty? @(:writes ws)))
        (is (empty? @(:reindexes ws)))))))

(deftest a-clean-transaction-writes-checks-diffs-and-reindexes
  (let [after {:nodes [{:id "f/one"} {:id "f/two"} {:id "g/gee"}]
               :edges [{:from "g/gee" :to "f/one" :rel :calls}
                       {:from "f/two" :to "g/gee" :rel :calls}]}
        checked (atom nil)
        t  (tier :before before :after after
                 :check (fn [files] (reset! checked (vec files))
                          {:ok true :runs [{:gate "toy vet" :ok true} {:gate "toy build" :ok true}]}))
        ws (stub/workspace {"/repo/f.toy" f-source "/repo/g.toy" g-source})]
    (with-tx [t ws]
      (let [out (body (ftx/refactor-tx {:ops [{:op :write-form :qn "f/two" :new-body "decl dos end"}
                                              {:op :write-form :qn "g/gee" :new-body "decl gg end"}]
                                        :scope "s"}))]
        (is (true? (:ok? out)) (pr-str out))
        (is (= "decl one end\n\ndecl dos end\n" (get @(:files ws) "/repo/f.toy")))
        (is (= "decl gg end\n" (get @(:files ws) "/repo/g.toy")))
        (is (= #{"/repo/f.toy" "/repo/g.toy"} (set @checked)) "the module check saw every written file")
        (is (= 2 (count (:runs (:check out)))))
        (testing "the rewritten declaration's new callee is its own business"
          (is (= [["f/two" "g/gee" "calls"]] (get-in out [:iso :added])))
          (is (= [["f/two" "f/one" "calls"]] (get-in out [:iso :removed]))))
        (is (= ["s"] @(:reindexes ws)))))))

(defn- facts-of
  "Run THUNK with an observer collecting every `:carto/operation-*` fact, and
   answer those facts in delivery order."
  [thunk]
  (let [sink   (atom [])
        before (observer/observers)]
    (try
      (observer/clear-observers!)
      (observer/register-observer!
       (observer/on-events ::foreign-tx-facts
                           #{ops/planned-event ops/started-event ops/stage-event
                             ops/completed-event ops/failed-event ops/rolled-back-event}
                           (fn [context] (swap! sink conj (get-in context [:coeffects :event])))))
      (thunk)
      @sink
      (finally
        (observer/clear-observers!)
        (run! observer/register-observer! (vals before))))))

(deftest a-committed-transaction-emits-the-operation-lifecycle
  (let [t  (tier :before before :after before)
        ws (stub/workspace {"/repo/f.toy" f-source})
        facts (facts-of
               #(with-tx [t ws]
                  (ftx/refactor-tx {:ops [{:op :write-form :qn "f/two" :new-body "decl dos end"}]
                                    :scope "s"})))
        events (mapv first facts)
        completed (second (last facts))]
    (is (= [ops/started-event ops/stage-event ops/completed-event] events))
    (is (= 1 (count (set (map (comp :correlation/id second) facts)))) "one correlation id for the transaction")
    (is (= :verify (:stage (second (second facts)))))
    (is (= ["/repo/f.toy"] (:paths completed)))
    (is (= ["f/two"] (:forms completed)))
    (is (str/includes? (:diff completed) "+decl dos end"))
    (is (str/includes? (:diff completed) "-decl two end"))
    (is (= :passed (get-in completed [:verification :status])))
    (is (= ["toy vet" "iso"] (map :id (get-in completed [:verification :checks]))))
    (is (= {:added [] :removed []} (select-keys (:iso completed) [:added :removed])))))

(deftest a-preview-emits-only-the-planned-fact
  (let [t  (tier :before before)
        ws (stub/workspace {"/repo/f.toy" f-source})
        facts (facts-of
               #(with-tx [t ws]
                  (ftx/refactor-tx {:ops [{:op :write-form :qn "f/one" :new-body "decl uno end"}]
                                    :scope "s" :preview? true})))]
    (is (= [ops/planned-event] (mapv first facts)))
    (is (true? (:preview? (second (first facts)))))
    (is (= ["f/one"] (:forms (second (first facts)))))
    (is (= [{:op :write-form :qn "f/one" :file "/repo/f.toy"}]
           (mapv #(select-keys % [:op :qn :file]) (:ops (second (first facts))))))))

(deftest a-failed-module-check-emits-failed-then-rolled-back
  (let [t  (tier :before before
                 :check (fn [_] {:ok false :runs [{:gate "toy vet" :ok true}
                                                  {:gate "toy build" :ok false :output "undefined: two"}]}))
        ws (stub/workspace {"/repo/f.toy" f-source})
        facts (facts-of
               #(with-tx [t ws]
                  (ftx/refactor-tx {:ops [{:op :delete-form :qn "f/two"}] :scope "s"})))
        failed (second (nth facts 2))]
    (is (= [ops/started-event ops/stage-event ops/failed-event ops/rolled-back-event]
           (mapv first facts)))
    (is (= :check (:gate failed)))
    (is (= [{:id "toy vet" :status :passed} {:id "toy build" :status :failed}]
           (get-in failed [:verification :checks])))
    (is (nil? (:diff failed)) "rolled back, so no change survives")))

(defn raced-write-contract
  "Race the first or second file after planning but before commit; never restore the racer's bytes."
  [race-second?]
  (let [t (tier :before before)
        ws (stub/workspace {"/repo/f.toy" f-source "/repo/g.toy" g-source})
        raced-file (if race-second? "/repo/g.toy" "/repo/f.toy")
        raced-content "decl racer end\n"]
    ;; commit! indexes after plan-tx but before write-all!: this watch models
    ;; another writer landing precisely in that interval, without mocking ports.
    (add-watch (:answers t) :race
               (fn [_ _ _ _]
                 (remove-watch (:answers t) :race)
                 (swap! (:files ws) assoc raced-file raced-content)))
    (with-tx [t ws]
      (let [out (body (ftx/refactor-tx
                       {:ops [{:op :write-form :qn "f/one" :new-body "decl uno end"}
                              {:op :write-form :qn "g/gee" :new-body "decl gg end"}]
                        :scope "s"}))]
        {:reason (:reason out)
         :rolled-back? (:rolled-back? out)
         :raced-intact? (= raced-content (get @(:files ws) raced-file))
         :other-intact? (= (if race-second? f-source g-source)
                           (get @(:files ws) (if race-second? "/repo/f.toy" "/repo/g.toy")))
         :writes @(:writes ws)
         :reindexes @(:reindexes ws)}))))

(trifecta/deftrifecta raced-foreign-transaction
  hive-carto.cartography.handlers.foreign-tx-test/raced-write-contract
  {:cases {:first false :after-first true}
   :golden-path "test/golden/cartography/foreign_tx_hash_guard.edn"
   :gen (clojure.test.check.generators/elements [false true])
   :pred (fn [{:keys [reason raced-intact? other-intact? reindexes]}]
           (and (= "changed-after-read" reason)
                raced-intact? other-intact? (empty? reindexes)))
   :property-type :pred
   :num-tests 20
   :mutations [["unguarded-overwrite"
                (fn [_] {:reason nil :raced-intact? false :other-intact? true :reindexes []})]
               ["rollback-raced-file"
                (fn [_] {:reason "changed-after-read" :raced-intact? false :other-intact? true :reindexes []})]]})

(deftest a-failed-module-check-rolls-back-and-quotes-the-gate
  (let [t  (tier :before before
                 :check (fn [_] {:ok false :runs [{:gate "toy vet" :ok true}
                                                  {:gate "toy build" :ok false :output "undefined: two"}]}))
        ws (stub/workspace {"/repo/f.toy" f-source})]
    (with-tx [t ws]
      (let [out (body (ftx/refactor-tx {:ops [{:op :delete-form :qn "f/two"}] :scope "s"}))]
        (is (false? (:ok? out)))
        (is (true? (:rolled-back? out)))
        (is (= "check" (:gate out)))
        (is (re-find #"toy build" (:error out)))
        (is (= f-source (get @(:files ws) "/repo/f.toy")) "the original content is back")
        (is (= ["/repo/f.toy" "/repo/f.toy"] @(:writes ws)) "written once, restored once")
        (is (empty? @(:reindexes ws)))))))

(deftest an-undeclared-graph-change-rolls-back-and-names-it
  (let [after {:nodes [{:id "f/one"} {:id "f/two"} {:id "g/gee"}]
               :edges [{:from "f/two" :to "f/one" :rel :calls}]}   ; g/gee -> f/one vanished
        t  (tier :before before :after after)
        ws (stub/workspace {"/repo/f.toy" f-source})]
    (with-tx [t ws]
      (let [out (body (ftx/refactor-tx {:ops [{:op :write-form :qn "f/one" :new-body "decl uno end"}]
                                        :scope "s"}))]
        (is (false? (:ok? out)))
        (is (= "iso" (:gate out)))
        (is (= [["g/gee" "f/one" "calls"]] (:violations out)))
        (is (= f-source (get @(:files ws) "/repo/f.toy")))))
    (testing "declared, the same change is accepted"
      (let [t  (tier :before before :after after)
            ws (stub/workspace {"/repo/f.toy" f-source})]
        (with-tx [t ws]
          (let [out (body (ftx/refactor-tx {:ops [{:op :write-form :qn "f/one" :new-body "decl uno end"}]
                                            :scope "s"
                                            :allowed-removed-edges [{:from "g/gee" :to "f/one"}]}))]
            (is (true? (:ok? out)) (pr-str out))))))))

(deftest a-tier-without-gates-reports-them-skipped
  (let [t  (->TxTier (stub/toy-tier) (atom [{:error "no index" :reason :entry-absent}]) {}
                     (fn [_] {:error "no check" :reason :entry-absent}))
        ws (stub/workspace {"/repo/f.toy" f-source})]
    (with-tx [t ws]
      (let [out (body (ftx/refactor-tx {:ops [{:op :delete-form :qn "f/two"}] :scope "s"}))]
        (is (true? (:ok? out)) (pr-str out))
        (is (= "no-check-entry" (get-in out [:check :skipped])))
        (is (= "no-index-before" (get-in out [:iso :skipped])))))))

;; =============================================================================
;; rename-symbol
;; =============================================================================

(def ^:private rename-before
  {:nodes [{:id "f/one"} {:id "f/two"} {:id "g/gee"}]
   :edges [{:from "g/gee" :to "f/one" :rel :calls}]})

(def ^:private rename-after
  {:nodes [{:id "f/uno"} {:id "f/two"} {:id "g/gee"}]
   :edges [{:from "g/gee" :to "f/uno" :rel :calls}]})

(def ^:private one-refs
  {"f/one" {:root "/repo" :id "f/one" :name "one"
            :sites [{:file "f.toy" :line 1 :col 6 :end-col 9 :kind :def :text "one"}
                    {:file "g.toy" :line 1 :col 6 :end-col 9 :kind :use :text "one"}]
            :errors []}})

(deftest a-rename-splices-every-site-the-tier-names
  (let [t  (tier :before rename-before :after rename-after :refs one-refs)
        ws (stub/workspace {"/repo/f.toy" f-source "/repo/g.toy" "decl one end\n"})]
    (with-tx [t ws]
      (let [out (body (ftx/rename-symbol {:qn "f/one" :new-name "uno" :scope "s"}))]
        (is (true? (:ok? out)) (pr-str out))
        (is (= {:f/one "f/uno"} (:renamed out)))
        (is (= 2 (:sites out)))
        (is (= "decl uno end\n\ndecl two end\n" (get @(:files ws) "/repo/f.toy")))
        (is (= "decl uno end\n" (get @(:files ws) "/repo/g.toy")))
        (is (empty? (get-in out [:iso :added])) "a relabelling is not a change")
        (is (= ["s"] @(:reindexes ws)))))))

(deftest a-rename-is-observable-too
  (let [t  (tier :before rename-before :after rename-after :refs one-refs)
        ws (stub/workspace {"/repo/f.toy" f-source "/repo/g.toy" "decl one end\n"})
        facts (facts-of
               #(with-tx [t ws]
                  (ftx/rename-symbol {:qn "f/one" :new-name "uno" :scope "s"})))
        completed (second (last facts))]
    (is (= [ops/started-event ops/stage-event ops/completed-event] (mapv first facts)))
    (is (= ["/repo/f.toy" "/repo/g.toy"] (:paths completed)))
    (is (= ["f/one"] (:forms completed)))
    (is (= 2 (count (:file-deltas completed))))))

(deftest a-rename-is-refused-by-name-and-previewed-without-writing
  (let [t  (tier :before rename-before :refs one-refs)
        ws (stub/workspace {"/repo/f.toy" f-source "/repo/g.toy" "decl one end\n"})]
    (with-tx [t ws]
      (is (re-find #"not an identifier"
                   (:error (body (ftx/rename-symbol {:qn "f/one" :new-name "1x" :scope "s"})))))
      (let [out (body (ftx/rename-symbol {:qn "f/one" :new-name "uno" :scope "s" :preview? true}))]
        (is (true? (:preview? out)))
        (is (= ["/repo/f.toy" "/repo/g.toy"] (sort (:files-changed out))))
        (is (empty? @(:writes ws))))
      (is (nil? (ftx/rename-symbol {:qn "clj.ns/x" :new-name "y" :scope "s"}))
          "a qn no tier owns falls through"))))

(deftest a-rename-on-a-read-only-backend-is-refused-naming-both
  (let [t  (tier :before rename-before :refs one-refs)
        ws (stub/workspace {"/repo/f.toy" f-source "/repo/g.toy" "decl one end\n"})]
    (backend/register! {:id (ports/language t) :name "toy"
                        :capabilities {:read? true :resolve? true :write? false}
                        :ctor stub/toy-tier})
    (try
      (with-tx [t ws]
        (doseq [preview? [false true]]
          (let [out (body (ftx/rename-symbol {:qn "f/one" :new-name "uno" :scope "s"
                                              :preview? preview?}))]
            (is (= "capability-missing" (:reason out)) (pr-str out))
            (is (str/includes? (:error out) ":write?") "names the missing capability")
            (is (str/includes? (:error out) (pr-str (ports/language t))) "names the backend")
            (is (nil? (:new-content out)))))
        (is (empty? @(:writes ws)) "nothing written")
        (is (empty? @(:reindexes ws)) "nothing reindexed"))
      (finally (backend/unregister! (ports/language t))))))

(deftest a-rename-follows-satisfaction-from-the-interface-side
  (let [iface-before {:nodes [{:id "s/Store.Save"} {:id "s/Memory.Save"}]
                      :edges [{:from "s/Memory.Save" :to "s/Store.Save" :rel :inherits}]}
        iface-after  {:nodes [{:id "s/Store.Put"} {:id "s/Memory.Put"}]
                      :edges [{:from "s/Memory.Put" :to "s/Store.Put" :rel :inherits}]}
        refs {"s/Store.Save"  {:root "/repo" :id "s/Store.Save" :name "Save"
                               :sites [{:file "s.toy" :line 1 :col 6 :end-col 10 :kind :def :text "Save"}]
                               :errors []}
              "s/Memory.Save" {:root "/repo" :id "s/Memory.Save" :name "Save"
                               :sites [{:file "s.toy" :line 3 :col 6 :end-col 10 :kind :def :text "Save"}]
                               :errors []}}
        t (tier :before iface-before :after iface-after :refs refs)]
    (binding [fo/*workspace* (stub/workspace {"/repo/s.toy" "decl Save end\n\ndecl Save end\n"})
              fo/*locate*    (fn [qn _] (when (#{"s/Store.Save" "s/Memory.Save"} qn)
                                          {:qn qn :file "/repo/s.toy" :line 1 :end-line 1 :tier t}))
              ftx/*root-of*  (constantly "/repo")]
      (testing "the interface method carries its implementers"
        (let [out (body (ftx/rename-symbol {:qn "s/Store.Save" :new-name "Put" :scope "s"}))]
          (is (true? (:ok? out)) (pr-str out))
          (is (= ["s/Memory.Save"] (:follows out)))
          (is (= {:s/Store.Save "s/Store.Put" :s/Memory.Save "s/Memory.Put"} (:renamed out)))
          (is (= "decl Put end\n\ndecl Put end\n" (get @(:files fo/*workspace*) "/repo/s.toy")))))
      (testing "an implementer alone is refused, unless forced"
        (let [t2 (tier :before iface-before :refs refs)]
          (binding [fo/*locate* (fn [qn _] {:qn qn :file "/repo/s.toy" :line 3 :end-line 3 :tier t2})]
            (is (= "implements-interface-method"
                   (:reason (body (ftx/rename-symbol {:qn "s/Memory.Save" :new-name "Put" :scope "s"})))))))))))
