(ns hive-carto.cartography.handlers.foreign-rename-confidence-test
  "A foreign rename reads the grade its tier puts on a site: what is certain
   is spliced, what is not is named and left alone, and a write waits for the
   caller while a site may be a use. A tier that grades nothing is renamed as
   it always was."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.handlers.foreign-ops :as fo]
            [hive-carto.cartography.handlers.foreign-tx :as ftx]
            [hive-carto.cartography.handlers.foreign-tx-test :as tt]
            [hive-carto.cartography.lang.stub-tier :as stub]))

(def ^:private f "/repo/f.toy")

(def ^:private source "decl one end\n\ndecl one end\n\ndecl one end\n")

(defn- site
  "A site of `one` on `line` of f.toy; ungraded when `grade` is nil."
  [line grade]
  (cond-> {:file "f.toy" :line line :col 6 :end-col 9 :kind (if (= 1 line) :def :use) :text "one"}
    grade (assoc :confidence grade)))

(defn- refs [id sites]
  {:root "/repo" :id id :name "one" :sites sites :errors []})

(defn- graph [& ids] {:nodes (mapv #(hash-map :id %) ids) :edges []})

(defn- rename
  "[decoded answer, workspace] of renaming f/one to uno over `sites`."
  [sites params]
  (let [t  (#'tt/tier :before (graph "f/one") :after (graph "f/uno")
                      :refs {"f/one" (refs "f/one" sites)})
        ws (stub/workspace {f source})]
    (binding [fo/*workspace* ws
              fo/*locate*    (fn [qn _] {:qn qn :file f :line 1 :end-line 1 :tier t})
              ftx/*root-of*  (constantly "/repo")]
      [(-> (ftx/rename-symbol (merge {:qn "f/one" :new-name "uno" :scope "s"} params))
           :text (json/read-str :key-fn keyword))
       ws])))

(def ^:private graded [(site 1 1.0) (site 3 0.5) (site 5 0.1)])

(def ^:private left-by-default
  [{:file f :line 3 :col 6 :confidence 0.5 :verdict "uncertain"}
   {:file f :line 5 :col 6 :confidence 0.1 :verdict "other-binding"}])

(deftest only-the-certain-site-is-planned-and-the-others-are-named
  (let [[out ws] (rename graded {:preview? true})]
    (is (true? (:ok? out)) (pr-str out))
    (is (= {(keyword f) "decl uno end\n\ndecl one end\n\ndecl one end\n"} (:new-content out)))
    (is (= 1 (:sites out)))
    (is (= 0.9 (:min-confidence out)))
    (is (= left-by-default (:left-alone out)))
    (is (empty? @(:writes ws)))))

(deftest a-write-waits-for-the-caller-while-a-site-is-uncertain
  (let [[out ws] (rename graded {})]
    (is (= "uncertain-sites" (:reason out)))
    (is (= left-by-default (:left-alone out)))
    (is (re-find #"/repo/f.toy:3 \(0.5\)" (:error out)))
    (is (empty? @(:writes ws)))
    (is (= source (get @(:files ws) f)))))

(deftest a-stated-threshold-is-the-callers-decision
  (doseq [[threshold content left]
          [[0.9   "decl uno end\n\ndecl one end\n\ndecl one end\n" left-by-default]
           ["0.5" "decl uno end\n\ndecl uno end\n\ndecl one end\n" (subvec left-by-default 1)]]]
    (testing (str "min-confidence " (pr-str threshold))
      (let [[out ws] (rename graded {:min-confidence threshold})]
        (is (true? (:ok? out)) (pr-str out))
        (is (= content (get @(:files ws) f)))
        (is (= left (:left-alone out)))))))

(deftest a-threshold-that-is-no-grade-is-refused
  (doseq [threshold ["high" 1.5 -0.1]]
    (let [[out ws] (rename graded {:min-confidence threshold})]
      (is (= "bad-min-confidence" (:reason out)) (pr-str threshold))
      (is (empty? @(:writes ws))))))

(deftest another-binding-is-named-and-does-not-hold-the-write
  (let [[out ws] (rename [(site 1 1.0) (site 3 0.9) (site 5 0.1)] {})]
    (is (true? (:ok? out)) (pr-str out))
    (is (= "decl uno end\n\ndecl uno end\n\ndecl one end\n" (get @(:files ws) f)))
    (is (= (subvec left-by-default 1) (:left-alone out)))))

(deftest a-site-two-renamed-declarations-report-is-judged-by-its-best-grade
  (let [before {:nodes [{:id "f/I.one"} {:id "f/T.one"}]
                :edges [{:from "f/T.one" :to "f/I.one" :rel :inherits}]}
        after  {:nodes [{:id "f/I.uno"} {:id "f/T.uno"}]
                :edges [{:from "f/T.uno" :to "f/I.uno" :rel :inherits}]}
        t  (#'tt/tier :before before :after after
                      :refs {"f/I.one" (refs "f/I.one" [(site 1 1.0) (site 5 0.2)])
                             "f/T.one" (refs "f/T.one" [(site 1 0.2) (site 3 1.0) (site 5 1.0)])})
        ws (stub/workspace {f source})]
    (binding [fo/*workspace* ws
              fo/*locate*    (fn [qn _] {:qn qn :file f :line 1 :end-line 1 :tier t})
              ftx/*root-of*  (constantly "/repo")]
      (let [out (json/read-str (:text (ftx/rename-symbol {:qn "f/I.one" :new-name "uno" :scope "s"}))
                               :key-fn keyword)]
        (is (true? (:ok? out)) (pr-str out))
        (is (= 3 (:sites out)))
        (is (not (contains? out :left-alone)))
        (is (= "decl uno end\n\ndecl uno end\n\ndecl uno end\n" (get @(:files ws) f)))))))

(deftest one-place-reported-twice-for-one-declaration-is-refused
  (testing "a tier that puts two uses at one place has misplaced one of them"
    (doseq [other [1.0 0.5]]
      (let [[out ws] (rename [(site 1 1.0) (site 3 1.0) (site 3 other)] {})]
        (is (= "site-mismatch" (:reason out)) (pr-str out))
        (is (empty? @(:writes ws)))
        (is (= source (get @(:files ws) f)))))))

;; =============================================================================
;; A tier that sends no :confidence: the whole answer, key for key
;; =============================================================================

(def ^:private ungraded [(site 1 nil) (site 3 nil) (site 5 nil)])

(def ^:private ungraded-answer
  {:command "rename-symbol" :ok? true :mode "foreign-tier" :language "toy"
   :qn "f/one" :new-name "uno" :renamed {:f/one "f/uno"} :follows [] :sites 3
   :files-changed [f]})

(def ^:private all-renamed "decl uno end\n\ndecl uno end\n\ndecl uno end\n")

(deftest an-ungraded-preview-answers-exactly-what-it-did
  (is (= (assoc ungraded-answer :preview? true :new-content {(keyword f) all-renamed})
         (first (rename ungraded {:preview? true})))))

(deftest an-ungraded-write-answers-exactly-what-it-did
  (let [[out ws] (rename ungraded {})]
    (is (= (assoc ungraded-answer
                  :preview? false
                  :check {:ok true :runs [{:gate "toy vet" :ok true}]}
                  :iso {:added [] :removed []}
                  :reindex {:reindexed? true :polyglot {:status "ok"}})
           (dissoc out :journaled? :commit-id :journal-error)))
    (is (= all-renamed (get @(:files ws) f)))))

(deftest an-ungraded-site-reported-twice-is-still-a-mismatch
  (let [[out ws] (rename [(site 1 nil) (site 1 nil)] {})]
    (is (= "site-mismatch" (:reason out)))
    (is (empty? @(:writes ws)))))
