(ns hive-carto.carto-editing.edit-outcome-test
  "The pure edit-outcome layer: projecting a write x index outcome into answer
   fields, deciding a post-write pass, and answering from a call receipt."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.test.check.generators :as gen]
            [hive-dsl.result :as r]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.carto-editing.edit-outcome :as outcome]
            [malli.core :as m]
            [malli.generator :as mg]
            [malli.instrument :as mi]))

;; Every call below runs through the namespace's m/=> contracts (EditOutcome
;; in, ProjectedOutcome out, ...): a broken contract throws, it never passes.
(use-fixtures
  :each
  (fn [run]
    (let [filters {:filters [(mi/-filter-ns 'hive-carto.carto-editing.edit-outcome)]}]
      (mi/instrument! filters)
      (try (run) (finally (mi/unstrument! filters))))))

;; The production fns, held so a mutant can delegate to them.
(def ^:private real-project outcome/project)
(def ^:private real-verdict outcome/post-write-verdict)
(def ^:private real-receipt-answer outcome/receipt-answer)

(def ^:private outcomes
  {:indexed {:write {:write :applied} :index {:reindex :indexed}}
   :pending {:write {:write :applied} :index {:reindex :pending}}
   :error {:write {:write :applied}
           :index {:reindex :error :reason "index lane busy"}}
   :not-applied {:write {:write :not-applied} :index {:reindex :not-attempted}}})

(deftrifecta project-outcome outcome/project
  {:golden-path "test/golden/hive-carto/edit-outcome.edn"
   :cases (assoc outcomes
            :non-string-reason {:write {:write :applied}
                                :index {:reindex :error :reason {:cause :offline}}}
            :applied-unjournaled {:write {:write :applied-unjournaled}
                                  :index {:reindex :not-attempted}
                                  :file "/src/a.clj"}
            :sync-hint {:write {:write :applied}
                        :index {:reindex :error :reason "reindex threw: boom"}
                        :file "/src/a.clj" :scope "acme"}
            :pending-hint {:write {:write :applied}
                           :index {:reindex :pending :reason "reindex deadline 5 ms exceeded"}
                           :file "/src/a.clj" :scope "acme" :commit-id "c1"})
   :gen (mg/generator outcome/EditOutcome)
   :num-tests 100
   :pred (fn [answer]
           (and (m/validate outcome/ProjectedOutcome answer)
                (or (not (:ok? answer)) (:applied? answer))
                (or (not (:reindexed? answer)) (:ok? answer))
                (= (and (:applied? answer) (not (:ok? answer)))
                   (= :applied-unjournaled (:write-outcome answer)))
                (or (not (:applied? answer)) (:reindexed? answer)
                    (string? (:next answer)))))
   :mutations [["lie-on-pending" (fn [_] {:applied? false :reindexed? false :ok? false})]
               ["index-is-write" (fn [_] {:applied? true :reindexed? true :ok? true})]
               ["unjournaled-is-ok"
                (fn [o] (cond-> (real-project o)
                          (= :applied-unjournaled (get-in o [:write :write]))
                          (assoc :ok? true)))]
               ["sync-by-file"
                (fn [o] (cond-> (real-project o)
                          (= :applied (get-in o [:write :write]))
                          (assoc :next (str "run carto sync :file " (:file o)))))]]})

(deftest pending-index-does-not-retract-a-landed-write
  (let [answer (outcome/project (assoc (:pending outcomes) :file "/tmp/f" :scope "acme"))]
    (is (true? (:applied? answer)))
    (is (true? (:ok? answer)))
    (is (false? (:reindexed? answer)))
    (is (true? (:reindex-pending answer)))
    (testing "the hint says the running reindex settles on its own, never a second sync"
      (is (str/includes? (:next answer) "do not retry; the reindex of scope acme is still running"))
      (is (not (str/includes? (:next answer) "; run carto sync")))
      (is (not (str/includes? (:next answer) ":file"))))))

(def ^:private verdict-cases
  {:both-done               [(r/ok {:ok? true}) (r/ok {:snippets 1})]
   :index-failed            [(r/ok {:ok? false :error "offline"}) (r/ok {:snippets 1})]
   :index-threw             [(r/err :post-write/index-failed {:message "boom"}) (r/ok {:snippets 1})]
   :reprojection-incomplete [(r/ok {:ok? true}) (r/ok nil)]
   :reprojection-threw      [(r/ok {:ok? true})
                             (r/err :post-write/reprojection-failed {:message "scan exploded"})]
   :reprojection-reported-errors [(r/ok {:ok? true})
                                  (r/ok {:snippets 0 :edges 0 :errors ["lsp down"]
                                         :needs-rescan true})]
   :reprojection-needs-rescan [(r/ok {:ok? true}) (r/ok {:snippets 1 :errors [] :needs-rescan true})]
   :reprojection-superseded [(r/ok {:ok? true})
                             (r/ok {:snippets 1 :errors [] :superseded ["/src/a.clj"]})]
   :both-failed             [(r/ok {:ok? false}) (r/ok nil)]})

(deftrifecta pass-verdict outcome/post-write-verdict
  {:golden-path "test/golden/hive-carto/post-write-verdict.edn"
   :apply? true
   :cases verdict-cases
   :gen (gen/tuple
         (gen/one-of [(gen/fmap r/ok (gen/hash-map :ok? gen/boolean :error gen/string-alphanumeric))
                      (gen/fmap #(r/err :post-write/index-failed {:message %}) gen/string-alphanumeric)
                      gen/any-printable-equatable])
         (gen/one-of [(gen/fmap r/ok gen/any-printable-equatable)
                      (gen/fmap #(r/err :post-write/reprojection-failed {:message %})
                                gen/string-alphanumeric)
                      (gen/return nil)]))
   :num-tests 100
   :pred (fn [verdict]
           (and (m/validate outcome/PassVerdict verdict)
                (or (:clear-owed? verdict)
                    (= :error (get-in verdict [:outcome :reindex])))))
   :mutations [["always-indexed" (fn [_ _] {:outcome {:reindex :indexed} :clear-owed? true})]
               ["clear-on-index-success" (fn [index reprojection]
                                           (assoc (real-verdict index reprojection)
                                                  :clear-owed? (r/ok? index)))]
               ["never-clear" (fn [index reprojection]
                                (assoc (real-verdict index reprojection) :clear-owed? false))]
               ["clear-on-truthy" (fn [index reprojection]
                                    (assoc (real-verdict index reprojection)
                                           :clear-owed? (boolean (and (r/ok? reprojection)
                                                                      (:ok reprojection)))))]]})

(deftest a-reprojection-reporting-errors-keeps-the-commit-owed
  ;; Fails on 60b88d7: scan-files!'s truthy {:errors [...] :needs-rescan true}
  ;; counted as success, cleared the marker and answered indexed.
  (let [verdict (outcome/post-write-verdict
                 (r/ok {:ok? true})
                 (r/ok {:snippets 0 :edges 0 :errors ["lsp down"] :needs-rescan true}))]
    (is (false? (:clear-owed? verdict)))
    (is (= :error (get-in verdict [:outcome :reindex])))
    (is (false? (:reindexed? (outcome/project {:write {:write :applied}
                                               :index (:outcome verdict)}))))))

(deftest only-a-completed-reprojection-may-clear-the-marker
  (testing "the index alone succeeding is not the owed work"
    (is (false? (:clear-owed? (outcome/post-write-verdict (r/ok {:ok? true}) (r/ok nil))))))
  (testing "the re-projection succeeding clears it even when the index failed"
    (let [verdict (outcome/post-write-verdict (r/ok {:ok? false :error "offline"})
                                              (r/ok {:snippets 1}))]
      (is (true? (:clear-owed? verdict)))
      (is (= {:reindex :error :reason "offline"} (:outcome verdict))))))

(deftest a-pass-that-reports-its-search-answers-it-as-index-evidence
  (let [searched [{:scope "acme" :indexed? false :reason :unresolvable-scope}
                  {:scope "/tmp/acme-wt" :indexed? true}]
        answer   {:ok? true :forms-indexed 2 :searched searched}]
    (testing "both legs followed the write: the evidence says valid"
      (let [{:keys [outcome]} (outcome/post-write-verdict (r/ok answer) (r/ok {}))
            projected        (outcome/project {:write {:write :applied} :index outcome})]
        (is (= {:valid? true :forms-indexed 2 :searched searched} (:evidence outcome)))
        (is (= (:evidence outcome) (:index-evidence projected)))
        (is (nil? (:next projected)))))
    (testing "a failed re-projection makes the same search invalid"
      (let [{:keys [outcome]} (outcome/post-write-verdict (r/ok answer) (r/ok {:needs-rescan true}))]
        (is (false? (get-in outcome [:evidence :valid?])))
        (is (= :error (:reindex outcome)))))
    (testing "an index answer that reports nothing it searched carries no evidence"
      (is (nil? (:evidence (:outcome (outcome/post-write-verdict (r/ok {:ok? true}) (r/ok {})))))))))

(deftest a-pending-index-names-where-it-settles-not-a-second-sync
  (let [pending (outcome/project {:write     {:write :applied}
                                  :index     {:reindex :pending :reason "deadline"}
                                  :file      "/w/a.go" :scope "acme@feat~x"
                                  :commit-id "c-1"})
        failed  (outcome/project {:write {:write :applied}
                                  :index {:reindex :error :reason "boom"}
                                  :file  "/w/a.go" :scope "acme@feat~x"})]
    (testing "a running reindex is not re-run"
      (is (not (re-find #"; run carto sync" (:next pending))))
      (is (re-find #"do not run carto sync" (:next pending)))
      (is (re-find #"carto-editing-status" (:next pending)))
      (is (re-find #"commit-id c-1" (:next pending))))
    (testing "an index that failed still names the sync that repairs it"
      (is (re-find #"run carto sync scope=acme@feat~x paths=\[/w/a.go\]" (:next failed))))))

(def ^:private landed
  {:command "raw-splice" :applied? true :journaled? true :commit-id "c1"
   :file "/src/a.clj" :scope "acme"})

(def ^:private receipt-cases
  {:journaled-pending   ["raw-splice" landed "raw-splice timed out"]
   :journaled-settled   ["raw-splice" (assoc landed :index-outcome {:reindex :indexed})
                         "raw-splice timed out"]
   :applied-unjournaled ["raw-splice"
                         {:command "raw-splice" :ok? false :applied? true :journaled? false
                          :write-outcome :applied-unjournaled :file "/src/a.clj"
                          :error "Raw splice could not be journaled and rollback failed; check the file before retrying"}
                         "raw-splice timed out"]
   :receipt-says-applied ["raw-splice" {:command "raw-splice" :applied? true :file "/src/a.clj"}
                          "raw-splice failed: boom"]
   :refused             ["raw-splice"
                         {:command "raw-splice" :ok? false :applied? false :file "/src/a.clj"
                          :error "carto write refused: /src/a.clj changed since the splice was planned. Re-read it and plan again."}
                         "raw-splice timed out"]
   :no-receipt          ["raw-splice" nil "raw-splice timed out"]})

(deftrifecta receipt-answer-outcome outcome/receipt-answer
  {:golden-path "test/golden/hive-carto/receipt-answer.edn"
   :apply? true
   :cases receipt-cases
   :gen (gen/tuple
         (gen/return "raw-splice")
         (gen/one-of [(gen/return nil)
                      (gen/let [applied?   (gen/elements [true false nil])
                                journaled? (gen/elements [true false nil])
                                file       gen/string-alphanumeric
                                index      (mg/generator outcome/ReindexOutcome)]
                        (cond-> {:command "raw-splice" :applied? applied? :file file}
                          (some? journaled?) (assoc :journaled? journaled?)
                          journaled? (assoc :index-outcome index)))])
         gen/string-alphanumeric)
   :num-tests 100
   :pred (fn [answer]
           (and (map? answer)
                (not (contains? answer :index-outcome))
                (boolean? (:ok? answer))
                (or (not (:ok? answer)) (true? (:journaled? answer)))))
   :mutations [["leak-index-outcome"
                (fn [command receipt error]
                  (merge (real-receipt-answer command receipt error)
                         (select-keys receipt [:index-outcome])))]
               ["unjournaled-as-applied"
                (fn [command receipt error]
                  (cond-> (real-receipt-answer command receipt error)
                    (and receipt (not (:journaled? receipt)) (true? (:applied? receipt)))
                    (assoc :ok? true :write-outcome :applied)))]
               ["unknown-as-not-applied"
                (fn [command receipt error]
                  (if (nil? receipt)
                    {:command command :ok? false :applied? false}
                    (real-receipt-answer command receipt error)))]]})
