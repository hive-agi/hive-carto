(ns hive-carto.cartography.handlers.raw-splice-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as r]
            [hive-test.isolation :as iso]
            [hive-carto.artisan.action-algebra.store :as store]
            [hive-carto.artisan.action-algebra.undo :as undo]
            [hive-carto.cartography.handlers.raw-splice :as raw-splice]
            [hive-carto.cartography.param-alias :as param-alias]
            [hive-carto.cartography.test-support.carto-isolation]
            [hive-test.trifecta :refer [deftrifecta]]
            [clojure.test.check.generators :as gen]
            [clojure.data.json :as json]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.cartography.admission :as admission]
            [hive-carto.carto-editing.edit-progress :as progress]
            [hive-carto.carto-editing.post-write :as post-write]
            [hive-carto.cartography.test-support.post-write :as pw]))

(def ^:private malformed
  "(ns broken)\n(defn x [] [1 2)\n")

(def ^:private repaired
  "(ns broken)\n(defn x [] [1 2])\n")

(defn- temp-source []
  (let [file (java.io.File/createTempFile "carto-raw-splice-" ".clj")]
    (spit file malformed)
    (.getAbsolutePath file)))

(def ^:private repair-params
  {:start-line 2 :start-col 16 :end-line 2 :end-col 17 :new-text "])"})

(def ^:dynamic ^:private *scratch*
  "A malformed source the running test owns: created and deleted by the
   fixture, never by a generator."
  nil)

(defn- with-scratch-source [test-fn]
  (let [file (temp-source)]
    (try
      (binding [*scratch* file] (test-fn))
      (finally (.delete (io/file file))))))

;; Every test here runs with stub post-write ports (nothing indexes or scans a
;; real store) and awaits each post-write pass before its store is torn down.
(use-fixtures
  :each
  (iso/with-isolations :carto)
  pw/with-post-write-store
  with-scratch-source)

(def ^:private real-handle-raw-splice
  "The production handler, held so a mutant can delegate to it."
  raw-splice/handle-raw-splice)

(defn- splice-outcome
  "One raw-splice call through the given post-write port answers, as the
   golden records it: the answer's write and index fields, whether the file
   changed, and whether its commit still owes the KG re-projection once the
   post-write pass is done."
  [apply? index-answer reprojection]
  (let [file (temp-source)]
    (try
      (binding [post-write/*reindex-file!* (constantly index-answer)
                post-write/*reproject-kg!* (constantly reprojection)]
        (let [payload (json/read-str
                       (:text (raw-splice/handle-raw-splice
                               (merge {:file file :scope "raw-splice-test" :apply? apply?}
                                      repair-params)))
                       :key-fn keyword)]
          (pw/await-passes!)
          {:applied?      (:applied? payload)
           :reindexed?    (:reindexed? payload)
           :ok?           (:ok? payload)
           :file-changed? (not= malformed (slurp file))
           :owed?         (contains? (set (map :commit/id (store/commits-owing-reprojection)))
                                     (:commit-id payload))}))
      (finally (.delete (io/file file))))))

(deftrifecta raw-splice-apply-boundary raw-splice/handle-raw-splice
  {:golden-path "test/golden/hive-carto/raw-splice-apply-boundary.edn"
   :golden-expr
   (into (sorted-map)
         (for [[label apply? index-answer reprojection]
               [[:preview false {:ok? true} {:snippets 1 :errors []}]
                [:indexed true {:ok? true} {:snippets 1 :errors []}]
                [:index-error true {:ok? false :error "offline"} {:snippets 1 :errors []}]
                [:reprojection-failed true {:ok? true} nil]]]
           [label (splice-outcome apply? index-answer reprojection)]))
   :gen (gen/let [apply?   gen/boolean
                  new-text (gen/elements ["])" "]" ")" "" "]))"])]
          (merge repair-params
                 {:file *scratch* :scope "raw-splice-test" :apply? apply?
                  :new-text new-text}))
   :num-tests 8
   :pred (fn [answer]
           (let [payload (json/read-str (:text answer) :key-fn keyword)]
             (and (= "text" (:type answer))
                  (boolean? (:applied? payload))
                  (if (:applied? payload)
                    (and (true? (:ok? payload))
                         (true? (:journaled? payload))
                         (boolean? (:reindexed? payload)))
                    (not (:journaled? payload))))))
   :mutations [["drop-response" (fn [_] nil)]
               ["pretend-preview" (fn [_] {:type "text" :text "{\"applied?\":false}"})]
               ["skip-the-owed-reprojection"
                (fn [params]
                  (binding [post-write/*reproject-kg!* (constantly nil)]
                    (real-handle-raw-splice params)))]]
   :assert (fn []
             (let [file (temp-source)]
               (try
                 (let [answer  (raw-splice/handle-raw-splice
                                (merge {:file file :scope "raw-splice-test" :apply? true}
                                       repair-params))
                       ;; A mutant may answer nothing: decode only a text answer,
                       ;; so the assertions below, not a throw, report it.
                       payload (when (string? (:text answer))
                                 (json/read-str (:text answer) :key-fn keyword))]
                   (pw/await-passes!)
                   (is (true? (:applied? payload)))
                   (is (true? (:reindexed? payload)))
                   (is (= repaired (slurp file)))
                   (is (not-any? #(= (:commit-id payload) (:commit/id %))
                                 (store/commits-owing-reprojection))
                       "the post-write pass performed the owed KG re-projection"))
                 (finally (.delete (io/file file))))))})

(deftest an-apply-over-a-file-changed-since-it-was-read-is-refused
  ;; [CARTO-SCALE-T4c]: the splice is planned against the source the handler
  ;; read; another edit landing before the write must not be spliced over.
  (let [file (temp-source)]
    (try
      (with-redefs [hive-carto.carto-editing.file-guard/file-hash (constantly "another-agents-edit")]
        (let [res (raw-splice/handle-raw-splice (merge {:file file :apply? true} repair-params))]
          (is (str/includes? (:text res) "\"applied?\":false"))
          (is (str/includes? (:text res) "changed since the splice was planned"))))
      (is (= malformed (slurp file)) "nothing was written")
      (is (nil? (store/head-commit)) "nothing was journaled")
      (finally (.delete (io/file file))))))

(deftest diagnosis-and-preview-never-write
  (let [file (temp-source)]
    (try
      (let [diagnosis (raw-splice/handle-raw-splice {:file file})
            preview (raw-splice/handle-raw-splice
                     (merge {:file file} repair-params))]
        (is (str/includes? (:text diagnosis) "\"reason\":\"delimiter-mismatch\""))
        (is (str/includes? (:text diagnosis) "\"expected\":\"]\""))
        (is (str/includes? (:text preview) "\"candidate-diagnostic\":{\"valid?\":true}"))
        (is (str/includes? (:text preview) "\"applied?\":false"))
        (is (= malformed (slurp file)))
        (is (nil? (store/head-commit))))
      (finally (.delete (io/file file))))))

(deftest preview-reports-the-changed-window-not-the-whole-file
  ;; CARTO-RAW-SPLICE-CONTRACT. The preview used to echo the entire repaired
  ;; source, so its size tracked the FILE rather than the EDIT: splicing three
  ;; lines into op_schemas.clj returned 89,087 characters and blew the MCP
  ;; result cap before the caller could read the answer.
  (let [filler (apply str (repeat 200 ";; filler\n"))
        long-source (str "(ns broken)\n" filler "(defn x [] [1 2)\n")
        file (doto (java.io.File/createTempFile "carto-raw-splice-long-" ".clj")
               (spit long-source))
        path (.getAbsolutePath file)]
    (try
      (let [{:keys [text]} (raw-splice/handle-raw-splice
                            {:file path
                             :start-line 202 :start-col 16
                             :end-line 202 :end-col 17
                             :new-text "])"})]
        (testing "the answer is bounded by the edit"
          (is (< (count text) (count long-source))
              "a preview larger than the source is the defect itself"))
        (testing "and locates it"
          (is (str/includes? text "\"from-line\":199"))
          (is (str/includes? text "\"to-line\":202"))
          (is (str/includes? text "(defn x [] [1 2])")
              "the repaired line is shown"))
        (is (= long-source (slurp path)) "still a preview"))
      (finally (.delete (io/file path))))))

(deftest preview-false-asks-for-the-same-write-as-apply-true
  ;; CARTO-RAW-SPLICE-CONTRACT. Every other carto editing command mutates on
  ;; `preview? false`. raw-splice read only :apply?, so an intended write came
  ;; back as a silent no-op preview — the write-form alias footgun in mirror
  ;; image.
  (doseq [[label extra] [["preview? false" {:preview? false}]
                         ["the string spelling" {:preview? "false"}]
                         ["apply? true" {:apply? true}]]]
    (let [file (temp-source)]
      (try
        (let [{:keys [text]} (raw-splice/handle-raw-splice
                              (merge {:file file :scope "raw-splice-test"}
                                     repair-params extra))]
          (is (str/includes? text "\"applied?\":true") label)
          (is (= "(ns broken)\n(defn x [] [1 2])\n" (slurp file)) label))
        (finally (.delete (io/file file))))))
  (testing "absent flags still default to a preview"
    (let [file (temp-source)]
      (try
        (raw-splice/handle-raw-splice (merge {:file file} repair-params))
        (is (= malformed (slurp file)))
        (finally (.delete (io/file file)))))))

(deftest utf8-byte-preview-coerces-string-offsets-and-never-writes
  (let [file (temp-source)
        start (alength
               (.getBytes ^String (subs malformed 0 (.lastIndexOf malformed ")"))
                          java.nio.charset.StandardCharsets/UTF_8))]
    (try
      (let [preview (raw-splice/handle-raw-splice
                     {:file file
                      :byte-range {:start (str start) :end (str (inc start))}
                      :new-text "])"})]
        (is (str/includes? (:text preview)
                           "\"candidate-diagnostic\":{\"valid?\":true}"))
        (is (str/includes? (:text preview) "\"applied?\":false"))
        (is (str/includes? (:text preview) "\"deleted-text\":\")\""))
        (is (= malformed (slurp file))))
      (finally (.delete (io/file file))))))

(deftest repair-is-journaled-and-standard-undo-restores-malformed-preimage
  ;; The fixture's stub post-write ports stand in for the index and the KG
  ;; re-projection, so no real scan runs in this unit test.
  (let [file (temp-source)]
    (try
      (let [response (raw-splice/handle-raw-splice
                      (merge {:file file :scope "raw-splice-test" :apply? true}
                             repair-params))
            head (store/head-commit)]
        (testing "repair lands only after parser guard + journal + index"
          (is (str/includes? (:text response) "\"applied?\":true"))
          (is (str/includes? (:text response) "\"journaled?\":true"))
          (is (str/includes? (:text response) "\"ok?\":true"))
          (is (= "(ns broken)\n(defn x [] [1 2])\n" (slurp file))))
        (testing "ActionCommit carries an identity forward patch and snapshot"
          (is (= :raw-splice (get-in head [:commit/action :action/verb])))
          (is (= malformed (get-in head [:commit/snapshot file])))
          (is (nil? (:commit/inverse head))))
        (testing "the existing undo algebra selects byte-exact snapshot fallback"
          (let [result (undo/undo {:scope "raw-splice-test"})]
            (is (r/ok? result) (pr-str result))
            (is (= :snapshot (get-in result [:ok :via])))
            (is (= malformed (slurp file))))))
      (finally (.delete (io/file file))))))

(deftest invalid-repair-is-postchecked-refused-and-rolled-back
  (let [file (temp-source)]
    (try
      (let [response (raw-splice/handle-raw-splice
                      {:file file :apply? true
                       :start-line 2 :start-col 16 :end-line 2 :end-col 17
                       :new-text "]"})]
        (is (str/includes? (:text response) "post-splice-invalid"))
        (is (str/includes? (:text response) "\"rollback-ok?\":true"))
        (is (= malformed (slurp file)))
        (is (nil? (store/head-commit))))
      (finally (.delete (io/file file))))))

(deftest pending-index-preserves-landed-write-and-releases-file-lock
  ;; Failing-on-base witness: the index port is a binding read at call time.
  (let [file (temp-source)
        entered (promise)
        resume (promise)]
    (try
      (let [edit (binding [post-write/*reindex-timeout-ms* 150
                           post-write/*reindex-file!*
                           (fn [_] (deliver entered true) @resume
                             {:ok? false :error "index unavailable"})]
                   (future (raw-splice/handle-raw-splice
                            (merge {:file file :scope "raw-splice-test" :apply? true}
                                   repair-params))))]
        (try
          (is (= true (deref entered 10000 false)))
          (is (= "(ns broken)\n(defn x [] [1 2])\n" (slurp file)))
          (binding [fg/*lock-timeout-ms* 40]
            (is (true? (fg/with-file-locks [file] true))
                "post-write reindex must not hold the file's edit lock"))
          (let [answer (deref edit 5000 ::timed-out)]
            (is (not= ::timed-out answer) "index has its own shorter deadline")
            (is (str/includes? (:text answer) "\"applied?\":true"))
            (is (str/includes? (:text answer) "\"ok?\":true"))
            (is (str/includes? (:text answer) "\"reindexed?\":false"))
            (is (str/includes? (:text answer) "\"reindex-pending\":true"))
            (is (str/includes? (:text answer) "reindex deadline 150 ms exceeded"))
            (is (str/includes? (:text answer) "do not retry"))
            (let [{:keys [next commit-id]} (json/read-str (:text answer) :key-fn keyword)]
              (is (str/includes? next "the reindex of scope raw-splice-test is still running")
                  "the hint names the scope whose reindex is still running")
              (is (str/includes? next "do not run carto sync")
                  "a running reindex is never sent to a second sync")
              (is (str/includes? next (str "(commit-id " commit-id ")"))
                  "the hint names the commit whose settled outcome to read")))
          (finally (deliver resume true) (deref edit 10000 nil))))
      (finally (.delete (io/file file))))))

(deftest cancelled-before-write-does-not-land
  (let [file (temp-source)
        token (admission/new-token)]
    (try
      (admission/cancel! token)
      (let [response (binding [admission/*cancel-token* token]
                       (raw-splice/handle-raw-splice
                        (merge {:file file :scope "raw-splice-test" :apply? true}
                               repair-params)))]
        (is (str/includes? (:text response) "\"applied?\":false"))
        (is (str/includes? (:text response) "cancelled-before-write"))
        (is (= malformed (slurp file)))
        (is (nil? (store/head-commit))))
      (finally (.delete (io/file file))))))

(deftest index-lane-error-retains-write-receipt
  (let [file (temp-source)]
    (try
      (let [answer (binding [post-write/*reindex-file!*
                             (fn [_] {:ok? false :error "index lane busy"})]
                     (raw-splice/handle-raw-splice
                      (merge {:file file :scope "raw-splice-test" :apply? true}
                             repair-params)))]
        (is (= "(ns broken)\n(defn x [] [1 2])\n" (slurp file)))
        (is (str/includes? (:text answer) "\"applied?\":true"))
        (is (str/includes? (:text answer) "\"reindexed?\":false"))
        (is (str/includes? (:text answer) "\"reindex-error\":\"index lane busy\"")))
      (finally (.delete (io/file file))))))

(deftest resolved-timeout-shapes-do-not-reparse-after-write
  (doseq [[label timeout-params budget]
          [["string milliseconds" {:timeout-ms "300000"} 300000]
           ["fractional seconds" {:timeout 2.5} 2500]
           ["ten seconds as floating point" {:timeout 10.0} 10000]
           ["unbounded zero" {:timeout 0} nil]]]
    (let [file (temp-source)]
      (try
        (let [answer (binding [progress/*call-timeout-ms* budget]
                       (raw-splice/handle-raw-splice
                        (merge {:file file :scope "raw-splice-test" :apply? true}
                               timeout-params repair-params)))]
          (is (str/includes? (:text answer) "\"applied?\":true") label)
          (is (str/includes? (:text answer) "\"reindexed?\":true") label))
        (finally (.delete (io/file file)))))))

(deftest bare-apply-and-preview-spellings-write-like-their-qmark-forms
  ;; an earlier bug report: `apply true` and `preview false`
  ;; reached the handler as keys it never reads, so an intended write came
  ;; back as a silent preview (applied? false). The dispatch boundary folds
  ;; them onto :apply? / :preview? before the handler runs.
  (doseq [[label extra] [["apply true" {:apply true}]
                         ["apply \"true\"" {:apply "true"}]
                         ["preview false" {:preview false}]
                         ["preview \"false\"" {:preview "false"}]]]
    (let [file (temp-source)]
      (try
        (let [{:keys [text]} (raw-splice/handle-raw-splice
                              (param-alias/fold-command-aliases
                               "raw-splice"
                               (merge {:file file :scope "raw-splice-test"}
                                      repair-params extra)))]
          (pw/await-passes!)
          (is (str/includes? text "\"applied?\":true") label)
          (is (= repaired (slurp file)) label))
        (finally (.delete (io/file file))))))
  (testing "bare `apply false` / `preview true` stay previews"
    (doseq [extra [{:apply false} {:preview true}]]
      (let [file (temp-source)]
        (try
          (let [{:keys [text]} (raw-splice/handle-raw-splice
                                (param-alias/fold-command-aliases
                                 "raw-splice"
                                 (merge {:file file} repair-params extra)))]
            (is (str/includes? text "\"applied?\":false") (pr-str extra))
            (is (= malformed (slurp file)) (pr-str extra)))
          (finally (.delete (io/file file))))))))

(deftest a-line-only-range-selects-whole-lines
  ;; an earlier bug report: start-line/end-line without columns
  ;; was refused with "Line positions require positive integer :line and :col".
  ;; Missing columns now mean whole lines: col 1 through the end of end-line,
  ;; its line terminator kept.
  (let [file (temp-source)]
    (try
      (let [preview (json/read-str
                     (:text (raw-splice/handle-raw-splice
                             {:file file :start-line 2 :end-line 2
                              :new-text "(defn x [] [1 2])"}))
                     :key-fn keyword)]
        (is (true? (:ok? preview)) (pr-str preview))
        (is (= "(defn x [] [1 2)" (:deleted-text preview)))
        (is (= malformed (slurp file)) "a preview never writes"))
      (let [answer (raw-splice/handle-raw-splice
                    {:file file :scope "raw-splice-test" :apply? true
                     :start-line "1" :end-line "2"
                     :new-text "(ns broken)\n(defn x [] [1 2])"})]
        (pw/await-passes!)
        (is (str/includes? (:text answer) "\"applied?\":true"))
        (is (= repaired (slurp file)) "both lines replaced, final newline kept"))
      (finally (.delete (io/file file))))))

(deftest a-line-only-range-past-the-source-is-refused-not-thrown
  (let [file (temp-source)]
    (try
      (let [payload (json/read-str
                     (:text (raw-splice/handle-raw-splice
                             {:file file :start-line 2 :end-line 9 :new-text ""}))
                     :key-fn keyword)]
        (is (false? (:ok? payload)))
        (is (string? (:error payload)))
        (is (= malformed (slurp file))))
      (finally (.delete (io/file file))))))
