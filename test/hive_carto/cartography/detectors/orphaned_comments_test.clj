;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.orphaned-comments-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [clojure.java.io :as io]
            [hive-carto.cartography.detectors.core :as core]
            [hive-carto.cartography.detectors.orphaned-comments :as comments]
            [hive-test.trifecta :refer [deftrifecta]]
            [clojure.string :as str]
            [clojure.data.json :as json]
            [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.comment-delete :as comment-delete]
            [hive-carto.cartography.detectors.cache :as cache]
            [hive-carto.cartography.handlers.detectors :as handlers]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.cartography.read-model :as read-model])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(defn- lines [source]
  (mapv :line (comments/source-findings "demo.clj" source)))

(def ^:private examples
  {:orphan "(ns demo)\n;;; stale\n\n;;; next\n(defn alive [] 1)\n;;; tail\n"
   :attached "(ns demo)\n;;; used\n(defn alive [] 1)\n"
   :multi-attached "(ns demo)\n;;; Section\n;;; details\n(defn alive [] 1)\n"
   :multi-orphan "(ns demo)\n;;; stranded\n;;; details\n\n"
   :file-header ";;; licence\n;;; copyright\n(ns demo)\n"
   :conditional "(ns demo)\n;;; Conditional\n;;; details\n#?(:clj (defn alive [] 1))\n"
   :adjacent-ordinary "(ns demo)\n;;; heading\n;; prose\n(defn alive [] 1)\n"
   :nested "(ns demo)\n(defn f []\n  ;;; nested\n  1)\n"
   :plain "(ns demo)\n;; ordinary\n"})

(deftrifecta orphaned-heading-detection lines
  {:golden-path "test/golden/hive-carto/orphaned-comments.edn"
   :cases examples
   :gen (gen/elements (vec (vals examples)))
   :num-tests 20
   :pred (fn [result] (and (vector? result) (every? pos-int? result)))
   :mutations [["always-empty" (fn [_] [])]
               ["every-heading" (fn [_] [1])]]})

(deftest detector-uses-source-ports-and-never-edits
  (let [reads (atom [])
        result (comments/run-fn
                {:scope "demo"
                 :scope-root (constantly "/demo")
                 :search-files (fn [_] [{:file "/demo/a.clj"} {:file "/demo/a.clj"}])
                 :read-source (fn [path]
                                (swap! reads conj path)
                                (:orphan examples))})]
    (is (= ["/demo/a.clj"] @reads))
    (is (= [2 6] (mapv :line result)))
    (is (= [2 6] (mapv :end-line result)))
    (is (every? #(= "/demo/a.clj" (:file %)) result))
    (is (= [] (comments/run-fn {:scope "  " :search-files (fn [_] (throw (Exception. "called")))})))
    (is (some? (core/get-detector :orphaned-comments)))))

(def ^:private scope-root "/scope/app")

(defn- scoped-run
  "One detector run over search `rows` (file paths), optionally carrying the
   search's own Result: which files were read, which lines were found, and
   whether the run recorded itself incomplete."
  [{:keys [root rows result]}]
  (let [reads    (atom [])
        captured (cerr/capture-run-results
                  #(comments/run-fn
                    {:scope "demo"
                     :scope-root (constantly root)
                     :search-files (fn [_]
                                     (cond-> (mapv (fn [f] {:file f}) rows)
                                       result (cerr/attach-result result)))
                     :read-source (fn [path]
                                    (swap! reads conj path)
                                    (:multi-orphan examples))}))]
    {:read        @reads
     :lines       (mapv :line (:value captured))
     :incomplete? (cache/snapshot-incomplete? (:results captured) 0)}))

(def ^:private scope-cases
  {:inside           {:root scope-root
                      :rows ["/scope/app/src/a.clj" "src/b.clj"]}
   :foreign-rows     {:root scope-root
                      :rows ["/scope/app/src/a.clj"
                             "/scope/malli/src/malli/impl/regex.cljc"
                             "/scope/app-sibling/src/x.clj"
                             "/scope/app/../baston/src/y.clj"]}
   :only-foreign     {:root scope-root
                      :rows ["/scope/malli/src/malli/core.cljc"]}
   :complete-empty   {:root scope-root :rows []}
   :store-unanswered {:root scope-root :rows []
                      :result (cerr/carto-err :carto/query-failed
                                              {:reason :store-unanswered})}
   :budget-exhausted {:root scope-root :rows []
                      :result (cerr/carto-err :carto/budget-exhausted {})}
   :scroll-truncated {:root scope-root
                      :rows ["/scope/app/src/a.clj"]
                      :result (cerr/carto-ok {:count 1 :truncated? true})}
   :root-unresolved  {:root nil :rows ["/scope/app/src/a.clj"]}})

(deftrifecta scope-bounded-run scoped-run
  {:golden-path "test/golden/hive-carto/orphaned-comments-scope.edn"
   :cases scope-cases
   :gen (gen/elements (vec (vals scope-cases)))
   :num-tests 24
   :pred (fn [{:keys [read lines incomplete?]}]
           (and (boolean? incomplete?)
                (every? #(str/starts-with? % "/scope/app/") read)
                (= (count lines) (count read))))
   :mutations [["reads-every-row"
                (fn [{:keys [rows]}]
                  {:read (vec rows) :lines (mapv (constantly 2) rows) :incomplete? false})]
               ["never-incomplete"
                (fn [example] (assoc (scoped-run example) :incomplete? false))]]})

(deftest rows-outside-the-scope-root-are-never-read
  (let [out (scoped-run (:foreign-rows scope-cases))]
    (is (= ["/scope/app/src/a.clj"] (:read out)))
    (is (false? (:incomplete? out))))
  (is (= ["/scope/app/src/a.clj" "/scope/app/src/b.clj"]
         (:read (scoped-run (:inside scope-cases))))
      "a relative row is read against the scope root")
  (is (nil? (comments/under-root scope-root "/scope/app-sibling/src/x.clj"))
      "a sibling directory sharing the root's name prefix is outside it"))

(deftest a-cut-short-run-records-itself-incomplete
  (doseq [k [:store-unanswered :budget-exhausted :scroll-truncated :root-unresolved]]
    (is (true? (:incomplete? (scoped-run (scope-cases k)))) (str k)))
  (is (= [2] (:lines (scoped-run (:scroll-truncated scope-cases))))
      "what a truncated search did reach is still reported")
  (is (= [] (:read (scoped-run (:root-unresolved scope-cases))))
      "no scope root, no reads: nothing can be told apart from foreign code")
  (is (false? (:incomplete? (scoped-run (:complete-empty scope-cases))))))

(deftest the-search-is-not-capped-at-five-thousand-rows
  (is (< 5000 comments/search-limit))
  (is (nil? (comments/search-shortfall [{:file "a"}] 10)))
  (is (= :search-truncated
         (comments/search-shortfall (vec (repeat 10 {:file "a"})) 10))
      "reaching the row cap is reported, never a silent stop")
  (is (= :search-truncated
         (comments/search-shortfall
          (cerr/attach-result [] (cerr/carto-ok {:truncated? true})) 10)))
  (is (= :search-failed
         (comments/search-shortfall
          (cerr/attach-result [] (cerr/carto-err :carto/budget-exhausted {})) 10))))

(deftest finding-text-and-hash-are-the-file-lines
  (let [source    (:multi-orphan examples)
        [finding] (comments/source-findings "demo.clj" source)]
    (is (= ";;; stranded\n;;; details" (:text finding)))
    (is (= (comment-delete/range-text source (:line finding) (:end-line finding))
           (:text finding)))
    (is (= (fg/content-hash (:text finding)) (:expected-hash finding)))))

(deftest a-crlf-finding-still-guards-its-own-delete
  (let [source "(ns demo)\r\n(def a 1)\r\n\r\n;;; a\r\n;;; b\r\n"
        [finding] (comments/source-findings "demo.clj" source)
        span      {:start-line (:line finding) :end-line (:end-line finding)}
        kept      "(ns demo)\r\n(def a 1)\r\n\r\n"]
    (is (= [4 5] [(:line finding) (:end-line finding)]))
    (is (= ";;; a\r\n;;; b" (:text finding))
        "the text is the file's bytes: inner CRLF kept, no trailing line break")
    (is (= kept (:new-content (comment-delete/plan
                               source (assoc span :expected-hash (:expected-hash finding))))))
    (is (= kept (:new-content (comment-delete/plan
                               source (assoc span :expected-text (:text finding))))))))

(deftest an-indexed-file-that-cannot-be-read-makes-the-run-incomplete
  (let [run (fn [read-source]
              (let [captured (cerr/capture-run-results
                              #(comments/run-fn
                                {:scope "demo"
                                 :scope-root (constantly scope-root)
                                 :search-files (fn [_] [{:file "/scope/app/src/gone.clj"}
                                                        {:file "/scope/app/src/here.clj"}])
                                 :read-source read-source}))]
                {:files       (mapv :file (:value captured))
                 :incomplete? (cache/snapshot-incomplete? (:results captured) 0)}))
        text (:multi-orphan examples)]
    (is (= {:files ["/scope/app/src/here.clj"] :incomplete? true}
           (run (fn [path]
                  (if (str/ends-with? path "gone.clj")
                    (throw (java.io.FileNotFoundException. path))
                    text))))
        "the readable file is still reported, and the run is a lower bound")
    (is (true? (:incomplete? (run (fn [path] (when-not (str/ends-with? path "gone.clj") text)))))
        "a read that answers nothing is no source either")
    (is (false? (:incomplete? (run (constantly text)))))))

(deftest the-verb-reports-a-stale-indexed-path-partial
  (let [out (-> (handlers/handle-carto-detect
                 {:detector "orphaned-comments"
                  :scope "orphan-stale-path"
                  :scope-root (constantly scope-root)
                  :search-files (fn [_] [{:file "/scope/app/src/gone-rev83.clj"}])})
                :text
                (json/read-str :key-fn keyword))]
    (is (zero? (:total out)))
    (is (true? (:partial out)) "the default read of a missing file is not 'no findings'")))

(defn- store-entry
  "One indexed form row of file `file`, as the :carto store holds it."
  [n file]
  {:id         (str "id-" n)
   :project-id "s"
   :tags       ["carto" (str "ns:demo.f" n) "form:defn" "vis:public"
                (str "qn:demo.f" n "/alive") "name:alive" "lang:clj"
                (str "file:" file) "line:2"]})

(deftest the-default-search-and-scope-root-see-the-whole-scope-and-only-it
  (let [dir     (.toFile (java.nio.file.Files/createTempDirectory
                          "orphan-default-"
                          (make-array java.nio.file.attribute.FileAttribute 0)))
        root    (.getCanonicalPath dir)
        inside  (mapv #(str root "/src/f" % ".clj") (range 5001))
        foreign ["/scope/malli/src/malli/core.cljc" "/scope/baston/src/baston.clj"]
        entries (vec (map-indexed store-entry (concat inside foreign)))
        reads   (atom [])
        limits  (atom [])]
    (read-model/clear!)
    (try
      (with-redefs [resolve/query-memory  (fn [_tags _q & {:keys [limit]}]
                                            (swap! limits conj limit)
                                            entries)
                    resolve/resolve-scope (fn [s] {:pid s :scopes [s]})]
        (let [captured (cerr/capture-run-results
                        #(comments/run-fn
                          {:scope root
                           :read-source (fn [path]
                                          (swap! reads conj path)
                                          (:multi-orphan examples))}))]
          (is (seq @limits) "the default search asked the store")
          (is (= 5001 (count (:value captured)))
              "more than five thousand indexed rows are all reached")
          (is (= (set inside) (set @reads))
              "every file under the resolved scope root is read, and no foreign one")
          (is (false? (cache/snapshot-incomplete? (:results captured) 0)))))
      (finally
        (read-model/clear!)
        (.delete dir)))))

(deftest a-scope-that-names-no-directory-is-incomplete-and-searches-nothing
  (let [searched (atom 0)
        captured (cerr/capture-run-results
                  #(comments/run-fn
                    {:scope "no-such-project-id-rev83"
                     :search-files (fn [_] (swap! searched inc) [])}))]
    (is (= [] (:value captured)))
    (is (zero? @searched))
    (is (true? (cache/snapshot-incomplete? (:results captured) 0)))))

(deftest the-verb-reports-a-cut-short-run-partial-not-empty-and-complete
  (let [root (.toFile (Files/createTempDirectory "orphan-verb-"
                                                 (make-array FileAttribute 0)))
        project-root (.getCanonicalPath root)
        answer (fn [scope result]
                 (-> (handlers/handle-carto-detect
                      {:detector "orphaned-comments"
                       :scope scope
                       :scope-root (constantly scope-root)
                       :read-source (constantly "(ns demo)\n")
                       :search-files (fn [_] (cerr/attach-result [] result))})
                     :text
                     (json/read-str :key-fn keyword)))]
    (try
      (io/make-parents (io/file root "src" ".keep"))
      (let [cut    (answer project-root (cerr/carto-err :carto/query-failed
                                                        {:reason :store-unanswered}))
            whole  (answer project-root (cerr/carto-ok {:count 0}))]
        (is (zero? (:total cut)))
        (is (true? (:partial cut)))
        (is (str/includes? (str (:warning cut)) "PARTIAL"))
        (is (zero? (:total whole)))
        (is (= {:indexed 0 :expected 0 :ratio 1.0} (:coverage whole)))
        (is (false? (:partial whole)) "a cut-short run never poisons a later complete run"))
      (finally
        (doseq [file (reverse (file-seq root))]
          (io/delete-file file true))))))
