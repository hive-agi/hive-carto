;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.find-replace-test
  "`carto find-replace`: an exact-text replace guarded by its match count,
   for any language, written through raw-splice (journal + reindex)."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-dsl.result :as r]
            [hive-carto.cartography.capability :as capability]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.handlers.find-replace :as fr]
            [hive-carto.cartography.handlers.raw-splice :as raw-splice]
            [hive-carto.cartography.op-schemas :as op-schemas]
            [hive-carto.cartography.param-alias :as param-alias]
            [hive-carto.cartography.tools :as tools]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private go-src
  "package main\n\ntype Cfg struct {\n\tTimeout int // seconds\n}\n\nvar a = Cfg{Timeout: 5}\nvar b = Cfg{Timeout: 5}\n")

(defn- exercise [{:keys [source find replace expect]}]
  (let [p (fr/plan source find replace expect)]
    (if-let [e (:error p)]
      {:error (:reason e) :count (:count e) :lines (:lines e)}
      (let [{:keys [count lines new-source byte-range new-text]} (:ok p)
            bytes (.getBytes ^String source "UTF-8")
            spliced (str (String. bytes 0 (int (:start byte-range)) "UTF-8")
                         new-text
                         (String. bytes (int (:end byte-range))
                                  (int (- (alength bytes) (:end byte-range))) "UTF-8"))]
        {:count count :lines lines :new-source new-source
         ;; the byte range raw-splice is handed reproduces the planned source
         :splice-agrees? (= spliced new-source)}))))

(def ^:private cases
  {:unique        {:source go-src :find "Timeout int" :replace "Timeout int64" :expect 1}
   :ambiguous     {:source go-src :find "Timeout: 5" :replace "Timeout: 30" :expect 1}
   :all-two       {:source go-src :find "Timeout: 5" :replace "Timeout: 30" :expect 2}
   :wrong-count   {:source go-src :find "Timeout: 5" :replace "x" :expect 3}
   :absent        {:source go-src :find "Deadline" :replace "x" :expect 1}
   :delete        {:source go-src :find " // seconds" :replace "" :expect 1}
   :dollar-literal {:source "(str \"a\")\n" :find "\"a\"" :replace "\"$1\\\\\"" :expect 1}
   :utf8          {:source "s = \"héllo\" # é\nt = 1\n" :find "t = 1" :replace "t = 2" :expect 1}})

(deftrifecta find-replace-plan-contract exercise
  {:golden-path "test/golden/hive-carto/find-replace-plan.edn"
   :cases cases
   :gen (gen/elements (vec (vals cases)))
   :num-tests 30
   :pred (fn [{:keys [error count new-source splice-agrees?]}]
           (if error
             (and (nil? new-source) (integer? count))
             (and (pos? count) (string? new-source) splice-agrees?)))
   :mutations [["ignores-expect"
                (fn [ex] (exercise (assoc ex :expect (count (fr/match-indices (:source ex) (:find ex))))))]
               ["first-match-only"
                (fn [ex] (exercise (assoc ex :expect 1 :source (let [s (:source ex) i (.indexOf ^String s ^String (:find ex))]
                                                                  (if (neg? i) s (subs s 0 (+ i (count (:find ex)))))))))]]})

(deftest count-is-the-guard
  (testing "zero and many matches are refused and name the count"
    (let [e (:error (fr/plan go-src "Timeout: 5" "x" 1))]
      (is (= :find/count-mismatch (:reason e)))
      (is (= 2 (:count e)))
      (is (= [7 8] (:lines e)))
      (is (str/includes? (:message e) "found 2")))
    (is (= :find/no-match (:reason (:error (fr/plan go-src "Nope" "x" 1))))))
  (testing "replace is literal: $ and backslash are not group refs"
    (is (= "(str \"$1\\\\\")\n"
           (get-in (fr/plan "(str \"a\")\n" "\"a\"" "\"$1\\\\\"" 1) [:ok :new-source]))))
  (testing "text between matches is kept"
    (is (= (str/replace go-src "Timeout: 5" "Timeout: 30")
           (get-in (fr/plan go-src "Timeout: 5" "Timeout: 30" 2) [:ok :new-source]))))
  (testing "matches do not overlap"
    (is (= [0 2] (fr/match-indices "aaaa" "aa")))))

(defn- payload [res] (json/read-str (:text res) :key-fn keyword))

(defn- tmp [ext content]
  (let [f (java.io.File/createTempFile "find-replace" ext)]
    (.deleteOnExit f) (spit f content) f))

(deftest handler-writes-journals-and-refuses-without-writing
  (let [journal (atom [])]
    (binding [raw-splice/*journal!* (fn [action _snap files _ctx]
                                      (swap! journal conj [(:action/verb action) files])
                                      (r/ok {:commit-id "c-1"}))]
      (testing "a non-Clojure file is edited, journaled, answered as find-replace"
        (let [f (tmp ".go" go-src)
              out (payload (fr/handle-find-replace {:file (.getPath f) :find "Timeout int"
                                                    :replace "Timeout int64" :apply? true}))]
          (is (true? (:applied? out)))
          (is (= "find-replace" (:command out)))
          (is (= 1 (:count out)))
          (is (= (str/replace go-src "Timeout int" "Timeout int64") (slurp f)))
          (is (= [[:raw-splice [(.getPath f)]]] @journal))))
      (testing "preview writes nothing"
        (let [f (tmp ".go" go-src)
              out (payload (fr/handle-find-replace {:file (.getPath f) :find "Timeout int" :replace "X"}))]
          (is (false? (:applied? out)))
          (is (= go-src (slurp f)))))
      (testing "ambiguous match is refused with the count, file untouched"
        (reset! journal [])
        (let [f (tmp ".go" go-src)
              out (payload (fr/handle-find-replace {:file (.getPath f) :find "Timeout: 5"
                                                    :replace "Timeout: 30" :apply? true}))]
          (is (false? (:ok? out)))
          (is (= 2 (:count out)))
          (is (= go-src (slurp f)))
          (is (empty? @journal))))
      (testing "a file that drifted from the planning read is refused by raw-splice"
        (let [f (tmp ".go" go-src)
              out (payload (raw-splice/handle-raw-splice
                            {:file (.getPath f) :byte-range {:start 0 :end 7} :new-text "pkg"
                             :planned-hash "sha256:stale" :apply? true}))]
          (is (= "source-drifted" (:reason out)))
          (is (= go-src (slurp f))))))))

(deftest bare-apply-spelling-writes
  ;; an earlier bug report: a ling sent `"apply": true` (no `?`) on
  ;; every find-replace call and got a preview each time, because the handler
  ;; forwards only :apply? / :preview? to raw-splice. The dispatch folds the
  ;; command's aliases first; this pins that fold for find-replace.
  (binding [raw-splice/*journal!* (fn [& _] (r/ok {:commit-id "c-1"}))]
    (testing "apply true writes"
      (let [f   (tmp ".go" go-src)
            out (payload (fr/handle-find-replace
                          (param-alias/fold-command-aliases
                           "find-replace"
                           {:file (.getPath f) :find "Timeout int"
                            :replace "Timeout int64" :apply true})))]
        (is (true? (:applied? out)))
        (is (= (str/replace go-src "Timeout int" "Timeout int64") (slurp f)))))
    (testing "preview false writes too"
      (let [f   (tmp ".go" go-src)
            out (payload (fr/handle-find-replace
                          (param-alias/fold-command-aliases
                           "find-replace"
                           {:file (.getPath f) :find "Timeout int"
                            :replace "Timeout int64" :preview false})))]
        (is (true? (:applied? out)))))
    (testing "an explicit apply? wins over the bare spelling"
      (let [f (tmp ".go" go-src)]
        (fr/handle-find-replace
         (param-alias/fold-command-aliases
          "find-replace"
          {:file (.getPath f) :find "Timeout int" :replace "X"
           :apply true :apply? false}))
        (is (= go-src (slurp f)))))))

(deftest a-preview-leads-with-nothing-written
  ;; an earlier bug report step 3: a preview must not read as a write.
  (let [f    (tmp ".go" go-src)
        res  (fr/handle-find-replace
              {:file (.getPath f) :find "Timeout int" :replace "Timeout int64"})
        out  (payload res)]
    (testing "the encoded answer opens with the notice"
      (is (str/starts-with? (:text res)
                            (str "{\"notice\":\"" common/nothing-written "\""))))
    (testing "nothing was written"
      (is (false? (:applied? out)))
      (is (= go-src (slurp f))))))

(deftest registered-in-dispatch-help-and-describe
  (is (contains? @#'tools/handlers "find-replace"))
  (is (contains? @#'tools/write-commands "find-replace"))
  (is (contains? (get-in @#'tools/help-text [:usage]) "find-replace"))
  (is (= :carto/find-replace-args (op-schemas/command-schema-key "find-replace")))
  (is (some #(= "find-replace" (:command %)) @#'capability/specs)))
