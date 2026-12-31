(ns hive-carto.cartography.recipes.concurrency-scan-test
  "Coverage for the raw-concurrency-to-hive-weave scanner: the classifier
   truth table, the three mechanical rewrites, and the gates that keep a
   truthful match from becoming a wrong rewrite."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.recipes.concurrency-scan :as cs]
            [hive-carto.cartography.recipes.core :as registry]
            [hive-carto.cartography.recipes.builtin]))

(def ^:private async-ns
  "(ns demo.app\n  (:require [clojure.core.async :as async]))\n\n")

(defn- kinds [src]
  (mapv #(get-in % [:classification :kind]) (cs/scan-source src)))

(defn- new-bodies [src]
  (mapv #(get-in % [:suggestion :new-body]) (cs/scan-source src)))

;; =============================================================================
;; Classifier truth table
;; =============================================================================

(deftest classify-covers-every-raw-concurrency-shape
  (testing "each raw primitive maps to its own kind"
    (is (= :pmap          (:kind (cs/classify {:head "pmap"}))))
    (is (= :pmap-as-value (:kind (cs/classify {:head "pmap-value"})))))
  (testing "future splits on how its result is used, not on its own shape"
    (is (= :future-deref-inline
           (:kind (cs/classify {:head "future" :deref-wrapped? true}))))
    (is (= :future-in-seq
           (:kind (cs/classify {:head "future" :ancestors ["mapv" "defn"]}))))
    (is (= :future-detached
           (:kind (cs/classify {:head "future" :ancestors ["defn"]})))))
  (testing "an unrecognised head classifies to nothing"
    (is (nil? (cs/classify {:head "inc"})))
    (is (nil? (cs/classify {:head nil})))))

(deftest classify-reports-the-enclosing-seq-op
  (testing "the fan-out case names the op that multiplies the thread count"
    (is (= "doseq" (get-in (cs/classify {:head "future" :ancestors ["doseq" "defn"]})
                           [:details :seq-op])))))

;; =============================================================================
;; Mechanical rewrites
;; =============================================================================

(deftest pmap-rewrites-to-bounded-pmap-with-explicit-opts
  (testing "the generated call states its bound rather than inheriting a default"
    (let [[body] (new-bodies "(ns d)\n(defn a [xs] (pmap slow xs))")]
      (is (= (str "(weave/bounded-pmap " cs/default-pmap-opts " slow xs)") body)))))

(deftest core-async-go-blocks-are-not-reported
  (testing "core.async >= 1.7 conveys the caller's binding frame across parks,
            so a go/go-loop rewrite would change nothing"
    (is (= [] (kinds (str async-ns "(defn b [] (async/go (work)))"))))
    (is (= [] (kinds (str async-ns "(defn c [] (async/go-loop [i 0] (recur (inc i))))"))))
    (is (= [] (kinds (str "(ns d (:require [clojure.core.async :refer [go]]))\n"
                          "(defn play [] (go :north))"))))))

(deftest rewrite-preserves-body-comments-and-layout
  (testing "only the head token moves; trivia inside the body survives verbatim"
    (let [[body] (new-bodies "(ns d)\n(defn q [xs] (pmap ;; note\n  slow xs))")]
      (is (str/includes? body ";; note"))
      (is (str/includes? body "\n  slow xs"))
      (is (str/starts-with? body (str "(weave/bounded-pmap " cs/default-pmap-opts))))))

(deftest every-future-kind-is-review-only
  (testing "a nil :new-body keeps the apply pipeline away from futures — the
            right primitive depends on how the result is consumed"
    (doseq [src [(str "(ns d)\n(defn d [] @(future (fetch)))")
                 (str "(ns d)\n(defn e [xs] (mapv (fn [x] (future (fetch x))) xs))")
                 (str "(ns d)\n(defn f [] (future (log!)))")
                 (str "(ns d)\n(defn g [p xs] ((if p pmap mapv) inc xs))")]]
      (is (= [nil] (new-bodies src)) src)
      (is (every? #(seq (get-in % [:suggestion :reason])) (cs/scan-source src))
          (str "a review-only hit must still say what to do: " src)))))

;; =============================================================================
;; Gates
;; =============================================================================

(deftest hive-weave-namespaces-are-never-rewritten-into-themselves
  (testing "the facade's own base is skipped whole-file"
    (is (true? (cs/facade-source? "(ns hive-weave.parallel)")))
    (is (= [] (cs/scan-source "(ns hive-weave.parallel)\n(defn f [xs] (pmap g xs))")))))

(deftest a-called-pmap-is-not-also-a-value-reference
  (testing "the head token of (pmap f xs) must not double-report"
    (is (= [:pmap] (kinds "(ns d)\n(defn a [xs] (pmap slow xs))")))))

(deftest unparseable-source-yields-no-hits
  (testing "a broken file is empty, never an exception"
    (is (= [] (cs/scan-source "(defn broken [")))))

(deftest scan-file-reports-a-missing-path-loudly
  (testing "a blank or unreadable :file is an error, not a silent zero"
    (is (some? (:error (cs/scan-file {}))))
    (is (some? (:error (cs/scan-file {:file "/nonexistent/nope.clj"}))))))

(deftest hits-carry-their-enclosing-definition
  (testing "each hit names the defn it sits in, for review triage"
    (is (= "stage-fan-out"
           (:enclosing-fn (first (cs/scan-source
                                  "(ns d)\n(defn stage-fan-out [] (future (go-fetch)))")))))))

;; =============================================================================
;; Registration
;; =============================================================================

(deftest recipe-is-registered-and-declares-its-requires
  (testing "the recipe is discoverable by name"
    (let [entry (registry/get-recipe "raw-concurrency-to-hive-weave")]
      (is (some? entry))
      (is (fn? (:scan-fn entry)))
      (is (seq (:patterns entry)))))
  (testing "every mechanically-rewritten kind declares the require it needs"
    (let [rbk (:require-by-kind (registry/get-recipe "raw-concurrency-to-hive-weave"))]
      (is (= #{:pmap} (set (keys rbk))))
      (is (= "hive-weave.core" (get-in rbk [:pmap :ns])))))
  (testing "review-only kinds declare no require — nothing is rewritten"
    (let [rbk (:require-by-kind (registry/get-recipe "raw-concurrency-to-hive-weave"))]
      (is (not-any? rbk [:future-detached :future-in-seq :future-deref-inline
                         :pmap-as-value])))))
