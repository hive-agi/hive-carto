(ns hive-carto.carto-editing.rewrite-write-outcome-test
  "The rewrite engine's APPLY-rung accounting.

   `:total-replacements` is what the pattern matched; it is planned, not
   measured. An op whose splice came back byte-identical wrote nothing
   (`hive-shape.fs.ops/write-form-file` answers `:unchanged? true` and skips
   the spit), and must not be presented as a replacement that happened."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.rewrite :as rw]
            [hive-carto.cartography.handlers.rewrite :as hrw]))

(def ^:private wrote
  {:ok true :qn "acme.core/f" :file "/tmp/acme/core.clj" :replaced-lines [10 12]})

(def ^:private untouched
  {:ok true :qn "acme.core/g" :file "/tmp/acme/core.clj" :unchanged? true})

(deftest write-outcome-counts-only-ops-that-wrote
  (testing "an :unchanged? op is not a write, and is named in :unchanged"
    (is (= {:forms-written   0
            :forms-unchanged 1
            :unchanged       [{:qn "acme.core/g" :file "/tmp/acme/core.clj"}]}
           (rw/write-outcome {:results [untouched]}))))

  (testing "a mixed batch splits on :unchanged?"
    (let [out (rw/write-outcome {:results [wrote untouched wrote]})]
      (is (= 2 (:forms-written out)))
      (is (= 1 (:forms-unchanged out)))))

  (testing "an apply-result with no :results is zeros, never nil"
    (is (= {:forms-written 0 :forms-unchanged 0 :unchanged []}
           (rw/write-outcome {}))))

  (testing "nested (concat) results flatten; non-maps are dropped"
    (is (= 2 (:forms-written (rw/write-outcome {:results [[wrote wrote] nil]}))))))

(deftest an-apply-that-wrote-nothing-is-not-a-success
  (let [refuse #'hrw/nothing-written-error]
    (testing "sites matched, nothing written -> refused, and it says which form"
      (let [res (refuse {:total-replacements 1
                         :write-outcome {:forms-written   0
                                         :forms-unchanged 1
                                         :unchanged [{:qn "acme.core/g"}]}})]
        (is (some? res))
        (is (re-find #"wrote NOTHING" (pr-str res)))
        ;; the payload is rendered as JSON, which escapes the qn's slash;
        ;; \\* tolerates however many levels of escaping the render adds.
        (is (re-find #"acme\.core\\*/g" (pr-str res)))))

    (testing "a write did happen -> not refused"
      (is (nil? (refuse {:total-replacements 1
                         :write-outcome {:forms-written 1 :forms-unchanged 0
                                         :unchanged []}}))))

    (testing "a preview is never refused -- it was never going to write"
      (is (nil? (refuse {:preview? true
                         :total-replacements 1
                         :write-outcome {:forms-written 0 :forms-unchanged 1
                                         :unchanged []}}))))

    (testing "no hits at all is not a lie, so not an error"
      (is (nil? (refuse {:total-replacements 0
                         :write-outcome {:forms-written 0 :forms-unchanged 0
                                         :unchanged []}}))))

    (testing "a failed apply carries no :write-outcome; its own error stands"
      (is (nil? (refuse {:total-replacements 1}))))))
