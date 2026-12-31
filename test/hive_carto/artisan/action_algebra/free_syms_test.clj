;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.action-algebra.free-syms-test
  "Scope-aware free/bound symbol analysis behind the extract-effect free-var
   precondition (an earlier bug report, item 1)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.action-algebra.free-syms :as fs]))

(deftest free-syms-respects-local-scope
  (testing "a call reads its args and its head; qualified symbols are vars"
    (is (= '#{log! x} (fs/free-syms '(log! x))))
    (is (= '#{x} (fs/free-syms '(clojure.core/inc x)))))
  (testing "let binds sequentially; destructuring binds every name"
    (is (= '#{inc x log!} (fs/free-syms '(let [y (inc x)] (log! y)))))
    (is (= '#{m f} (fs/free-syms '(let [{:keys [a b] :as all} m [c & d] a] (f a b c d all))))))
  (testing "fn params, a named fn, letfn, catch and for modifiers bind"
    (is (= '#{g} (fs/free-syms '(fn self [p] (g p self)))))
    (is (= '#{h} (fs/free-syms '(letfn [(a [n] (b n)) (b [n] (h n))] (a 1)))))
    (is (= '#{risky log!} (fs/free-syms '(try (risky) (catch Exception e (log! e))))))
    (is (= '#{xs pos? f} (fs/free-syms '(for [x xs :let [y (f x)] :when (pos? y)] y)))))
  (testing "quote reads nothing; case constants are not reads"
    (is (= #{} (fs/free-syms ''(a b c))))
    (is (= '#{k f g} (fs/free-syms '(case k a (f) b (g) :default))))))

(deftest bound-syms-collects-every-local
  (is (= '#{y z e} (fs/bound-syms '(do (let [y 1] y) (loop [z 2] z) (try 1 (catch Exception e e)))))))
