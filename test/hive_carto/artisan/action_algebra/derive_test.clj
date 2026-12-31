;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.derive-test
  "Pure-helper coverage for the homoiconic extract-effect lowering
   (action-algebra.derive): COMPUTE the pure source body + the hoisted boundary
   form from source-as-data. Byte-exactness is the contract — the derived
   strings flow straight into CartoPatch ops, so any whitespace drift turns the
   golden fixture RED. Refusals must return nil so the caller falls back to the
   supplied-:proposed path (never fabricate)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.artisan.action-algebra.derive :as derive]))

(def ^:private charge-src
  "(defn charge [amount]\n  (send-payment! amount)\n  :ok)")

(deftest mechanical-golden
  (testing "single non-tail effect call -> pure tail + hoisted boundary (byte-exact)"
    (let [{:keys [pure-body boundary-body boundary-fn]}
          (derive/extract-effect-bodies {:source charge-src :effects #{:io}})]
      (is (= "(defn charge [amount]\n  :ok)" pure-body))
      (is (= "(defn charge-io [amount]\n  (send-payment! amount))" boundary-body))
      (is (= "charge-io" boundary-fn)))))

(deftest mechanical-multi-statement
  (testing "every non-tail statement hoists; the last form is the pure return"
    (let [src "(defn handle [req]\n  (log! req)\n  (audit! req)\n  (process req))"
          {:keys [pure-body boundary-body boundary-fn]}
          (derive/extract-effect-bodies {:source src :effects #{:io}})]
      (is (= "(defn handle [req]\n  (process req))" pure-body))
      (is (= "(defn handle-io [req]\n  (log! req)\n  (audit! req))" boundary-body))
      (is (= "handle-io" boundary-fn)))))

(deftest effect-suffix-and-override
  (testing "multi-effect suffix is sorted + joined"
    (is (= "charge-io-state"
           (:boundary-fn (derive/extract-effect-bodies
                          {:source charge-src :effects #{:state :io}})))))
  (testing "explicit :boundary-fn overrides the default name"
    (let [{:keys [boundary-fn boundary-body]}
          (derive/extract-effect-bodies
           {:source charge-src :effects #{:io} :boundary-fn "do-charge"})]
      (is (= "do-charge" boundary-fn))
      (is (= "(defn do-charge [amount]\n  (send-payment! amount))" boundary-body)))))

(deftest refuses-outside-mechanical-subset
  (testing "nil (fall back to supplied :proposed), never fabricate"
    (is (nil? (derive/extract-effect-bodies {:source charge-src :effects #{}}))
        "no effects declared -> no extraction intended")
    (is (nil? (derive/extract-effect-bodies {:source "(defn f [x]\n  x)" :effects #{:io}}))
        "single body form -> nothing to hoist / no pure tail")
    (is (nil? (derive/extract-effect-bodies
               {:source "(defn f\n  ([x] x)\n  ([x y] y))" :effects #{:io}}))
        "multi-arity -> no single arglist vector")
    (is (nil? (derive/extract-effect-bodies
               {:source "(defn f [{:keys [a]}]\n  (do! a)\n  a)" :effects #{:io}}))
        "destructured arglist -> boundary defn cannot reuse it verbatim")
    (is (nil? (derive/extract-effect-bodies
               {:source "(defn f [x]\n  some-sym\n  x)" :effects #{:io}}))
        "non-tail form is not a call -> not a hoistable effect statement")
    (is (nil? (derive/extract-effect-bodies {:source nil :effects #{:io}}))
        "no source")
    (is (nil? (derive/extract-effect-bodies {:source "   " :effects #{:io}}))
        "blank source")))

(deftest refuses-a-hoisted-form-reading-a-non-param-local
  (testing "a local the boundary defn would not have -> nil, never fabricate"
    (is (nil? (derive/extract-effect-bodies
               {:source "(defn f [x]\n  (let [y (inc x)] y)\n  (log! y)\n  x)" :effects #{:io}}))
        "y is let-bound elsewhere in the defn, not a param")
    (is (nil? (derive/extract-effect-bodies
               {:source "(defn f [x]\n  (log! y)\n  (loop [y x] y))" :effects #{:io}}))
        "a local bound in the tail is not in scope of the hoisted statement"))
  (testing "a local the hoisted form binds itself is fine"
    (is (= "(defn f-io [x]\n  (let [y (inc x)] (log! y)))"
           (:boundary-body (derive/extract-effect-bodies
                            {:source "(defn f [x]\n  (let [y (inc x)] (log! y))\n  x)"
                             :effects #{:io}}))))))

(deftest boundary-arglist-narrows-to-the-params-the-hoisted-forms-read
  (testing "unread params are dropped, order kept"
    (is (= "(defn f-io [b]\n  (log! b))"
           (:boundary-body (derive/extract-effect-bodies
                            {:source "(defn f [a b c]\n  (log! b)\n  (+ a c))" :effects #{:io}})))))
  (testing "a read rest param keeps its &"
    (is (= "(defn f-io [& more]\n  (log! more))"
           (:boundary-body (derive/extract-effect-bodies
                            {:source "(defn f [a & more]\n  (log! more)\n  a)" :effects #{:io}})))))
  (testing "an unread rest param drops its & too"
    (is (= "(defn f-io [a]\n  (log! a))"
           (:boundary-body (derive/extract-effect-bodies
                            {:source "(defn f [a & more]\n  (log! a)\n  more)" :effects #{:io}})))))
  (testing "no param read -> empty arglist"
    (is (= "(defn f-io []\n  (println \"hi\"))"
           (:boundary-body (derive/extract-effect-bodies
                            {:source "(defn f [a]\n  (println \"hi\")\n  a)" :effects #{:io}})))))
  (testing "a type-hinted param keeps its hint"
    (is (= "(defn f-io [^String s]\n  (log! s))"
           (:boundary-body (derive/extract-effect-bodies
                            {:source "(defn f [n ^String s]\n  (log! s)\n  n)" :effects #{:io}}))))))

;; ---------------------------------------------------------------------------
;; derive-rename-lowered — nameless satellites must not collide (SCHEMA-AA-8b)
;; ---------------------------------------------------------------------------

(deftest rename-lowered-skips-schema-satellites
  (testing "the (m/=> subj …) satellite is NOT emitted as a qn op colliding with its defn"
    (let [src (str "(ns demo)\n\n(defn foo [x] x)\n\n"
                   "(m/=> foo [:=> [:cat :int] :int])\n\n(defn caller [y] (foo y))\n")
          {:keys [lowered file-of]} (derive/derive-rename-lowered
                                     {:text src :qn "demo/foo" :new-name "bar" :rel "src/demo.clj"})
          ops (patch/flatten-patch (get lowered "demo/foo"))]
      (is (= ["demo/foo" "demo/caller"] (mapv :qn ops))
          "only the defn + caller are renamed; the satellite is skipped, not collided")
      (is (= 2 (count ops)) "no third (colliding) op for the nameless satellite")
      (is (not-any? :target ops) "the :derive path emits no positional op")
      (is (not-any? #(re-find #"=>" (str (:new-body %))) ops) "no schema body rewritten")
      (is (= #{"demo/foo" "demo/caller"} (set (keys file-of)))))))
