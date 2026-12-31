;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.plan.ns-form-test
  "Libspec + ns-form rendering for a generated namespace.

   `libspec-str` is TOTAL and must stay that way: it builds the string directly
   and never parses what it produced. Callers hand it unvalidated bindings, and
   the refusal belongs to the emit gate downstream — `emit/checked-source`
   classifies a delimiter-smuggling alias as :formula/unparsable. A renderer
   that throws instead reaches that gate as an uncaught exception and takes the
   refusal out of the closed FormulaFault taxonomy.

   That is not hypothetical: rendering through `hive-shape.emit.ns-spec/
   spec->str` was tried and reverted, because it formats via cljfmt and cljfmt
   parses. It threw on exactly the input the security test feeds.

   hive-shape 0.2.58 made spec->str total, and it now returns exactly these
   strings — so the throw is no longer the reason to keep rendering here.
   Measured on the 0.2.58 jar, it costs ~215us per libspec against ~0.5us for
   direct construction, and it is total only by rescuing to pr-str. carto
   keeps its own renderer for those two reasons. The assertions below stay the
   guard on totality either way."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.plan.ns-form :as ns-form]))

;; =============================================================================
;; libspec-str
;; =============================================================================

(deftest libspec-str-renders-each-libspec-shape
  (is (= "[clojure.string :as str]"
         (ns-form/libspec-str {:ns "clojure.string" :as "str"})))
  (is (= "[malli.core :refer [=>]]"
         (ns-form/libspec-str {:ns "malli.core" :refer ["=>"]})))
  (is (= "[a.b.c :as c :refer [x y]]"
         (ns-form/libspec-str {:ns "a.b.c" :as "c" :refer ["x" "y"]}))))

(deftest an-unaliased-require-gets-the-last-segment-as-its-alias
  (testing "a relocated form reaches its callees through an alias, so one is
            always supplied"
    (is (= "[clojure.string :as string]"
           (ns-form/libspec-str {:ns "clojure.string"})))
    (is (= "[shop :as shop]" (ns-form/libspec-str {:ns "shop"}))))
  (testing "but a refer-only require is left unaliased"
    (is (= "[malli.core :refer [=>]]"
           (ns-form/libspec-str {:ns "malli.core" :refer ["=>"]})))))

(deftest libspec-str-is-total-and-renders-injection-verbatim
  (testing "a delimiter smuggled through :as is RENDERED, not thrown on — the
            emit gate is what refuses it, as :formula/unparsable"
    (is (= "[clojure.string :as s]]"
           (ns-form/libspec-str {:ns "clojure.string" :as "s]"}))))
  (testing "and through :ns, and through :refer"
    (is (= "[a.b] :as x]" (ns-form/libspec-str {:ns "a.b]" :as "x"})))
    (is (= "[a.b :refer [x]]]"
           (ns-form/libspec-str {:ns "a.b" :refer ["x]"]}))))
  (testing "build-ns-form carries the same totality to the whole ns form"
    (is (string? (ns-form/build-ns-form
                  "acme.gen" [{:ns "clojure.string" :as "s]"}])))))

;; =============================================================================
;; build-ns-form
;; =============================================================================

(deftest build-ns-form-sorts-requires-and-accepts-bare-strings
  (is (= "(ns shop.new)" (ns-form/build-ns-form "shop.new" [])))
  (is (= (str "(ns shop.new\n"
              "  (:require [a.b :as b]\n"
              "            [clojure.string :as str]\n"
              "            [malli.core :refer [=>]]))")
         (ns-form/build-ns-form "shop.new"
                                [{:ns "malli.core" :refer ["=>"]}
                                 {:ns "clojure.string" :as "str"}
                                 {:ns "a.b"}])))
  (testing "a bare string is the back-compat spelling of {:ns s}"
    (is (= "(ns shop.new\n  (:require [clojure.string :as string]))"
           (ns-form/build-ns-form "shop.new" ["clojure.string"])))))
