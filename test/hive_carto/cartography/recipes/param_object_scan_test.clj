;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipes.param-object-scan-test
  "Coverage for the `parameter-object` recipe: what the detector finds, what it
   refuses, and the PREVIEW-ONLY contract of the suggestion.

   The recipe is a signature change, so the tests pin three separate things:
   the detection truth table, the offered edit (destructuring the forwarded
   prefix, body untouched), and the fact that the offered edit sits BELOW the
   apply pipeline's auto-approve threshold — a preview shows it, an apply at
   the default threshold leaves it alone, and only an explicit opt-in mutates."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.recipes.param-object-scan :as po]
            [hive-carto.cartography.recipes.core :as registry]
            [hive-carto.cartography.recipes.apply-harness :as harness]
            [hive-carto.cartography.recipes.builtin]))

;; =============================================================================
;; Fixture namespace
;; =============================================================================

(def ^:private fixture
  "A whole namespace covering every path the scanner distinguishes: a forwarded
   group (the hit), a wide arity with no forwarding (the smell), a group broken
   by an `&` rest param, a multi-arity defn, and an already-destructured prefix."
  (str "(ns fixture.param-object)\n"
       "\n"
       ";; forward: the leading four are handed to one call, in order\n"
       "(defn place-order [customer sku qty price]\n"
       "  (db/insert! :orders {:customer customer :sku sku :qty qty :price price}))\n"
       "\n"
       ";; forwarded, but only a 3-prefix of a wider vector\n"
       "(defn ship-to [street city zip carrier]\n"
       "  (label/print street city zip))\n"
       "\n"
       "" ;; wide and unforwarded: a smell, no suggested body\n"
       "(defn render [a b c d e] (+ a b))\n"
       "\n"
       ";; group broken by an `&` rest param: review-only\n"
       "(defn log-lines [level ns-name line-no msg & more]\n"
       "  (emit level ns-name line-no msg))\n"
       "\n"
       ";; multi-arity: several param vectors, review-only\n"
       "(defn area\n"
       "  ([w h depth] (area w h depth nil))\n"
       "  ([w h depth unit] (geom/volume w h depth unit)))\n"
       "\n"
       ";; already destructured: the flat symbol prefix stops at the map\n"
       "(defn draw [{:keys [x y]} w h q]\n"
       "  (canvas/rect x y w h))\n"))

(defn- hits-of
  "Hits `source` yields, in file order."
  [source]
  (po/scan-source source))

(defn- hit-named
  "The hit whose enclosing defn is named `n`."
  [source n]
  (first (filter #(= n (:enclosing-fn %)) (hits-of source))))

(defn- kind-of [source n] (get-in (hit-named source n) [:classification :kind]))

;; =============================================================================
;; Detection
;; =============================================================================

(deftest detects-a-forwarded-leading-group
  (testing "the defn whose prefix is handed on as one contiguous, in-order group"
    (let [hit (hit-named fixture "place-order")]
      (is (some? hit))
      (is (= :leading-group-forwarded (:kind (:classification hit))))
      (is (= ["customer" "sku" "qty" "price"]
             (get-in hit [:classification :details :group]))))))

(deftest detects-a-short-prefix-of-a-wider-vector
  (testing "the group is the forwarded argument PREFIX, not the whole vector"
    (is (= :leading-group-forwarded (kind-of fixture "ship-to")))
    (is (= ["street" "city" "zip"]
           (get-in (hit-named fixture "ship-to")
                   [:classification :details :group])))))

(deftest wide-unforwarded-arity-is-a-smell-with-no-body
  (testing "no group → review-only, and the reason names the arity"
    (let [hit (hit-named fixture "render")]
      (is (= :positional-arity-smell (:kind (:classification hit))))
      (is (nil? (get-in hit [:suggestion :new-body])))
      (is (str/includes? (get-in hit [:suggestion :reason]) "5")))))

(deftest a-narrow-unforwarded-defn-is-not-a-candidate
  (testing "three positional params still read as (f a b c)"
    (is (nil? (hit-named "(ns a)\n(defn small [a b c] (str a))\n" "small")))))

;; =============================================================================
;; Refusals — a group that exists but cannot be folded mechanically
;; =============================================================================

(deftest rest-param-blocks-the-fold
  (testing "an `&` after the group means the group is not a closed prefix"
    (let [hit (hit-named fixture "log-lines")]
      (is (= :param-map-needs-review (:kind (:classification hit))))
      (is (nil? (get-in hit [:suggestion :new-body])))
      (is (str/includes? (get-in hit [:suggestion :reason]) "&")))))

(deftest multi-arity-blocks-the-fold
  (testing "only one of the param vectors is in play"
    (let [hit (hit-named fixture "area")]
      (is (= :param-map-needs-review (:kind (:classification hit))))
      (is (nil? (get-in hit [:suggestion :new-body]))))))

(deftest an-existing-destructuring-prefix-blocks-the-fold
  (testing "`{:keys [x y]}` in the prefix would nest a :keys shorthand"
    (let [hit (hit-named fixture "draw")]
      (is (= :param-map-needs-review (:kind (:classification hit))))
      (is (nil? (get-in hit [:suggestion :new-body]))))))

;; =============================================================================
;; The offered rewrite (preview)
;; =============================================================================

(deftest suggestion-folds-the-group-and-leaves-the-body-alone
  (let [body (get-in (hit-named fixture "place-order") [:suggestion :new-body])]
    (testing "the prefix becomes one :keys map"
      (is (str/includes? body "(defn place-order [{:keys [customer sku qty price]}]")))
    (testing "the forwarding call keeps its positional arguments"
      (is (str/includes? body "(db/insert! :orders {:customer customer :sku sku")))
    (testing "params outside the group stay positional"
      (is (str/includes? (get-in (hit-named fixture "ship-to")
                                 [:suggestion :new-body])
                         "[{:keys [street city zip]} carrier]")))))

(deftest a-previewed-body-parses-and-keeps-its-wrappers
  (let [rewritten (harness/apply-recipe-to-source :parameter-object fixture
                                                  {:threshold po/preview-confidence})]
    (is (harness/parses? rewritten))
    (is (harness/defn-wrapper-preserved? fixture rewritten))
    (testing "review-only sites keep their untouched source"
      (is (str/includes? rewritten "(defn log-lines [level ns-name line-no msg & more]")))))

;; =============================================================================
;; PREVIEW-ONLY contract
;; =============================================================================

(deftest preview-confidence-sits-under-the-auto-approve-threshold
  (testing "the offered edit is visible to a preview but not applied by default"
    (is (< po/preview-confidence 0.85))
    (is (= [] (harness/approved-matches
               (harness/scan-matches :parameter-object fixture))))
    (is (= 2 (count (harness/approved-matches
                     (harness/scan-matches :parameter-object fixture)
                     po/preview-confidence))))))

(deftest the-default-apply-leaves-a-signature-change-alone
  (testing "an apply at the default threshold is a no-op here"
    (is (= fixture (harness/apply-recipe-to-source :parameter-object fixture)))))

(deftest the-explicit-opt-in-rewrites-only-the-forwarded-groups
  (let [out (harness/apply-recipe-to-source :parameter-object fixture
                                            {:threshold po/preview-confidence})]
    (is (str/includes? out "[{:keys [customer sku qty price]}]"))
    (is (str/includes? out "[{:keys [street city zip]} carrier]"))
    (testing "the smell and every refusal are untouched"
      (is (str/includes? out "(defn render [a b c d e]"))
      (is (str/includes? out "(defn area\n  ([w h depth]"))
      (is (str/includes? out "(defn draw [{:keys [x y]} w h q]")))))

;; =============================================================================
;; Gates
;; =============================================================================

(deftest unparseable-source-yields-no-hits
  (is (= [] (po/scan-source "(defn broken ["))))

(deftest scan-file-reports-a-missing-path-loudly
  (is (some? (:error (po/scan-file {}))))
  (is (some? (:error (po/scan-file {:file "/nonexistent/nope.clj"})))))

(deftest scan-file-reads-a-real-file
  (let [tmp (doto (java.io.File/createTempFile "param-object" ".clj")
              (.deleteOnExit))
        path (.getAbsolutePath tmp)]
    (spit tmp "(ns probe)\n(defn f [a b c d] (g a b c d))\n")
    (let [hit (first (po/scan-file {:file path}))]
      (is (= path (:file hit)))
      (is (= ["a" "b" "c" "d"] (get-in hit [:classification :details :group]))))))

;; =============================================================================
;; Registration
;; =============================================================================

(deftest recipe-is-registered-preview-only
  (testing "the recipe is discoverable by name, beside the builtins"
    (let [entry (registry/get-recipe "parameter-object")]
      (is (some? entry))
      (is (fn? (:scan-fn entry)))
      (is (seq (:patterns entry)))
      (is (true? (:preview-only entry)))))
  (testing "it declares no :require — nothing in the source gets a new call"
    (is (nil? (:require-by-kind (registry/get-recipe "parameter-object"))))))
