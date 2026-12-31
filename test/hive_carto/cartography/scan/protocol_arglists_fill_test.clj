;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.protocol-arglists-fill-test
  "[CARTO-PROTOCOL-ARGLISTS-FLIP] an earlier bug report.

   clojure-lsp answers a defprotocol method with :arglists [], so a full
   scan rendered it \"(def m)\" while degraded and incremental scans render
   the same var, under the same entry id, as \"(defn m [this])\".
   `collect/fill-protocol-method-arglists` gives the LSP row kondo's
   arglists, so every scan mode renders byte-identical entry content."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.scan.collect :as collect]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private kondo-method
  {:ns 'a.proto :name 'm :defined-by 'clojure.core/defprotocol
   :arglists ["[this]"] :row 3})

(def ^:private fill-args-gen
  "[lsp kondo]: LSP rows for fixture vars, some with empty arglists, and
   kondo rows that may or may not define each as a protocol method."
  (gen/fmap
   (fn [specs]
     (let [rows (map-indexed
                 (fn [i [lsp-empty? kondo-kind]]
                   (let [nm (symbol (str "m" i))]
                     {:lsp   {:ns "fx" :name (str nm)
                              :arglists (if lsp-empty? [] ["[a b]"])
                              :i i :lsp-empty? lsp-empty? :kondo-kind kondo-kind}
                      :kondo (case kondo-kind
                               :method {:ns 'fx :name nm :defined-by 'clojure.core/defprotocol
                                        :arglists ["[this]"]}
                               :defn   {:ns 'fx :name nm :defined-by 'clojure.core/defn
                                        :arglists ["[x]"]}
                               nil)}))
                 specs)]
       [(mapv :lsp rows) (vec (keep :kondo rows))]))
   (gen/vector (gen/tuple gen/boolean (gen/elements [:method :defn :none])) 1 8)))

(defn- fill-holds?
  "Oracle from the generator's own tags: order and count kept; a row gets
   [\"[this]\"] exactly when it was empty and kondo defines it as a method,
   otherwise its arglists are untouched."
  [out]
  (boolean
   (and (vector? out)
        (= (range (count out)) (map :i out))
        (every? (fn [{:keys [lsp-empty? kondo-kind arglists]}]
                  (cond
                    (and lsp-empty? (= :method kondo-kind)) (= ["[this]"] arglists)
                    lsp-empty?                              (= [] arglists)
                    :else                                   (= ["[a b]"] arglists)))
                out))))

(deftrifecta protocol-method-arglists-fill
  hive-carto.cartography.scan.collect/fill-protocol-method-arglists
  {:golden-path "test/golden/cartography/scan/protocol-method-arglists-fill.edn"
   :cases {:empty-filled   [[{:ns "a.proto" :name "m" :arglists [] :row 3}] [kondo-method]]
           :symbol-keys    [[{:ns 'a.proto :name 'm :arglists [] :row 3}] [kondo-method]]
           :already-set    [[{:ns 'a.proto :name 'm :arglists ["[self]"] :row 3}] [kondo-method]]
           :no-kondo       [[{:ns 'a.proto :name 'm :arglists [] :row 3}] []]
           :header-ignored [[{:ns 'a.proto :name 'P :arglists [] :row 2}]
                            [{:ns 'a.proto :name 'P :defined-by 'clojure.core/defprotocol
                              :arglists [] :row 2}]]
           :non-protocol   [[{:ns 'a.proto :name 'm :arglists [] :row 3}]
                            [(assoc kondo-method :defined-by 'clojure.core/defrecord)]]
           :cljs-method    [[{:ns 'a.proto :name 'm :arglists [] :row 3}]
                            [(assoc kondo-method :defined-by 'cljs.core/defprotocol)]]}
   :apply? true
   :gen fill-args-gen
   :pred fill-holds?
   :property-type :pred-fn
   :num-tests 100
   :mutations [["leave LSP rows as they are" (fn [lsp _] (vec lsp))]
               ["overwrite non-empty arglists too"
                (fn [lsp kondo]
                  (let [by (into {} (map (fn [vd] [[(str (:ns vd)) (str (:name vd))] (:arglists vd)]))
                                 (filter #(= 'clojure.core/defprotocol (:defined-by %)) kondo))]
                    (mapv #(if-let [a (by [(str (:ns %)) (str (:name %))])] (assoc % :arglists a) %) lsp)))]
               ["fill from any kondo row, not only protocol methods"
                (fn [lsp kondo]
                  (let [by (into {} (map (fn [vd] [[(str (:ns vd)) (str (:name vd))] (:arglists vd)])) kondo)]
                    (mapv #(let [a (by [(str (:ns %)) (str (:name %))])]
                             (if (and (seq a) (empty? (:arglists %))) (assoc % :arglists a) %))
                          lsp)))]]})

(deftest full-and-degraded-render-the-same-content
  (testing "the LSP row, once filled, renders as the kondo row does"
    (let [lsp     [{:ns 'a.proto :name 'm :arglists [] :row 3}]
          filled  (collect/fill-protocol-method-arglists lsp [kondo-method])
          content #(get-in (collect/var-defs->entries % nil "a.proto") ["a.proto/m" :content])]
      (is (= "(def m)" (content lsp)) "the flip this card names")
      (is (= "(defn m [this])" (content filled)))
      (is (= (content [kondo-method]) (content filled))))))
