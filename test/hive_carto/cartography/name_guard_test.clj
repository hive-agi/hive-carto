;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.name-guard-test
  "The write guard on its own, with no resolver in front of it: whatever row
   and line it is handed, it accepts only the form that defines the name
."
  (:require [clojure.string :as str]
            [clojure.test :refer [are deftest is testing]]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.named-form :as named-form]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-carto.cartography.name-guard :as name-guard]
            [hive-shape.fs.ops :as file-ops]))

(defn- tmp! [content]
  (let [f (doto (java.io.File/createTempFile "name-guard" ".clj") .deleteOnExit)]
    (spit f content)
    (.getPath f)))

(def ^:private mentions "(ns acme.a)\n\n(defn kept [target] (inc target))\n")

(deftest a-mention-on-the-given-line-is-refused
  (let [file (tmp! mentions)
        aim  (fn [m] (name-guard/aim (merge {:op "write-form" :file file :qn "acme.a/target" :line 3} m)))]
    (doseq [[way request] {"whole form" {:new-body "(defn target [] 1)"}
                           "inner sexp" {:new-body "1" :position [3 21]}}]
      (testing way
        (let [{:keys [refusal pre-hash]} (aim request)]
          (is (str/includes? refusal file))
          (is (str/includes? refusal "line 3 holds `(defn kept [target] (inc target))`"))
          (is (= (fg/content-hash mentions) pre-hash)))))))

(deftest the-form-is-placed-by-its-name-not-by-the-line
  (let [file (tmp! "(ns acme.a)\n\n(defn kept [target] 1)\n\n(defn target [] 2)\n")]
    (is (= {:line 5 :old-body "(defn target [] 2)"}
           (dissoc (name-guard/aim {:op "write-form" :file file :qn "acme.a/target" :line 3
                                    :new-body "(defn target [] 3)"})
                   :pre-hash)))))

(deftest the-hash-is-that-of-the-text-that-was-judged
  (let [file   (tmp! "(ns acme.a)\n\n(defn target [] 2)\n")
        {:keys [pre-hash refusal]} (name-guard/aim {:op "write-form" :file file :qn "acme.a/target"
                                                    :line 3 :new-body "(defn target [] 3)"})]
    (spit file mentions)
    (is (nil? refusal))
    (is (not= pre-hash (fg/file-hash file)) "a write expecting it is refused")))

(deftest an-inner-edit-stays-inside-a-form-of-that-name
  (let [file (tmp! "(ns acme.a)\n\n(defmethod calc :a [m] m)\n\n(defn kept [] (calc 1))\n")
        at   (fn [qn position]
               (some? (:refusal (name-guard/aim {:op "write-form" :file file :qn qn :line 3
                                                 :new-body "1" :position position}))))]
    (is (false? (at "acme.a/calc" [3 24])) "the caller picked this method by its position")
    (is (false? (at "acme.a/calc::a" [3 24])))
    (is (true? (at "acme.a/calc" [5 15])) "a call to it is another form")
    (is (true? (at "acme.a/gone" [5 15])))))

(deftest what-defines-a-name
  (are [status source qn line] (= status (:status (named-form/locate source qn line)))
    :defined   "(defn target [x] x)"                           "a/target"    1
    :defined   "(defn ^{:a 1} target ^long [^long x] x)"       "a/target"    1
    :defined   "^:x (def target 1)"                            "a/target"    1
    :defined   "(defthing target 1)"                           "a/target"    1
    :defined   "(defprotocol P (target [_]))"                  "a/target"    1
    :defined   "(defprotocol P (target [_]))"                  "a/P::target" 1
    :defined   "(defrecord Box [w])"                           "a/map->Box"  1
    :other     "(deftype Dot [x])"                             "a/map->Dot"  1
    :other     "(defn kept \"target\" [target] (target 1))"    "a/target"    1
    :other     "(defmethod target :a [_] 1)"                   "a/target"    1
    :other     "(defmethod target :a [_] 1)"                   "a/target::b" 1
    :ambiguous "(defn target [] 1)\n(defn target [] 2)"        "a/target"    9
    :defined   "(defn target [] 1)\n(defn target [] 2)"        "a/target"    2
    :other     "(defn target ["                                "a/target"    1))

(deftest a-namespaced-def-and-a-lone-declare-define-a-name-nothing-else-does
  (are [status text source] (= [status text]
                               ((juxt :status (comp :text first :forms))
                                (named-form/locate source "a/target" 1)))
    :defined "(t/deftest target 1)"  "(t/deftest target 1)"
    :defined "(t/deftest target 1)"  "(def kept 1)\n(do (t/deftest target 1) (def more 1))"
    :defined "(def target 1)"        "(s/def target int?)\n(def target 1)"
    :defined "(declare target)"      "(declare target)"
    :defined "(defn target [] 1)"    "(declare target)\n(defn target [] 1)"
    :other   "(declare target kept)" "(declare target kept)"
    :other   "(t/deftest kept (t/deftest target 1))" "(t/deftest kept (t/deftest target 1))"
    :other   "(m/defmethod target :a 1)" "(m/defmethod target :a 1)")
  (testing "a call is not a definition, however its head starts"
    (doseq [head ["cfg/default-setup" "cfg/defaults" "p/defer" "d/deferred" "cfg/defined?"]]
      (is (not= :defined (:status (named-form/locate (str "(" head " target)") "a/target" 1)))
          head))))

(deftest a-form-that-cannot-be-read-counts-only-with-the-name-second
  (are [status source] (= status (:status (named-form/locate source "a/target" 1)))
    :unknown "(>defn target [x] x)"
    :unknown "(g/>defn target [x] x)"
    :other   "(>defn added [target] target)"
    :other   "(extend-type T P (target [_] 1))"
    :other   "(println target)(>defn target [x] x)"
    :other   "'(defn target [] 1)"))

(deftest a-removal-takes-out-one-form-and-no-other
  (let [source "(def a 1) (def target 2)\n(def b 3)\n"
        judge  (fn [deleted remaining]
                 (let [{:keys [status forms]} (named-form/removal-refusal
                                               source "x/target" {:deleted deleted :remaining remaining})]
                   (when status [status (mapv :text forms)])))]
    (is (nil? (judge "(def target 2)" "(def a 1)\n(def b 3)\n")))
    (is (= [:neighbour ["(def a 1)"]] (judge "(def target 2)" "(def target 2)\n(def b 3)\n")))
    (is (= [:neighbour ["(def b 3)"]] (judge "(def target 2)" "(def a 1)\n")))
    (is (= [:neighbour []] (judge "(def target 2)" source)) "nothing would go")
    (is (= :neighbour (first (judge "(def a 1)" "(def target 2)\n(def b 3)\n"))))))

(deftest a-refusal-names-no-cause-it-does-not-know
  (let [text (fn [row] (named-form/refusal "write-form" "a/target" "/f.clj" {:status :other :forms [] :row row}))]
    (is (str/includes? (text :changed) "other bytes"))
    (is (str/includes? (text :not-known) "is not known"))
    (is (str/includes? (text :same) "is not known"))
    (doseq [row [nil :same :not-known]]
      (is (not (str/includes? (text row) "another checkout")) (pr-str row)))))

(deftest a-transaction-op-takes-out-only-the-defining-form
  (let [source "(ns acme.a)\n\n(do (defn target [x] x) (defn kept [] 1))\n"]
    (doseq [[verb op] {"write-form"  [:patch/replace-form {:new-body "(defn target [] 1)"}]
                       "delete-form" [:patch/delete-form {}]
                       "delete-form with its comments"
                       [:patch/delete-form {:with-leading-comments? true}]}]
      (testing verb
        (let [file (tmp! source)
              [variant extra] op
              result (patch-apply/execute-op!
                      (patch/carto-patch variant (merge {:qn "acme.a/target" :file file} extra)))]
          (is (nil? (:ok result)) (pr-str result))
          (is (= source (slurp file))))))))

(deftest a-single-file-verb-takes-out-only-the-defining-form
  (let [source "(ns acme.a)\n\n(do (defn target [x] x) (defn kept [] 1))\n"
        file   (tmp! source)]
    (is (str/includes? (:error (name-guard/by-name! "delete-form" file-ops/delete-form-file
                                                    {:file file :qn "acme.a/target"}))
                       "inside another form"))
    (is (= source (slurp file)))
    (testing "a call that names no form is not judged"
      (is (true? (:ok (name-guard/by-name! "delete-form" file-ops/delete-form-file
                                           {:file file :target-line 3}))))
      (is (= "(ns acme.a)\n" (slurp file))))))
