;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.form-ops-key-position-test
  "Regression for the write-form inline-patch KEY-clobber.

   An inline patch aimed inside a large map literal resolved to a map KEY and
   replaced it. The write answered ok, the file still parsed, clj-kondo stayed
   clean, and the damage only surfaced later as a malli :invalid-schema during
   an unrelated macroexpansion.

   Contracts pinned here:
   - a key-position coordinate is REFUSED at the MCP boundary and the file on
     disk is byte-identical afterwards
   - the refusal names the key and the value coordinate the caller meant
   - a value-position write still applies AND reports what it overwrote"
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-carto.artisan.carto.apply.interceptors :as carto-interceptors]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-shape.core]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(def ^:private src-registry
  "Line map: `(ns ...)` 1, `(def reg` 3, `{:alpha` 4, `:beta` 5, `:gamma` 6.
   Cols: keys at 4, values at 11."
  (str "(ns my.app.registry)\n\n"
       "(def reg\n"
       "  {:alpha [:map [:a :int]]\n"
       "   :beta  [:map [:b :int]]\n"
       "   :gamma [:map [:c :int]]})\n"))

(defn- temp-clj-file
  [content]
  (let [f (doto (java.io.File/createTempFile "form-ops-key-pos-" ".clj") .deleteOnExit)]
    (spit f content)
    (.getAbsolutePath f)))

(defn- result-text
  [result]
  (or (:text result) (pr-str result)))

(defn- write!
  "Drive handle-write-form down the single-file branch (KG forced to miss)."
  [path line col body]
  (with-redefs [carto-interceptors/resolve-form-location*
                (constantly {:resolved/miss :resolved/qn-not-indexed})]
    (form-ops/handle-write-form {:qn          "my.app.registry/reg"
                                 :file        path
                                 :new-body    body
                                 :target-line line
                                 :target-col  col
                                 :scope       "hive-carto"})))

;; =============================================================================
;; kp1 — the refusal, and the file it did not touch
;; =============================================================================

(deftest key-position-inline-patch-is-refused-and-writes-nothing
  (let [path (temp-clj-file src-registry)
        res  (write! path 5 4 "[:map [:b :string]]")
        text (result-text res)]
    (testing "refused"
      (is (str/includes? text "KEY"))
      (is (str/includes? text ":beta")))
    (testing "and the coordinate the caller meant is offered"
      (is (str/includes? text "5:11")))
    (testing "the file is byte-identical — no silent half-write"
      (is (= src-registry (slurp path))))))

;; =============================================================================
;; kp2 — the guard is narrow, and the applied write now echoes what it ate
;; =============================================================================

(deftest value-position-inline-patch-applies-and-echoes-the-replaced-node
  (let [path (temp-clj-file src-registry)
        res  (write! path 5 11 "[:map [:b :string]]")
        text (result-text res)
        on-disk (slurp path)]
    (testing "applied"
      (is (str/includes? on-disk ":beta  [:map [:b :string]]"))
      (testing "without disturbing its neighbours"
        (is (str/includes? on-disk ":alpha [:map [:a :int]]"))
        (is (str/includes? on-disk ":gamma [:map [:c :int]]"))))
    (testing "the response carries the source of the node it overwrote"
      (is (str/includes? text "\"replaced\":"))
      (is (str/includes? text "[:map [:b :int]]")))))
