;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.locate-leaf-test
  "Trifecta for dialect-polymorphic qn->leaf resolution.

   Facets:
   - Synth    : qn->key-path property from schema (hive-schemas.test).
   - Golden   : locate-key-path navigation table (nested / '~' / vector /
                miss / depth-cap) + locate-leaf dispatch per form: tag.
   - Property : index<->locate agreement — every :edn-* node parse-edn-tree
                emits is locatable by its own :name, and the located value
                text starts with the node's (truncated) :body-str."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-schemas.test :as st]
            [hive-carto.carto-editing.locate-leaf :as ll]
            [hive-shape.parse.edn :as pe]))

;; =============================================================================
;; Synth — schema-driven property (scalar out => no map mutation facet)
;; =============================================================================

(st/deftrifecta-from-schema qn->key-path-synth
  hive-carto.carto-editing.locate-leaf/qn->key-path
  {:in  [:string {:min 1}]
   :out :string
   :rel (fn [qn out]
          (let [i (.lastIndexOf ^String qn "/")]
            (if (neg? i)
              (= out qn)
              (= out (subs qn (inc i))))))
   :mutation false
   :num-tests 200})

;; =============================================================================
;; Golden — locate-key-path navigation
;; =============================================================================

(def ^:private sample
  "{:services {:scheduler {:enabled false}\n             :nats {:url \"x\"}}\n :hive/memory-store {:embedding 1}\n :top [1 2 3]}")

(deftest locate-key-path-golden
  (testing "nested leaf"
    (let [r (pe/locate-key-path sample ":services>:scheduler>:enabled")]
      (is (= "false" (:val-str r)))
      (is (= ":enabled" (:key-str r)))))
  (testing "mid-spine map node"
    (is (= "{:url \"x\"}" (:val-str (pe/locate-key-path sample ":services>:nats")))))
  (testing "'/'-containing key ('~'-encoded, matched via encode not decode)"
    (is (= "1" (:val-str (pe/locate-key-path sample ":hive~memory-store>:embedding")))))
  (testing "vector value"
    (is (= "[1 2 3]" (:val-str (pe/locate-key-path sample ":top")))))
  (testing "miss and junk are nil, never throw"
    (is (nil? (pe/locate-key-path sample ":services>:nope")))
    (is (nil? (pe/locate-key-path "not-a-map" ":k")))
    (is (nil? (pe/locate-key-path sample "")))
    (is (nil? (pe/locate-key-path "{:a {" ":a")))))

(deftest locate-key-path-depth-cap
  (testing "paths below the walk bound are not located (index agreement)"
    (let [deep "{:a {:b {:c {:d 1}}}}"]
      (is (some? (pe/locate-key-path deep ":a>:b>:c>:d")))
      (is (nil?  (pe/locate-key-path deep ":a>:b>:c>:d" {:max-depth 1}))))))

;; =============================================================================
;; Property — index<->locate agreement over the same source
;; =============================================================================

(deftest index-locate-agreement
  (let [srcs [sample
              "{:defaults {:kg-backend :datascript}\n :memory {:stores {:chroma {:port 59595}}}}"
              "#:pfx{:alpha {:beta 2}}"]]
    (doseq [src srcs
            node (:nodes (pe/parse-edn-tree src))
            :when (not= :edn-file (:type node))]
      (let [r (pe/locate-key-path src (:name node))]
        (is (some? r) (str "unlocatable indexed node: " (:name node)))
        (when r
          (is (str/starts-with? (:val-str r) (:body-str node))
              (str "value drift for " (:name node))))))))

;; =============================================================================
;; Golden — locate-leaf dialect dispatch
;; =============================================================================

(defn- tmp-file! [suffix content]
  (let [f (java.io.File/createTempFile "locate-leaf" suffix)]
    (spit f content)
    (.deleteOnExit f)
    (.getAbsolutePath f)))

(deftest dispatch-default-clj
  (testing ":default = named top-level form (whole-form loc, no :leaf?)"
    (let [path  (tmp-file! ".clj" "(ns t.core)\n(defn hello [] :ok)\n")
          entry {:tags ["carto" "form:defn" "ns:t.core" "line:2"]}
          loc   (ll/locate-leaf entry "t.core/hello" path)]
      (is (= 2 (:line loc)))
      (is (str/starts-with? (:form-text loc) "(defn hello"))
      (is (not (:leaf? loc))))))

(deftest dispatch-edn-entry
  (testing ":edn-entry = key-path leaf with splice coordinates"
    (let [path  (tmp-file! ".edn" "{:services {:scheduler {:enabled false}}}")
          entry {:tags ["carto" "form:edn-entry" "ns:cfg.edn" "line:1"]}
          loc   (ll/locate-leaf entry "cfg.edn/:services>:scheduler>:enabled" path)]
      (is (:leaf? loc))
      (is (= "false" (:form-text loc)))
      (is (pos-int? (:target-line loc)))
      (is (pos-int? (:target-col loc))))))

(deftest dispatch-edn-fallback-on-drift
  (testing "edn method falls back to :default semantics when the path is gone"
    (let [path  (tmp-file! ".edn" "{:other 1}")
          entry {:tags ["carto" "form:edn-entry" "ns:cfg.edn" "line:1"]}
          loc   (ll/locate-leaf entry "cfg.edn/:services>:gone" path)]
      (is (or (nil? loc) (not (:leaf? loc)))))))