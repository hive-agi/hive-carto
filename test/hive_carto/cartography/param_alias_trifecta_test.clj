(ns hive-carto.cartography.param-alias-trifecta-test
  "Per-command alias folding: raw-splice file_path/text, ns-edit alias."
  (:require [clojure.test.check.generators :as gen]
            [hive-carto.cartography.param-alias]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private cases
  {:raw-splice-aliases   ["raw-splice" {:file-path "/a.clj" :text "x" :start-line 1}]
   :raw-splice-canonical ["raw-splice" {:file "/a.clj" :new-text "x"}]
   :raw-splice-both      ["raw-splice" {:file "/a.clj" :file-path "/b.clj"}]
   :ns-edit-alias        ["ns-edit" {:op "add-require" :ns "a.b" :alias "ab"}]
   :ns-edit-both         ["ns-edit" {:op "add-require" :ns "a.b" :alias "x" :as "ab"}]
   :ensure-require-alias ["ensure-require" {:file "/a.clj" :ns "a.b" :alias "ab"}]
   :ensure-require-both  ["ensure-require" {:file "/a.clj" :ns "a.b" :alias "x" :as "ab"}]
   :other-command        ["write-form" {:file-path "/a.clj" :text "x"}]
   :no-command           [nil {:text "x"}]
   :non-map              ["raw-splice" "not-a-map"]})

(def ^:private gen-args
  (gen/tuple (gen/elements ["raw-splice" "ns-edit" "ensure-require" "write-form" nil])
             (gen/map (gen/elements [:file :file-path :text :new-text :alias :as :op])
                      gen/string-alphanumeric
                      {:max-elements 4})))

(deftrifecta fold-command-aliases-contract
  hive-carto.cartography.param-alias/fold-command-aliases
  {:golden-path "test/golden/hive-carto/param-alias-fold.edn"
   :cases       cases
   :apply?      true
   :gen         gen-args
   :mutations   [["no-op" (fn [_ p] p)]
                 ["alias-overwrites-canonical"
                  (fn [command p]
                    (if (and (map? p) (= "raw-splice" command))
                      (cond-> p
                        (contains? p :file-path) (assoc :file (:file-path p))
                        (contains? p :text)      (assoc :new-text (:text p)))
                      p))]
                 ["keeps-alias-key"
                  (fn [command p]
                    (if (and (map? p) (= "ns-edit" command) (contains? p :alias)
                             (not (contains? p :as)))
                      (assoc p :as (:alias p))
                      p))]
                 ;; The 2026-09-01 bug: ensure-require left :alias unfolded,
                 ;; so the handler (which reads only :as) wrote a bare require.
                 ["ensure-require-drops-alias"
                  (fn [command p]
                    (if (and (map? p) (= "ns-edit" command) (contains? p :alias)
                             (not (contains? p :as)))
                      (-> p (assoc :as (:alias p)) (dissoc :alias))
                      (if (and (map? p) (= "raw-splice" command))
                        (cond-> p
                          (and (contains? p :file-path) (not (contains? p :file)))
                          (-> (assoc :file (:file-path p)) (dissoc :file-path))
                          (and (contains? p :text) (not (contains? p :new-text)))
                          (-> (assoc :new-text (:text p)) (dissoc :text)))
                        p)))]]})
