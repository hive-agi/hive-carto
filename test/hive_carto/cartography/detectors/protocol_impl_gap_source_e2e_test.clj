;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.protocol-impl-gap-source-e2e-test
  "End to end: `carto-source` on a defprotocol, resolved through a real
   :carto store.

   The pick-source trifecta proves the pure seam. This proves the whole read
   path the detector takes when it is given only a qn and a scope:

     cq/carto-source {:qn :scope}
       -> carto-definition -> resolve-qn -> entry-query -> vectordb-facade
       -> runtime port :memory/store -> IMemoryStore (the stub below)
       -> snippet->location -> the file on disk -> read-form-file

   The stub is an `IMemoryStore` installed on the :memory/store host port,
   the same seam the production host fills. It holds the protocol's index
   entry with an ELIDED snippet, so a test that passes cannot have read the
   snippet: the method signatures exist only in the file on disk."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.artisan.carto.read.definition :as defin]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.protocol-impl-gap :as gap]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.ports :as proto]))

(def ^:private scope "proto-e2e-scope")
(def ^:private proto-qn "fixture.proto/IThing")

(def ^:private source
  (str "(ns fixture.proto)\n"
       "\n"
       "(defn helper [x] (inc x))\n"
       "\n"
       "(defprotocol IThing\n"
       "  \"A protocol with three methods, one of them multi-arity.\"\n"
       "  (-alpha [this])\n"
       "  (-beta [this x] [this x y])\n"
       "  (-gamma [this] \"documented\"))\n"
       "\n"
       "(defrecord Partial []\n"
       "  IThing\n"
       "  (-alpha [_] :a))\n"))

(def ^:private elided-snippet
  "What the index holds for the protocol: signature line, then the marker."
  (str "(defprotocol IThing\n    " defin/elision-marker "\n"))

(defn- temp-source-file []
  (let [f (java.io.File/createTempFile "proto-e2e" ".clj")]
    (.deleteOnExit f)
    (spit f source)
    (.getAbsolutePath f)))

;; -----------------------------------------------------------------------------
;; A real IMemoryStore over an atom, filtering the way a backend does:
;; every requested tag present, and project-id matched when one is given.
;; -----------------------------------------------------------------------------

(defrecord AtomStore [rows queries]
  proto/IMemoryStore
  (connect! [_ _] :ok)              (disconnect! [_] :ok)
  (connected? [_] true)             (health-check [_] {:healthy? true})
  (add-entry! [_ e] (swap! rows assoc (:id e) e) (:id e))
  (get-entry [_ id] (get @rows id))
  (update-entry! [_ _ _] nil)       (delete-entry! [_ id] (swap! rows dissoc id) nil)
  (query-entries [_ {:keys [tags project-id limit]}]
    (swap! queries conj {:tags tags :project-id project-id})
    (->> (vals @rows)
         (filter #(every? (set (:tags %)) tags))
         (filter #(or (nil? project-id) (= project-id (:project-id %))))
         (take (or limit 100))
         vec))
  (search-similar [_ _ _] [])       (supports-semantic-search? [_] false)
  (cleanup-expired! [_] 0)          (entries-expiring-soon [_ _ _] [])
  (find-duplicate [_ _ _ _] nil)
  (store-status [_] {:backend :atom-stub})
  (reset-store! [_] (reset! rows {}) :ok))

(defn- proto-entry [file]
  {:id         "proto-ithing"
   :type       "snippet"
   :project-id scope
   :content    elided-snippet
   :tags       ["carto" "ns:fixture.proto" (str "qn:" proto-qn)
                (str "file:" file) "form:defprotocol"]})

(def ^:dynamic *store* nil)

(use-fixtures :each
  (fn [t]
    (resolve/clear-qn-cache!)
    (let [store (->AtomStore (atom {}) (atom []))
          file  (temp-source-file)]
      (proto/add-entry! store (proto-entry file))
      (binding [*store* (assoc store :file file)]
        (ports/with-ports {:memory/store (fn [_slot] store)}
          (try (t) (finally (resolve/clear-qn-cache!))))))))

;; =============================================================================

(deftest the-index-snippet-alone-has-no-body
  (testing "precondition: the stored snippet is elided, so reading it is useless"
    (let [row (first (cq/carto-definition {:qn proto-qn :scope scope}))]
      (is (= (:file *store*) (:file row)) "the store resolved the qn to the file")
      (is (true? (cq/body-elided? (:content row))))
      (is (not (str/includes? (str (:content row)) "-beta"))))))

(deftest carto-source-resolves-a-defprotocol-through-the-store
  (let [src (cq/carto-source {:qn proto-qn :scope scope})]
    (testing "no :file given: the qn is resolved through the :carto store"
      (is (seq @(:queries *store*)) "the store was actually queried")
      (is (some #(= "ns:fixture.proto" %) (mapcat :tags @(:queries *store*)))))
    (testing "the verbatim defprotocol form comes back, and only it"
      (is (string? src))
      (is (str/starts-with? src "(defprotocol IThing"))
      (is (str/includes? src "(-beta [this x] [this x y])"))
      (is (str/includes? src "(-gamma [this] \"documented\")"))
      (is (not (str/includes? src "defrecord")))
      (is (not (str/includes? src "helper")))
      (is (false? (cq/body-elided? src))))))

(deftest unknown-protocol-is-nil-not-a-throw
  (is (nil? (cq/carto-source {:qn "fixture.proto/INope" :scope scope}))))

(deftest detector-reads-the-protocol-through-carto-source
  (testing "protocol-signatures parses the verbatim body, not the elided snippet"
    (is (= {"-alpha" ["[this]"]
            "-beta"  ["[this x]" "[this x y]"]
            "-gamma" ["[this]"]}
           (#'gap/protocol-signatures proto-qn scope))))
  (testing "with an elided snippet alone the detector would have seen nothing"
    (is (= {} (#'gap/extract-method-sigs elided-snippet)))))
