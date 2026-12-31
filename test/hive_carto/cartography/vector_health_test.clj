;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.vector-health-test
  "[CARTO-SEMANTIC-DOWN] action 4.

   A :carto collection created at one width and an embedder routed at another
   is the state that made semantic-grep read as dead during the 2560-d
   migration. The probe must name that state, and never confuse it with an
   honest 'could not check'.

   THE DEFECT THIS PINS. store-status is allowed to answer the CONFIGURED
   width, and qdrant's does (hive-qdrant store.clj: (:vector-size config
   default-vector-size)). Config and embedder both moving to 2560 against a
   live 768 collection is exactly the migration this card exists for, and a
   probe that compares the two numbers calls it a pass. So there are two
   arms: a MEASURED collection width can pass, a config-only one cannot.

   Everything goes through the injected runtime ports: a stub :carto store
   that only answers store-status, and an :embedding/dimension port."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.queries :as queries]
            [hive-dsl.result :as r]
            [hive-spi.memory.ports :as memory]
            [hive-carto.runtime.ports :as ports]
            [hive-carto.cartography.vector-health :as vh]))

(defn- status-store
  "A :carto store stub whose only behaviour is store-status."
  [status]
  (reify memory/IMemoryStore
    (store-status [_] status)))

(defn- throwing-store []
  (reify memory/IMemoryStore
    (store-status [_] (throw (ex-info "store down" {})))))

(defn- port-map [store embedder-dim]
  (cond-> {:memory/store (fn [slot] (when (= :carto slot) store))}
    embedder-dim (assoc :embedding/dimension
                        (fn [memory-type]
                          (when (= :carto-snippet memory-type) embedder-dim)))))

;;; ---------------------------------------------------------------------------
;;; Collect
;;; ---------------------------------------------------------------------------

(deftest collection-dim-reads-the-width-a-store-reports
  (is (= 2560 (vh/collection-dim {:vector-size 2560})) "qdrant spelling")
  (is (= 768 (vh/collection-dim {:dimension 768})) "generic spelling")
  (is (= 768 (vh/collection-dim {:vector-size 2560 :collection-dimension 768}))
      "a measured width wins over an asserted one")
  (is (nil? (vh/collection-dim {:backend "milvus"})) "a store that does not say")
  (is (nil? (vh/collection-dim nil)))
  (is (nil? (vh/collection-dim {:vector-size "2560"})) "a non-integer is not a width"))

(deftest collection-measurement-ranks-provenance
  (testing "a measurement key is live"
    (is (= {:width 768 :source :live :reason :measurement-key}
           (vh/collection-measurement {:collection-dimension 768})))
    (is (= :live (:source (vh/collection-measurement {:measured-dimension 1})))))
  (testing "a live provenance marker promotes an asserted width"
    (is (= :live (:source (vh/collection-measurement
                           {:vector-size 768 :dimension-provenance :live}))))
    (is (= :live (:source (vh/collection-measurement
                           {:vector-size 768 :dimension-source "measured"})))))
  (testing "the qdrant shape - :vector-size, no provenance - is CONFIG, not live"
    (let [m (vh/collection-measurement {:backend "qdrant" :vector-size 2560
                                        :connected? true})]
      (is (= 2560 (:width m)))
      (is (= :config (:source m)))
      (is (= :no-live-provenance (:reason m)))
      (is (not= :live (:source m)))))
  (testing "a measurement key wins over a configured marker"
    (is (= :live (:source (vh/collection-measurement
                           {:vector-size 768 :dimension-provenance :config
                            :collection-dimension 768})))))
  (testing "a disconnected store does not get to assert a width"
    (is (= :unknown (:source (vh/collection-measurement
                              {:vector-size 768 :connected? false})))
        "config can still be read from a dead socket; it is not a measurement")
    (is (= :disconnected
           (:reason (vh/collection-measurement {:vector-size 768 :connected? false})))))
  (testing "no status, no width, no status key at all"
    (is (= :unknown (:source (vh/collection-measurement nil))))
    (is (= :no-width (:reason (vh/collection-measurement {:backend "milvus"}))))))

;;; ---------------------------------------------------------------------------
;;; Promote
;;; ---------------------------------------------------------------------------

(deftest dim-verdict-separates-disagreement-agreement-and-unknown
  (testing "different widths are a typed error carrying both sides"
    (let [v (vh/dim-verdict {:collection 768 :embedder 2560
                             :collection-source :live})]
      (is (r/err? v))
      (is (= :carto/vector-dim-mismatch (:error v)))
      (is (= 768 (:collection v)))
      (is (= 2560 (:embedder v)))))
  (testing "equal MEASURED widths are ok and checked - the only real pass"
    (let [v (vh/dim-verdict {:collection 2560 :embedder 2560
                             :collection-source :live})]
      (is (r/ok? v))
      (is (= {:checked? true :dim 2560} (:ok v)))))
  (testing "an unknown side is ok but explicitly UNCHECKED, naming what is missing"
    (let [v (vh/dim-verdict {:collection nil :embedder 2560})]
      (is (r/ok? v))
      (is (false? (get-in v [:ok :checked?])))
      (is (= #{:collection} (get-in v [:ok :unknown]))))
    (is (= #{:collection :embedder}
           (get-in (vh/dim-verdict {}) [:ok :unknown])))))

(deftest equal-configured-widths-are-unchecked-not-a-pass
  (testing "config-only agreement is UNCHECKED: the live collection is unobserved"
    (let [v (vh/dim-verdict {:collection 2560 :embedder 2560
                             :collection-source :config})]
      (is (r/ok? v) "not an error - nothing is known to disagree")
      (is (false? (get-in v [:ok :checked?]))
          "but it is not the checked pass that let the 2560 migration look healthy")
      (is (= #{:collection} (get-in v [:ok :unknown])))
      (is (= :config (get-in v [:ok :collection-source])))
      (is (string? (get-in v [:ok :note])))))
  (testing "no provenance at all defaults to the cautious reading"
    (is (false? (get-in (vh/dim-verdict {:collection 2560 :embedder 2560})
                        [:ok :checked?]))))
  (testing "a CONFIGURED disagreement is still an error - the fail is earned"
    (let [v (vh/dim-verdict {:collection 768 :embedder 2560
                             :collection-source :config})]
      (is (r/err? v))
      (is (= :carto/vector-dim-mismatch (:error v)))
      (is (string? (:note v)) "says the width was asserted, not measured"))))

;;; ---------------------------------------------------------------------------
;;; Boundary
;;; ---------------------------------------------------------------------------

(deftest probe-reports-a-mismatch-through-the-ports
  (ports/with-ports (port-map (status-store {:vector-size 768}) 2560)
    (let [v (vh/probe)]
      (is (= :carto/vector-dim-mismatch (:error v)))
      (is (= {:collection 768 :embedder 2560}
             (select-keys v [:collection :embedder]))))))

(deftest probe-with-a-config-only-store-does-not-report-a-pass
  ;; THE CARD'S FAILURE MODE: config and embedder both at 2560, live collection
  ;; still 768 wide. store-status cannot tell, so the probe must not claim it can.
  (ports/with-ports (port-map (status-store {:backend "qdrant"
                                             :connected? true
                                             :vector-size 2560})
                              2560)
    (let [v (:ok (vh/probe))]
      (is (false? (:checked? v)))
      (is (= #{:collection} (:unknown v)))
      (is (= :config (:collection-source v))))))

(deftest probe-is-checked-when-the-store-measures-the-width
  (ports/with-ports (port-map (status-store {:backend "measured"
                                             :connected? true
                                             :collection-dimension 768})
                              768)
    (is (= {:checked? true :dim 768} (:ok (vh/probe)))
        "a live measurement agreeing with the embedder is a real pass")))

(deftest probe-without-a-carto-store-is-an-error-not-a-pass
  (ports/with-ports (port-map nil 2560)
    (is (= :carto/store-unavailable (:error (vh/probe))))))

(deftest probe-degrades-to-unchecked-never-throws
  (testing "no :embedding/dimension port on the host"
    (ports/with-ports (port-map (status-store {:collection-dimension 2560}) nil)
      (is (= #{:embedder} (get-in (vh/probe) [:ok :unknown])))))
  (testing "store-status throws"
    (ports/with-ports (port-map (throwing-store) 2560)
      (is (= #{:collection} (get-in (vh/probe) [:ok :unknown])))))
  (testing "the store is disconnected"
    (ports/with-ports (port-map (status-store {:vector-size 768
                                               :connected? false}) 768)
      (is (false? (get-in (vh/probe) [:ok :checked?]))))))

;;; ---------------------------------------------------------------------------
;;; Surface: HostPorts + carto-editing-status
;;; ---------------------------------------------------------------------------

(deftest host-ports-accept-the-embedding-dimension-port
  (ports/with-ports {}
    (is (r/ok? (ports/install! {:embedding/dimension (fn [_] 2560)})))
    (is (r/err? (ports/install! {:embedding/dimension :not-a-fn}))
        "a keyword would answer nil for every call; it is refused")))

(deftest carto-editing-status-surfaces-the-mismatch
  (ports/with-ports (port-map (status-store {:vector-size 768}) 2560)
    (let [body (json/read-str (:text (queries/handle-carto-editing-status {})))
          vh   (get body "vector-health")]
      (is (= "carto/vector-dim-mismatch" (get vh "error")))
      (is (= [768 2560] [(get vh "collection") (get vh "embedder")]))
      (is (false? (get body "all-ok?"))))))

(deftest carto-editing-status-reports-a-config-only-agreement-as-unchecked
  ;; The surface must carry the doubt: `checked?` false, and the width named as
  ;; reported rather than measured. It is deliberately NOT a failure - a host
  ;; without a live read would otherwise fail the pipeline for a store that is
  ;; probably fine - but it is no longer a certified pass either.
  (ports/with-ports (port-map (status-store {:vector-size 2560
                                             :connected? true}) 2560)
    (let [body (json/read-str (:text (queries/handle-carto-editing-status {})))
          vh   (get-in body ["vector-health" "ok"])]
      (is (false? (get vh "checked?")))
      (is (= "config" (get vh "collection-source")))
      (is (nil? (get-in body ["vector-health" "error"])))
      (is (string? (get vh "note"))))))
