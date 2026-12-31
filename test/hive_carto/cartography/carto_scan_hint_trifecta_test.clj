(ns hive-carto.cartography.carto-scan-hint-trifecta-test
  "The catchup diagnostic recommends the registered carto command,
   while the legacy handle-codebase-map var stays callable by existing clients."
  (:require [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.catchup-status :as status]
            [hive-carto.cartography.tools :as tools]))

(defn scan-hint-contract
  "Project the pure readiness diagnostic and the existing dispatch var."
  [state]
  (let [{:keys [readiness hint warnings]} (#'status/derive-readiness state)
        text (str/join " " (cons hint warnings))]
    {:readiness readiness
     :carto-scan? (str/includes? text "carto scan :scope <dir>")
     :legacy-hint? (str/includes? text "codebase-map scan")
     :legacy-dispatch? (fn? tools/handle-codebase-map)}))

(def ^:private base-state
  {:lsp-up? true :carto-store? true})

(def ^:private cases
  {:scan-error (assoc base-state :indexed-forms 3 :scan-status "error"
                      :scan-error "index failed")
   :empty (assoc base-state :indexed-forms 0)
   :ready (assoc base-state :indexed-forms 3 :scan-status "done")})

(deftrifecta carto-scan-hint-contract
  hive-carto.cartography.carto-scan-hint-trifecta-test/scan-hint-contract
  {:cases cases
   :golden-path "test/golden/cartography/carto_scan_hints.edn"
   :gen (gen/elements (vals cases))
   :pred (fn [{:keys [readiness carto-scan? legacy-hint? legacy-dispatch?]}]
           (and (#{:error :empty :ready} readiness)
                (= (not= :ready readiness) carto-scan?)
                (false? legacy-hint?)
                (true? legacy-dispatch?)))
   :property-type :pred
   :num-tests 30
   :mutations [["legacy-scan-hint"
                (fn [state] {:readiness (if (zero? (:indexed-forms state)) :empty :error)
                             :carto-scan? false :legacy-hint? true
                             :legacy-dispatch? true})]
               ["drops-compatibility"
                (fn [state] {:readiness (if (zero? (:indexed-forms state)) :empty :error)
                             :carto-scan? true :legacy-hint? false
                             :legacy-dispatch? false})]]})
