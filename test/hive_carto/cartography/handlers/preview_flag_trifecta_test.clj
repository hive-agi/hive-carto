(ns hive-carto.cartography.handlers.preview-flag-trifecta-test
  "insert-form / write-form / delete-form (`dry-run-as-preview`) and ns-edit
   read :preview? as a boolean at the handler boundary: the text \"false\"
   writes, the text \"true\" previews."
  (:require [clojure.test.check.generators :as gen]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.handlers.form-ops]
            [hive-carto.cartography.handlers.structural :as structural]
            [hive-shape.fs.ops :as file-ops]
            [hive-test.trifecta :refer [deftrifecta]]))

;; =============================================================================
;; form-ops/dry-run-as-preview
;; =============================================================================

(def ^:private dry-run-cases
  {:text-false    {:preview? "false"}
   :text-true     {:preview? "true"}
   :bool-false    {:preview? false}
   :bool-true     {:preview? true}
   :junk          {:preview? "maybe"}
   :absent        {:file "/a.clj"}
   :dry-run-alias {:dry-run "true" :preview? "false"}})

(def ^:private gen-dry-run-params
  (gen/map (gen/elements [:preview? :dry-run :dry-run? :preview :file])
           (gen/elements [true false "true" "false" "TRUE" "maybe" nil "/a.clj"])
           {:max-elements 3}))

(def ^:private alias-keys [:dry-run :dry-run? :dry_run :dryRun :preview])

(deftrifecta dry-run-as-preview-contract
  hive-carto.cartography.handlers.common/dry-run-as-preview
  {:golden-path "test/golden/hive-carto/dry-run-as-preview.edn"
   :cases       dry-run-cases
   :gen         gen-dry-run-params
   :pred        #(let [p (:preview? %)] (or (nil? p) (boolean? p)))
   :mutations   [["preview-text-kept"
                  (fn [p]
                    (if (some #(true? (common/coerce-bool (get p %))) alias-keys)
                      (assoc p :preview? true)
                      p))]
                 ["truthy-preview"
                  (fn [p]
                    (cond-> p
                      (contains? p :preview?) (update :preview? boolean)))]]})

;; =============================================================================
;; ns-edit :preview? through the handler, on a real file
;; =============================================================================

(defn- temp-source []
  (let [f (java.io.File/createTempFile "preview-flag" ".clj")]
    (spit f "(ns demo.preview-flag)\n")
    (.deleteOnExit f)
    f))

(defn ns-edit-writes?
  "Runs ns-edit add-require with `preview` as :preview? on a fresh file;
   true when the file changed."
  [preview]
  (let [f      (temp-source)
        before (slurp f)]
    (structural/handle-ns-edit {:file (.getPath f) :op "add-require"
                                :ns "clojure.set" :preview? preview})
    (not= before (slurp f))))

(deftrifecta ns-edit-preview-contract
  hive-carto.cartography.handlers.preview-flag-trifecta-test/ns-edit-writes?
  {:golden-path "test/golden/hive-carto/ns-edit-preview-flag.edn"
   :cases       {:text-false "false" :text-true "true" :bool-false false
                 :bool-true true :absent nil :junk "maybe"}
   :gen         (gen/elements [true false "true" "false" nil "x"])
   :pred        boolean?
   :num-tests   20
   :mutations   [["boolean-cast"
                  (fn [preview]
                    (let [f      (temp-source)
                          before (slurp f)]
                      (file-ops/ns-edit-file {:file (.getPath f) :op :add-require
                                              :ns "clojure.set"
                                              :preview? (boolean preview)})
                      (not= before (slurp f))))]]})
