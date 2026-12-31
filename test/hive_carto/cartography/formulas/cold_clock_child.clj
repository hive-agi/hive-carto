;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.formulas.cold-clock-child
  "Fresh-JVM half of the cold clock formula proof.

   `-main` drives the dip-port formula for the canonical Clock port through the
   public handler seam (`handlers.formulas/run-formula`) in a temp project it
   owns, and prints ONE line, `RESULT <edn>`, that `cold-clock-e2e-test` reads
   back. It never touches port 7910, a nREPL or any other process: it is a
   closed computation over a temp directory.

   Legs, in order:
     1. strict preview   no verifier evidence -> :needs-review, gate refuses
     2. closed params    a forged evidence param is refused before any effect
     3. strict apply     refuses, and the project directory is untouched
     4. converged state  the delta's own bytes are written (the state a truthful
                         apply would reach) and read back off disk
     5. greenfield rerun the shipped greenfield-only formula refuses to plan
                         over the scaffolded namespaces (ns-collision)
     6. converged rerun  with :brownfield admitted through the :get-formula
                         port, facts read from that disk -> empty patch,
                         identity certificate, deterministic across reruns"
  (:require [clojure.java.io :as io]
            [hive-dsl.result :as r]
            [hive-carto.cartography.formulas.registry :as registry]
            [hive-carto.cartography.handlers.formulas :as formulas]
            [hive-carto.cartography.verify.certificate :as certificate]))

(def clock-bindings-edn
  "The canonical W3 clock port, as the wire-EDN string an MCP caller sends."
  (str "{:base-ns \"acme.time\" :base-path \"acme/time\" "
       ":src-dir \"src\" :test-dir \"test\" :port-name Clock "
       ":methods [{:name now-millis :args [] :in-schema [:map] "
       ":out-schema [:int {:min 1}] :doc \"Epoch millis.\"}] "
       ":adapters [{:key :system}] "
       ":value-objects {:acme.time/millis [:int {:min 1}]}}"))

(defn- temp-root []
  (let [root (.toFile
              (java.nio.file.Files/createTempDirectory
               "cold-clock-"
               (make-array java.nio.file.attribute.FileAttribute 0)))]
    (spit (io/file root "deps.edn") "{:paths [\"src\" \"test\"]}\n")
    root))

(defn- delete-tree! [root]
  (doseq [file (reverse (file-seq root))]
    (.delete file)))

(defn- tree
  "Sorted project-relative paths of every regular file under `root`."
  [root]
  (let [base (.toPath root)]
    (->> (file-seq root)
         (filter #(.isFile ^java.io.File %))
         (mapv #(str (.relativize base (.toPath ^java.io.File %))))
         sort
         vec)))

(defn- ns-of-source
  "The ns a scaffolded file declares, read back off its bytes."
  [source]
  (let [form (read-string {:read-cond :allow :features #{:clj}} source)]
    (when (and (seq? form) (= 'ns (first form)))
      (str (second form)))))

(defn- missing-facets [out]
  (get-in out [:certificate :evidence :test-assessment :missing-facets]))

(defn- shortfall [out]
  (get-in out [:certificate :evidence :ladders 0 :reports 0
               :details :evidence :shortfall]))

(defn- widened-lookup
  "Registry lookup that also admits :brownfield, so an already-converged
   project can be re-planned. The shipped dip-port is greenfield-only, which
   is what makes a greenfield rerun against a scaffolded project a collision
   rather than an empty plan."
  [id]
  (let [res (registry/get-formula id)
        entry (if (r/ok? res) (:ok res) res)]
    (r/ok (update entry :modes conj :brownfield))))

(defn run
  "Drive the legs against a fresh temp project -> data."
  []
  (let [root (temp-root)
        scope (.getPath root)
        before (tree root)]
    (try
      (let [request {:formula "dip-port" :mode "greenfield"
                     :scope scope :bindings clock-bindings-edn}
            preview (formulas/run-formula request)
            forged (formulas/run-formula
                    (assoc request :facet-coverage "{:forged true}"))
            apply-out (formulas/run-formula
                       (assoc request :apply? true :preview? false))
            after-apply (tree root)
            ;; The state a truthful apply reaches, written byte-exact from the
            ;; delta's own :source and read back off disk.
            ops (get-in preview [:delta :ops])
            _ (doseq [{:keys [file source]} ops]
                (let [f (io/file root file)]
                  (io/make-parents f)
                  (spit f source)))
            scaffolded (tree root)
            disk-nses (into (sorted-set)
                            (keep #(ns-of-source (slurp (io/file root %))))
                            (remove #{"deps.edn"} scaffolded))
            bytes-exact? (every? (fn [{:keys [file source]}]
                                   (= source (slurp (io/file root file))))
                                 ops)
            disk-facts (pr-str {:nses (set disk-nses) :forms {}})
            green-rerun (formulas/run-formula
                         (assoc request :facts disk-facts))
            rerun-request (assoc request :mode "brownfield" :facts disk-facts)
            rerun (formulas/run-formula
                   rerun-request {:get-formula widened-lookup})
            rerun2 (formulas/run-formula
                    rerun-request {:get-formula widened-lookup})]
        {:before before
         :preview {:status (:status preview)
                   :preview? (:preview? preview)
                   :verdict (get-in preview [:certificate :verdict])
                   :tier (get-in preview [:certificate :tier])
                   :gate-passed? (get-in preview [:gate :passed?])
                   :gate-error (get-in preview [:gate :error])
                   :shortfall (shortfall preview)
                   :missing-facets (missing-facets preview)
                   :op-kinds (mapv :op ops)
                   :files (mapv :file ops)
                   :nses (mapv :ns ops)}
         :forged {:status (:status forged)
                  :stage (:stage forged)
                  :error (:error forged)
                  :unexpected (get-in forged [:data :unexpected])}
         :apply {:status (:status apply-out)
                 :error (:error apply-out)
                 :gate-passed? (get-in apply-out [:gate :passed?])
                 :tree-after after-apply}
         :scaffold {:files (vec (remove #{"deps.edn"} scaffolded))
                    :disk-nses (vec disk-nses)
                    :bytes-exact? bytes-exact?}
         :green-rerun {:status (:status green-rerun)
                       :stage (:stage green-rerun)
                       :error (:error green-rerun)}
         :rerun {:status (:status rerun)
                 :error (:error rerun)
                 :op-kinds (mapv :op (get-in rerun [:delta :ops]))
                 :noop-reasons (mapv :reason (get-in rerun [:delta :ops]))
                 :verdict (get-in rerun [:certificate :verdict])
                 :tier (get-in rerun [:certificate :tier])
                 :identity? (= certificate/identity-certificate
                               (:certificate rerun))
                 :gate-passed? (get-in rerun [:gate :passed?])
                 :deterministic? (= (dissoc rerun :registry)
                                    (dissoc rerun2 :registry))
                 :tree-after (tree root)}})
      (finally
        (delete-tree! root)))))

(defn -main [& _]
  (println (str "RESULT " (pr-str (run))))
  (shutdown-agents))
