(ns hive-carto.cartography.delete-file-i-mean-it-trifecta-test
  "delete-file! reads :i-mean-it through the shared boolean coercion: the
   text \"true\" applies, every other value previews. IO runs through the
   injected deps port, stubbed here."
  (:require [clojure.test.check.generators :as gen]
            [hive-carto.cartography.delete-file]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private stub-deps
  {:git-repo?      (constantly true)
   :git-tracked?   (constantly false)
   :git-rm!        (constantly {:ok true})
   :fs-delete!     (constantly {:ok true})
   :query-entries  (constantly [])
   :delete-entries (constantly {:requested 0 :deleted 0 :deleted-ids [] :failed []})
   :retract-edges  (constantly {:retracted 0 :reason :no-ids})})

(defn- request [i-mean-it]
  [{:file "/proj/src/demo/core.clj" :scope "demo" :i-mean-it i-mean-it} stub-deps])

(def ^:private cases
  {:bool-true   (request true)
   :text-true   (request "true")
   :text-upper  (request "TRUE")
   :text-false  (request "false")
   :bool-false  (request false)
   :absent      (request nil)
   :junk        (request "yes")
   :number      (request 1)})

(def ^:private gen-request
  (gen/fmap request
            (gen/one-of [(gen/elements [true false "true" "false" "TRUE" " true " nil 1])
                         gen/string-alphanumeric])))

(deftrifecta delete-file-i-mean-it-contract
  hive-carto.cartography.delete-file/delete-file!
  {:golden-path "test/golden/hive-carto/delete-file-i-mean-it.edn"
   :cases       cases
   :apply?      true
   :xf          #(select-keys % [:dry-run? :method :disk])
   :gen         gen-request
   :pred        #(boolean? (:dry-run? %))
   :mutations   [["strict-true-only"
                  (fn [{:keys [i-mean-it]} _]
                    (if (true? i-mean-it)
                      {:dry-run? false :method :fs-delete :disk {:ok true}}
                      {:dry-run? true :method :fs-delete}))]
                 ["always-dry-run"
                  (fn [_ _] {:dry-run? true :method :fs-delete})]]})
