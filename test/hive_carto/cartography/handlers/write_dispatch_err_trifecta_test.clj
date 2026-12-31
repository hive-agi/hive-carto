(ns hive-carto.cartography.handlers.write-dispatch-err-trifecta-test
  "A :file/write dispatch that throws, or that has no handler registered, is a
   refusal, never a success.

   Before the fix `dispatched-write-refusal` only read the :carto-conflict
   effect. `r/try-effect*` turns a throwing handler into an err Result and
   `hive.events/dispatch-sync` answers nil when no :file/write handler is
   registered; both fell through to the success payload while nothing was
   written. The dispatcher is reached through the `*file-write-dispatch*`
   seam, so the witnesses bind a dispatcher instead of redefining a var."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-dsl.result :as r]
            [hive-test.trifecta :refer [deftrifecta]]))

;; ---------------------------------------------------------------------------
;; Pure classifier: the production var over every dispatch outcome shape.
;; ---------------------------------------------------------------------------

(def ^:private failed-ctxs
  "Dispatch outcomes in which nothing was written."
  {:threw          (r/err :handle-insert-form-failed {:message "disk full"})
   :threw-bare     (r/err :handle-write-form-failed)
   :no-handler     nil
   :no-handler-ok  (r/ok nil)
   :conflict       (r/ok {:effects {:carto-conflict {:message "changed since"}}})
   :conflict-raw   {:effects {:carto-conflict {:expected-hash "a" :actual-hash "b"}}}})

(def ^:private landed-ctxs
  "Dispatch outcomes in which the write landed."
  {:landed     (r/ok {:effects {}})
   :landed-raw {:effects {:dispatch-n []}}})

(deftrifecta dispatched-write-refusal-classifies
  hive-carto.cartography.handlers.form-ops/dispatched-write-refusal
  {:golden-path "test/golden/hive-carto/dispatched-write-refusal.edn"
   :cases       (merge failed-ctxs landed-ctxs)
   :gen         (gen/elements (vals failed-ctxs))
   :pred        string?
   :num-tests   30
   :mutations   [["conflict-only (pre-fix)"
                  (fn [ctx]
                    (let [ctx (if (and (map? ctx) (contains? ctx :ok)) (:ok ctx) ctx)]
                      (some-> (get-in ctx [:effects :carto-conflict]) :message)))]]})

(deftest landed-dispatch-is-not-a-refusal
  (doseq [[k ctx] landed-ctxs]
    (is (nil? (form-ops/dispatched-write-refusal ctx)) (str k))))

(deftest refusal-carries-the-cause
  (testing "a thrown handler's message reaches the caller"
    (is (str/includes? (form-ops/dispatched-write-refusal (:threw failed-ctxs)) "disk full")))
  (testing "both failure modes say nothing was written"
    (is (str/includes? (form-ops/dispatched-write-refusal (:threw failed-ctxs)) "nothing written"))
    (is (str/includes? (form-ops/dispatched-write-refusal nil) "nothing written"))))

;; ---------------------------------------------------------------------------
;; End to end: insert-form through a bound dispatcher.
;; ---------------------------------------------------------------------------

(def ^:private src
  "(ns scratch.dispatch)\n\n(defn keep-me [] 1)\n")

(def ^:private dispatchers
  "scenario -> dispatcher bound to `*file-write-dispatch*`."
  {:throws     (fn [_event] (throw (ex-info "disk full" {})))
   :no-handler (fn [_event] nil)})

(defn insert-outcome
  "Run insert-form on a fresh temp file with the scenario's dispatcher bound.
   -> {:unchanged? bool :ok? bool :says-nothing-written? bool}."
  [scenario]
  (let [f (doto (java.io.File/createTempFile "write-dispatch-err-" ".clj") .deleteOnExit)
        _ (spit f src)
        resp (binding [form-ops/*file-write-dispatch* (get dispatchers scenario)]
               (form-ops/handle-insert-form
                {:file (.getPath f) :new-body "(defn added [] 2)"
                 :after "scratch.dispatch/keep-me"}))
        text (or (:text resp) "")
        payload (try (json/read-str text :key-fn keyword) (catch Exception _ {}))]
    {:unchanged?            (= src (slurp f))
     :ok?                   (true? (:ok payload))
     :says-nothing-written? (str/includes? text "nothing written")}))

(deftrifecta insert-form-dispatch-failure-is-refused
  hive-carto.cartography.handlers.write-dispatch-err-trifecta-test/insert-outcome
  {:golden-path "test/golden/hive-carto/insert-form-dispatch-failure.edn"
   :cases       {:throws :throws :no-handler :no-handler}
   :gen         (gen/elements (keys dispatchers))
   :pred        #(= {:unchanged? true :ok? false :says-nothing-written? true} %)
   :num-tests   4
   :mutations   [["reported-as-success (pre-fix)"
                  (fn [_] {:unchanged? true :ok? true :says-nothing-written? false})]]})
