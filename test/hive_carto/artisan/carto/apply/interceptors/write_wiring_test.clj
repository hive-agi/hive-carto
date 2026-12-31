(ns hive-carto.artisan.carto.apply.interceptors.write-wiring-test
  "A form write repairs a :file/write registration that a reload dropped,
   instead of refusing with \"no :file/write handler is registered\".
   an earlier bug report, hypothesis 20261020185225-69e35ebb."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.apply.interceptors.registry :as registry]
            [hive-carto.artisan.carto.apply.interceptors.write-wiring :as ww]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-schemas.test :as hst]
            [clojure.test.check.generators :as gen]
            [hive-carto.test-support.contract-io :as cio]))

(defn- stub-ports
  "Ports over an in-memory event table. `state` is {:handler? bool
   :chain [ids]}; :register! restores both and counts its calls."
  [state calls]
  {:registered?  (fn [ev] (and (= :file/write ev) (:handler? @state)))
   :interceptors (fn [ev] (if (= :file/write ev)
                            (mapv (fn [id] {:id id}) (:chain @state))
                            []))
   :register!    (fn []
                   (swap! calls inc)
                   (reset! state {:handler? true :chain [:carto-resolve :carto-propagate]}))})

(deftest registration-gap-names-what-is-missing
  (let [gap (fn [s] (registry/registration-gap (stub-ports (atom s) (atom 0))))]
    (is (= :handler (gap {:handler? false :chain []})))
    (is (= :interceptors (gap {:handler? true :chain [:other]})))
    (is (nil? (gap {:handler? true :chain [:carto-resolve]})))))

(deftest ensure-registered-repairs-once-and-only-when-needed
  (testing "a dropped handler is registered again"
    (let [state (atom {:handler? false :chain []})
          calls (atom 0)
          ports (stub-ports state calls)]
      (is (= :repaired (ww/ensure-registered! ports)))
      (is (= 1 @calls))
      (testing "and the next write finds it present"
        (is (= :present (ww/ensure-registered! ports)))
        (is (= 1 @calls)))))
  (testing "a handler without the carto interceptors is repaired too"
    (let [calls (atom 0)]
      (is (= :repaired (ww/ensure-registered!
                        (stub-ports (atom {:handler? true :chain []}) calls))))
      (is (= 1 @calls))))
  (testing "no event core: nothing is checked"
    (is (= :unavailable (ww/ensure-registered! {:registered? nil
                                                :interceptors (fn [_] [])
                                                :register! (fn [])})))))

(def ^:private gen-ports
  "Stub ports over a generated event table, optionally with a nil port (no
   event core). The table and a repair counter ride in the metadata."
  (gen/fmap (fn [[handler? chain missing]]
              (let [state (atom {:handler? handler? :chain chain})
                    calls (atom 0)]
                (with-meta (cond-> (stub-ports state calls) missing (assoc missing nil))
                  {:before @state :calls calls :missing missing})))
            (gen/tuple gen/boolean
                       (gen/vector (gen/elements [:carto-resolve :other]) 0 2)
                       (gen/elements [nil nil nil :registered? :register!]))))

;; THEOREM: a nil port answers :unavailable without repairing; a complete
;; wiring answers :present; anything else is repaired exactly once.
(hst/deftrifecta-from-schema ensure-registered-repairs-only-a-gap
  ww/ensure-registered!
  {:in  [:cat [:and {:gen/gen gen-ports} ww/Ports]]
   :out (cio/out #'ww/ensure-registered! 1)
   :rel (fn [[ports] out]
          (let [{:keys [before calls missing]} (meta ports)
                complete? (and (:handler? before) (some #{:carto-resolve} (:chain before)))]
            (cond missing   (and (= :unavailable out) (zero? @calls))
                  complete? (= :present out)
                  :else     (and (= :repaired out) (pos? @calls)))))
   ;; Inputs carry stub fns: no canonical-EDN golden, property + mutation only.
   :num-tests 200})

(def ^:private src
  "(ns scratch.wiring)\n\n(defn keep-me [] 1)\n")

(defn- insert-after-unregister!
  "Drop :file/write from the live event core, as a reload of the namespace
   that registered it does, then run insert-form on a fresh temp file.
   -> {:written? bool :ok? bool :text str}"
  []
  (let [unreg! (requiring-resolve 'hive.events/unreg-event)
        f      (doto (java.io.File/createTempFile "write-wiring-" ".clj") .deleteOnExit)]
    (spit f src)
    (unreg! :file/write)
    (let [resp    (form-ops/handle-insert-form
                   {:file (.getPath f) :new-body "(defn added [] 2)"
                    :after "scratch.wiring/keep-me"})
          text    (or (:text resp) "")
          payload (try (json/read-str text :key-fn keyword) (catch Exception _ {}))]
      {:written? (str/includes? (slurp f) "(defn added [] 2)")
       :ok?      (true? (:ok payload))
       :text     text})))

(deftest a-write-after-the-handler-was-dropped-lands
  (let [{:keys [written? ok? text]} (insert-after-unregister!)]
    (is (not (str/includes? text "no :file/write handler")) text)
    (is ok? text)
    (is written? text)
    (is (true? ((requiring-resolve 'hive.events/event-registered?) :file/write))
        "the write left :file/write registered for the next caller")))
