(ns hive-carto.cartography.handlers.scan-tiers-test
  "`scan` on a linked worktree dispatches BOTH tiers and its answer names
   them."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-carto.cartography.handlers.scan-run :as scan-run]
            [hive-carto.cartography.scan :as scan]))

(defn- parse [result]
  (json/read-str (:text result) :key-fn keyword))

(defn- deps
  "Stub ports for `handle-scan*`: an in-memory queue, a captured submit, and
   `dispatch-polyglot!` as given."
  [{:keys [submitted legs dispatch-polyglot!]}]
  {:resolve-scope-list (fn [{:keys [scope scopes]}] (or (seq scopes) [scope]))
   :scan-in-flight?    (constantly false)
   :mark-scheduled!    (fn [scope] {:status :queued :scan-id (str "clj-" scope)})
   :run-scan-async!    (fn [_ _] nil)
   :submit!            (fn [thunk] (swap! submitted conj thunk))
   :dispatch-polyglot! (or dispatch-polyglot!
                           (fn [scope params]
                             (swap! legs conj [scope params])
                             {:strategy :dispatched :status "started"
                              :scan-id (str "pg-" scope) :scope scope}))})

(deftest a-worktree-scan-dispatches-the-polyglot-leg-and-names-both-tiers
  (let [submitted (atom [])
        legs      (atom [])
        resp      (parse (scan-run/handle-scan* (deps {:submitted submitted :legs legs})
                                                {:scope "/wt"}))]
    (is (= 1 (count @submitted)) "the Clojure scan is still submitted")
    (is (= [["/wt" {:scope "/wt"}]] @legs) "the polyglot leg is dispatched for the scope")
    (is (= "started" (:status resp)))
    (is (= "clj-/wt" (:scan-id resp)))
    (is (= "pg-/wt" (get-in resp [:polyglot :scan-id])))
    (is (= "dispatched" (get-in resp [:tiers :clojure])))
    (is (str/includes? (get-in resp [:tiers :polyglot]) "pg-/wt"))))

(deftest a-plain-scan-says-the-polyglot-tier-did-not-run
  (let [resp (parse (scan-run/handle-scan*
                     (deps {:submitted (atom [])
                            :dispatch-polyglot! (constantly nil)})
                     {:scope "acme"}))]
    (is (not (contains? resp :polyglot)))
    (is (str/includes? (get-in resp [:tiers :polyglot]) "not dispatched"))))

(deftest a-throwing-polyglot-dispatch-never-fails-the-clojure-scan
  (let [submitted (atom [])
        resp      (parse (scan-run/handle-scan*
                          (deps {:submitted submitted
                                 :dispatch-polyglot! (fn [_ _] (throw (ex-info "boom" {})))})
                          {:scope "/wt"}))]
    (is (= "started" (:status resp)))
    (is (= 1 (count @submitted)))
    (is (str/includes? (get-in resp [:tiers :polyglot]) "not dispatched"))))

(deftest a-multi-scope-scan-keys-legs-and-tiers-by-scope
  (let [resp (parse (scan-run/handle-scan*
                     (deps {:submitted (atom [])
                            :dispatch-polyglot! (fn [scope _]
                                                  (when (= "/wt" scope)
                                                    {:strategy :dispatched :status "started"
                                                     :scan-id "pg-1"}))})
                     {:scopes ["/wt" "acme"]}))]
    (is (= "pg-1" (get-in resp [:polyglot (keyword "/wt") :scan-id])))
    (is (not (contains? (:polyglot resp) :acme)))
    (is (str/includes? (get-in resp [:tiers :acme :polyglot]) "not dispatched"))
    (is (str/includes? (get-in resp [:tiers (keyword "/wt") :polyglot]) "pg-1"))))

(deftest tiers-view-names-an-off-leg
  (is (str/starts-with? (:polyglot (scan-run/tiers-view {:strategy :off})) "off")))

(deftest worktree-tier-note-counts-the-non-clojure-files
  (is (= (str "clojure tier: 2 of delta 10; polyglot tier: 8 non-Clojure file(s),"
              " indexed by the background polyglot leg (command='status' :polyglot-leg)")
         (scan/worktree-tier-note 10 2)))
  (is (str/ends-with? (scan/worktree-tier-note 2 2) "nothing to index")))
