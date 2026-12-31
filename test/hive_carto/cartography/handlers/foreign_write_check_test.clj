(ns hive-carto.cartography.handlers.foreign-write-check-test
  "A landed single-form write on an opted-in language carries the tier's
   compile verdict under :check; it never changes :ok or :verified?, never
   rolls back, and is absent on a preview, with check? false, and for a
   language not opted in."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.foreign-ops :as fops]
            [hive-carto.cartography.lang.ports :as ports]
            [hive-carto.cartography.lang.stub-tier :as stub]))

(def ^:private file "/x/a.toy")

(def ^:private source
  (str/join "\n" ["decl alpha end" "" "decl beta end" "" "decl gamma end" ""]))

(defn- checking-tier
  "The toy tier plus an ILangCheck answering `(answer-fn file opts)` and
   recording each call in `calls`."
  [calls answer-fn]
  (let [inner (stub/toy-tier)]
    (reify
      ports/ILangDialect
      (language [_] :toy)
      (claims-extension? [_ e] (= "toy" e))
      ports/ILangEdit
      (declaration-extent [_ s l o] (ports/declaration-extent inner s l o))
      (edit-declaration [_ op s l t o] (ports/edit-declaration inner op s l t o))
      (verify-source [_ s] (ports/verify-source inner s))
      ports/ILangCheck
      (check-module [_ root files opts]
        (swap! calls conj {:root root :files files :opts opts})
        (answer-fn (first files) opts)))))

(defn- payload [r] (some-> (:text r) (json/read-str :key-fn keyword)))

(defn- run
  [tier languages handler params]
  (let [ws (stub/workspace {file source})]
    (binding [fops/*workspace* ws
              fops/*locate* (fn [_ _] {:qn "toy/beta" :file file :line 3 :end-line 3
                                       :tier tier :scope "toy-scope"})
              fops/*write-check-languages* (constantly languages)]
      {:answer (payload (handler (merge {:qn "toy/beta" :scope "s"} params)))
       :ws ws})))

(def failing
  (fn [f _] {:ok false
             :runs [{:gate "make" :ok false}]
             :problems [{:file f :line 3 :column 6 :title "TYPE MISMATCH" :message "m"}]}))

(deftest a-failed-compile-reports-and-the-write-stands
  (let [calls (atom [])
        {:keys [answer ws]} (run (checking-tier calls failing) #{:toy}
                                 fops/write-form {:new-body "decl beta2 end"})]
    (is (true? (:ok answer)) "a failed compile does not turn :ok false")
    (is (true? (:verified? answer)) ":verified? stays the formatter gate")
    (is (false? (get-in answer [:check :ok])))
    (is (true? (get-in answer [:check :measured?])))
    (is (= {:file file :line 3 :column 6 :title "TYPE MISMATCH" :message "m"}
           (first (get-in answer [:check :problems]))))
    (is (= [{:gate "make" :ok false}] (get-in answer [:check :runs]))
        "the tier's CheckAnswer rides along")
    (is (str/includes? (get @(:files ws) file) "decl beta2 end") "no rollback")
    (is (= [[file]] (mapv :files @calls)) "the one landed file is checked")
    (is (true? (get-in (first @calls) [:opts :write-check?])))
    (is (pos-int? (get-in (first @calls) [:opts :timeout-ms])) "the check is bounded")))

(deftest every-single-form-verb-carries-the-check
  (doseq [[handler params] [[fops/write-form {:new-body "decl beta2 end"}]
                            [fops/insert-form {:new-body "decl delta end"}]
                            [fops/delete-form {}]]]
    (let [{:keys [answer]} (run (checking-tier (atom []) (fn [_ _] {:ok true :runs []})) #{:toy}
                                handler params)]
      (is (true? (:ok answer)) (pr-str answer))
      (is (= {:ok true :runs [] :problems [] :measured? true} (:check answer))
          (pr-str handler)))))

(deftest preview-and-check-false-carry-no-check
  (let [calls (atom [])
        t (checking-tier calls failing)]
    (is (not (contains? (:answer (run t #{:toy} fops/write-form
                                      {:new-body "decl beta2 end" :preview? true}))
                        :check)))
    (doseq [v [false "false"]]
      (let [{:keys [answer]} (run t #{:toy} fops/write-form {:new-body "decl beta2 end" :check? v})]
        (is (true? (:ok answer)))
        (is (not (contains? answer :check)))))
    (is (empty? @calls) "nothing was compiled")))

(deftest a-language-not-opted-in-answers-as-before
  (let [calls (atom [])
        with    (:answer (run (checking-tier calls failing) #{:elm} fops/write-form
                              {:new-body "decl beta2 end"}))
        without (:answer (run (stub/toy-tier) #{:elm} fops/write-form
                              {:new-body "decl beta2 end"}))]
    (is (empty? @calls) "a tier not in the set is never compiled")
    (is (= without with) "byte-for-byte the answer of a tier with no check")
    (is (not (contains? with :check)))))

(deftest a-check-that-cannot-run-or-finish-is-reported-not-measured
  (testing "the tier names why"
    (let [{:keys [answer]} (run (checking-tier (atom [])
                                               (fn [_ _] {:error "no elm.json" :reason :elm-json-absent}))
                                #{:toy} fops/write-form {:new-body "decl beta2 end"})]
      (is (true? (:ok answer)))
      (is (= {:measured? false :reason "elm-json-absent" :error "no elm.json"}
             (:check answer)))))
  (testing "a throw"
    (let [{:keys [answer]} (run (checking-tier (atom []) (fn [_ _] (throw (ex-info "boom" {}))))
                                #{:toy} fops/write-form {:new-body "decl beta2 end"})]
      (is (true? (:ok answer)))
      (is (= "check-threw" (get-in answer [:check :reason])))))
  (testing "a hang is bounded"
    (let [t0 (System/currentTimeMillis)
          {:keys [answer ws]} (binding [fops/*write-check-timeout-ms* 100
                                        fops/*write-check-grace-ms* 0]
                                (run (checking-tier (atom []) (fn [_ _] (Thread/sleep 60000) {:ok true}))
                                     #{:toy} fops/write-form {:new-body "decl beta2 end"}))]
      (is (< (- (System/currentTimeMillis) t0) 10000))
      (is (true? (:ok answer)))
      (is (str/includes? (get @(:files ws) file) "decl beta2 end"))
      (is (= {:measured? false :reason "timeout"} (select-keys (:check answer) [:measured? :reason]))))))
