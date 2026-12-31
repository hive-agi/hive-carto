;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.worker-jvm-test
  "Card [CARTO-SCALE-T5] 20260914120931-107515d4: work that executes the code
   under analysis runs in a worker JVM that is sandboxed, reused while warm,
   and killed when it outruns its budget.

   The integration tests start ONE real JVM over a throwaway project (a
   deps.edn naming only Clojure itself), so they cost a few seconds and a
   small heap, never the project's own classpath."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-carto.cartography.ask :as ask]
            [hive-carto.cartography.handlers.test-ops :as ops]
            [hive-carto.cartography.verify.rungs :as rungs]
            [hive-carto.cartography.worker-jvm :as wj]
            [hive-carto.runtime.ports :as ports]))

(defn- temp-project
  "A throwaway project with one passing and one failing test."
  []
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                      "carto-worker-it" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (spit (io/file dir "deps.edn") "{:paths [\"test\"] :aliases {:test {}}}")
    (io/make-parents (io/file dir "test/demo/core_test.clj"))
    (spit (io/file dir "test/demo/core_test.clj")
          (str "(ns demo.core-test (:require [clojure.test :refer [deftest is]]))\n"
               "(deftest passes (is (= 2 (+ 1 1))))\n"
               "(deftest fails (is (= 3 (+ 1 1))))\n"))
    (.getAbsolutePath dir)))

(defn- workers-of
  "Live pool workers for `project`."
  [project]
  (let [canon (.getCanonicalPath (io/file project))]
    (filter #(= canon (:project-dir %)) (wj/status))))

(use-fixtures :once
  (fn [t]
    (with-redefs [wj/worker-heap "256m"]
      (try (t) (finally (wj/shutdown!))))))

(deftest the-shared-jvm-is-declared-by-host-ports-never-probed-by-name
  (testing "no host ports: a dev or test JVM, not a shared one"
    (ports/with-ports {}
      (is (false? (wj/serving-jvm?)))))
  (testing "a host that injected the :carto memory store is serving agents"
    (ports/with-ports {:memory/store (fn [_] nil)}
      (is (true? (wj/serving-jvm?)))))
  (testing "an explicit :host/shared-jvm? port wins either way"
    (ports/with-ports {:memory/store (fn [_] nil) :host/shared-jvm? (constantly false)}
      (is (false? (wj/serving-jvm?))))
    (ports/with-ports {:host/shared-jvm? (constantly true)}
      (is (true? (wj/serving-jvm?)))))
  (testing "a port that throws abstains instead of taking the caller down"
    (ports/with-ports {:host/shared-jvm? (fn [] (throw (ex-info "boom" {})))}
      (is (false? (wj/serving-jvm?))))))

(deftest project-dir-of-finds-the-nearest-deps-edn
  (let [project (temp-project)]
    (is (= (.getCanonicalPath (io/file project))
           (wj/project-dir-of (str project "/test/demo/core_test.clj"))))
    (is (nil? (wj/project-dir-of "/")))))

(deftest project-spec-reads-through-the-shared-edn-readers
  (let [project (temp-project)]
    (testing "no local.deps.edn: the :test alias, no overlay"
      (is (= {:aliases [:test] :sdeps nil} (wj/project-spec project))))
    (testing "a local.deps.edn overlay is carried as -Sdeps"
      (spit (io/file project "local.deps.edn") "{:deps {demo/x {:local/root \"../x\"}}}")
      (is (= '{:deps {demo/x {:local/root "../x"}}} (:sdeps (wj/project-spec project)))))
    (testing "an unreadable overlay is ignored, never fatal"
      (spit (io/file project "local.deps.edn") "{:deps")
      (is (nil? (:sdeps (wj/project-spec project)))))))

(deftest understand-samples-run-in-a-worker-from-a-shared-jvm
  (let [asked (atom nil)]
    (with-redefs [wj/serving-jvm? (constantly true)
                  wj/eval-in! (fn [dir form opts]
                                (reset! asked {:dir dir :form form})
                                {:value [{:ok? true :duration-ns 10 :value "{:a 1}"}
                                         {:ok? false :duration-ns 5 :error "bad"}]})]
      (let [obs (ask/observe "demo.core/f" {:sample [[1] [2]] :project-dir "/proj"})]
        (is (= :worker-jvm (:ran-in obs)))
        (is (= 2 (:calls obs)))
        (is (= 1 (:errors obs)))
        (is (= "/proj" (:dir @asked)))
        (is (= (ask/sample-form "demo.core/f" [[1] [2]]) (:form @asked)))))))

(deftest the-sample-form-runs-a-real-function
  (let [runs (eval (ask/sample-form "clojure.core/inc" [[1] ["x"]]))]
    (is (= {:ok? true :value "2"} (select-keys (first runs) [:ok? :value])))
    (is (false? (:ok? (second runs))))
    (is (= :unresolved (eval (ask/sample-form "no.such/fn" [[1]]))))))

(deftest the-generative-rung-runs-in-a-worker-from-a-shared-jvm
  (let [project (temp-project)
        file    (str project "/test/demo/core_test.clj")
        calls   (atom [])
        eval!   (fn [answers]
                  (fn [dir form _opts]
                    (swap! calls conj dir)
                    (get answers (count @calls))))]
    (testing "contracts are checked in the worker; saturated ones are not"
      (reset! calls [])
      (let [rep (rungs/verify-generative-in-worker
                 {:ns 'demo.core :file file}
                 (eval! {1 {:value {'f [:=> [:cat :int] :int]
                                    'g [:=> [:cat :any] :int]}}
                         2 {:value nil}}))]
        (is (= :ok (:status rep)))
        (is (= :worker-jvm (get-in rep [:details :ran-in])))
        (is (= 1 (get-in rep [:details :checked])))
        (is (= ['g] (get-in rep [:details :saturated])))
        (is (every? #(= (.getCanonicalPath (io/file project)) %) @calls))))
    (testing "a failing check refutes"
      (reset! calls [])
      (is (= :fail (:status (rungs/verify-generative-in-worker
                             {:ns 'demo.core :file file}
                             (eval! {1 {:value {'f [:=> [:cat :int] :int]}}
                                     2 {:value ["demo.core/f"]}}))))))
    (testing "a worker that cannot load the ns abstains, never passes"
      (reset! calls [])
      (is (= :skip (:status (rungs/verify-generative-in-worker
                             {:ns 'demo.core :file file}
                             (eval! {1 {:error "Could not locate demo/core"}}))))))
    (testing "no file, no project, no run"
      (is (= :no-project-dir
             (get-in (rungs/verify-generative-in-worker {:ns 'demo.core} (eval! {}))
                     [:details :reason]))))))

(deftest the-typed-rung-runs-in-a-worker-from-a-shared-jvm
  (let [project (temp-project)
        file    (str project "/test/demo/core_test.clj")
        seen    (atom nil)
        eval!   (fn [answer]
                  (fn [dir form opts] (reset! seen {:dir dir :form form :opts opts}) answer))]
    (testing "a clean check discharges the rung, and runs with the project's aliases"
      (let [rep (rungs/verify-typed-in-worker {:ns 'demo.core :file file} {} (eval! {:value {:errors 0}}))]
        (is (= :ok (:status rep)))
        (is (= :worker-jvm (get-in rep [:details :ran-in])))
        (is (= [:test] (get-in @seen [:opts :aliases])) "no :typed alias declared, none added")
        (is (some #{'demo.core} (flatten (seq (:form @seen))))
            "the placeholder is replaced by the target ns")))
    (testing "type errors refute"
      (let [rep (rungs/verify-typed-in-worker
                 {:ns 'demo.core :file file} {}
                 (eval! {:value {:errors 2 :type-errors [{:kind :x :message "m" :line 3}]}}))]
        (is (= :fail (:status rep)))
        (is (= 2 (get-in rep [:details :errors])))))
    (testing "not opted in or no checker: abstain, never pass"
      (is (= :skip (:status (rungs/verify-typed-in-worker {:ns 'demo.core :file file} {}
                                                          (eval! {:value :not-opted-in})))))
      (is (= :skip (:status (rungs/verify-typed-in-worker {:ns 'demo.core :file file} {}
                                                          (eval! {:value :dependency-missing}))))))
    (testing "a checker crash in the worker is a failure, not a pass"
      (is (= :fail (:status (rungs/verify-typed-in-worker {:ns 'demo.core :file file} {}
                                                          (eval! {:error "boom"}))))))))

(deftest the-launch-command-sandboxes-and-never-starts-a-runner
  (let [cmd (#'wj/launch-command {:aliases [:test] :sdeps {:deps {}} :port 5555})
        s   (str/join " " cmd)]
    (is (str/includes? s "-J-Duser.home=") "every default store path resolves into a sandbox")
    (is (not (str/includes? s (str "-J-Duser.home=" (System/getProperty "user.home") " ")))
        "never the real home")
    (is (str/includes? s "io-prepl"))
    (is (some #(= "-M:test:carto-worker" %) cmd)
        "the worker alias comes LAST, so it blanks any runner :main-opts")
    (is (str/includes? s ":carto-worker {:main-opts []}"))))

(deftest a-worker-evaluates-is-reused-and-is-sandboxed
  (let [project (temp-project)]
    (testing "a form is evaluated and its value comes back as data"
      (is (= {:value 3 :out ""} (select-keys (wj/eval-in! project '(+ 1 2) {:aliases [:test]})
                                            [:value :out]))))
    (testing "the worker's user.home is the sandbox, not this user's home"
      (let [{:keys [value]} (wj/eval-in! project '(System/getProperty "user.home") {:aliases [:test]})]
        (is (not= (System/getProperty "user.home") value))
        (is (str/includes? value "hive-carto-worker-home"))))
    (testing "the same key reuses the warm worker"
      (is (= 1 (count (workers-of project)))))
    (testing "an exception in the worker is an :error, and the worker survives it"
      (is (:error (wj/eval-in! project '(throw (ex-info "boom" {})) {:aliases [:test]})))
      (is (= 5 (:value (wj/eval-in! project '(+ 2 3) {:aliases [:test]})))))))

(deftest a-runaway-evaluation-kills-its-worker
  (let [project (temp-project)]
    (wj/eval-in! project '(+ 1 1) {:aliases [:test]})
    (is (= :carto/worker-timeout
           (try (wj/eval-in! project '(loop [] (recur)) {:aliases [:test] :timeout-ms 1500})
                nil
                (catch clojure.lang.ExceptionInfo e (:tag (ex-data e))))))
    (is (empty? (workers-of project)) "the killed worker left the pool")
    (testing "the next request gets a fresh worker"
      (is (= 7 (:value (wj/eval-in! project '(+ 3 4) {:aliases [:test]})))))))

(deftest run-tests-in-a-serving-jvm-runs-in-a-real-worker
  (let [project (temp-project)]
    (with-redefs [ops/serving-jvm? (constantly true)]
      (let [r    (ops/handle-run-tests {:namespace "demo.core-test" :directory project
                                        :scope project})
            text (:text r)]
        (is (str/includes? text "\"ran-in\":\"worker-jvm\""))
        (is (str/includes? text "\"passed?\":false") "the failing test is reported")
        (is (str/includes? text "\"fail\":1"))
        (is (str/includes? text "\"pass\":1"))))))
