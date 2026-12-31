(ns hive-carto.cartography.formulas.verification-containment-test
  "Hard verification containment: a pure core (argv, controller check, gate,
   evidence) pinned by a trifecta, and the fail-closed wrapper exercised
   against a stub IContainment port. No process is started."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.formulas.verification-containment :as subject]
            [hive-dsl.result :as r]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private limits
  {:memory-max-bytes 1048576 :memory-swap-max-bytes 0 :tasks-max 16})

(defn containment-case
  "Pure core over [controllers-text token command]: argv, shortfall, unit."
  [[controllers-text token command]]
  (let [unit (subject/unit-name token)]
    {:unit unit
     :argv (subject/systemd-run-argv "/usr/bin/systemd-run" unit limits command)
     :shortfall (subject/controller-shortfall controllers-text)
     :reap (subject/reap-argv "/usr/bin/systemctl" unit)
     :evidence (subject/evidence unit limits)}))

(def inputs
  [["cpu memory pids" "abc-123" ["java" "-version"]]
   ["cpu memory" "abc" ["true"]]
   ["" "abc" ["true"]]
   [nil "ABC;rm -rf /" ["true"]]
   ["memory pids" "--x" ["echo" "a b"]]])

(deftrifecta containment
  hive-carto.cartography.formulas.verification-containment-test/containment-case
  {:golden-path "test/golden/cartography/verification-containment.edn"
   :cases       (into {} (map (fn [i] [(pr-str i) i])) inputs)
   :gen         (gen/elements inputs)
   :pred        (fn [{:keys [unit argv]}]
                  (and (re-matches #"hive-verify-[a-z0-9-]+\.scope" unit)
                       (some #{(str "--unit=" unit)} argv)))
   :num-tests   30
   :mutations   [["no-tasks-max"
                  (fn [[_ token command]]
                    (let [unit (subject/unit-name token)]
                      {:unit unit
                       :argv (vec (concat ["/usr/bin/systemd-run" "--scope"]
                                          command))}))]
                 ["raw-token-unit"
                  (fn [[_ token command]]
                    (let [unit (str "hive-verify-" token ".scope")]
                      {:unit unit
                       :argv (subject/systemd-run-argv
                              "/usr/bin/systemd-run" unit limits command)}))]]})

(defrecord StubContainment [report reaped]
  subject/IContainment
  (probe [_] report)
  (contain-command [_ unit lim command]
    {:command (subject/systemd-run-argv "/stub" unit lim command)
     :evidence (subject/evidence unit lim)})
  (reap! [_ unit] (swap! reaped conj unit) {:exit 0}))

(deftest unavailable-containment-fails-closed
  (let [out (subject/contained-command
             (->StubContainment {:available? false
                                 :reason :controllers-missing} (atom []))
             "t1" limits ["true"])]
    (is (r/err? out))
    (is (= :formula/verification-capability-shortfall (:error out)))
    (is (= #{:sandbox/cgroup} (:missing-capabilities out)))))

(deftest available-containment-wraps-the-command
  (let [out (subject/contained-command
             (->StubContainment {:available? true} (atom []))
             "t1" limits ["java" "-version"])]
    (is (r/ok? out))
    (is (= "hive-verify-t1.scope" (:unit (:ok out))))
    (is (= ["java" "-version"] (take-last 2 (:command (:ok out)))))
    (is (= 16 (get-in (:ok out) [:evidence :enforced :tasks-max])))))

(deftest probe-report-fails-closed-per-reason
  (let [base {:systemd-run "/a" :systemctl "/b"
              :systemd-run-ok? true :systemctl-ok? true
              :controllers-text "cpu memory pids"}]
    (is (true? (:available? (subject/probe-report base))))
    (is (= :systemd-run-unavailable
           (:reason (subject/probe-report (assoc base :systemd-run-ok? false)))))
    (is (= :systemctl-unavailable
           (:reason (subject/probe-report (assoc base :systemctl-ok? false)))))
    (is (= #{"pids"}
           (:missing-controllers
            (subject/probe-report (assoc base :controllers-text "cpu memory")))))
    (is (= :controllers-missing
           (:reason (subject/probe-report (assoc base :controllers-text nil)))))))

(deftest adapter-probe-and-reap-use-injected-seams
  (let [calls (atom [])
        adapter (subject/systemd-user-scope
                 {:systemd-run "/nonexistent/systemd-run"
                  :read-controllers (constantly "memory pids")
                  :reap-fn (fn [argv] (swap! calls conj argv) {:exit 0})})]
    (is (= :systemd-run-unavailable (:reason (subject/probe adapter))))
    (is (= {:exit 0} (subject/reap! adapter "u.scope")))
    (is (= [["/usr/bin/systemctl" "--user" "stop" "u.scope"]] @calls))))

(deftest wrapper-environment-carries-only-the-user-manager-keys
  (testing "systemd-run needs its bus; nothing else may leak to the wrapper"
    (is (= {"DBUS_SESSION_BUS_ADDRESS" "unix:path=/run/user/1000/bus"
            "XDG_RUNTIME_DIR" "/run/user/1000"}
           (subject/wrapper-environment
            {"XDG_RUNTIME_DIR" "/run/user/1000"
             "DBUS_SESSION_BUS_ADDRESS" "unix:path=/run/user/1000/bus"
             "SECRET_TOKEN" "must-not-propagate"
             "HOME" "/home/x"}))
        "an unrecognised key is never forwarded, so a secret cannot reach the wrapper"))
  (testing "absent or blank values are dropped, never emitted empty"
    (is (= {} (subject/wrapper-environment {})))
    (is (= {} (subject/wrapper-environment nil)))
    (is (= {} (subject/wrapper-environment {"XDG_RUNTIME_DIR" ""
                                            "DBUS_SESSION_BUS_ADDRESS" nil})))
    (is (= {"XDG_RUNTIME_DIR" "/run/user/1000"}
           (subject/wrapper-environment {"XDG_RUNTIME_DIR" "/run/user/1000"})))))

(deftest reap-exit-5-means-the-scope-already-ended
  (testing "--collect removes the unit on exit, so stop reports 5 (no such unit)"
    (is (true? (subject/reap-already-gone? {:exit 5})))
    (is (false? (subject/reap-already-gone? {:exit 0})))
    (is (false? (subject/reap-already-gone? {})))
    (is (false? (subject/reap-already-gone? nil)))))
