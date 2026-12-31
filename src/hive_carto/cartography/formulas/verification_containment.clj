;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.verification-containment
  "Hard resource containment port for formula verification workers.

   prlimit ceilings are per-process compatibility bounds; they do not cap the
   memory or task count of a whole descendant set. This namespace adds a
   disposable cgroup scope around the host command: a pure core (argv builders,
   controller check, fail-closed gate, evidence) and one adapter that drives
   `systemd-run --user --scope`. The adapter is a port implementation, so the
   process boundary depends on IContainment, not on systemd."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [hive-dsl.result :as r])
  (:import [java.nio.file Files LinkOption Paths]
           [java.util.concurrent TimeUnit]))

(def containment-capability
  "Capability a cgroup containment adapter provides on top of :sandbox/os."
  :sandbox/cgroup)

(def default-systemd-run-binary
  "/usr/bin/systemd-run")

(def default-systemctl-binary
  "/usr/bin/systemctl")

(def required-controllers
  "cgroup v2 controllers the user manager must delegate for hard limits."
  #{"memory" "pids"})

(def containment-limits
  "Hard per-workload cgroup ceilings. Unlike prlimit these bound the whole
   descendant set: memory (swap disabled) and the number of tasks."
  {:memory-max-bytes 1073741824
   :memory-swap-max-bytes 0
   :tasks-max 512})

(defn- unit-char?
  [c]
  (let [n (int c)]
    (or (<= (int \a) n (int \z))
        (<= (int \0) n (int \9))
        (= \- c))))

(defn unit-name
  "Transient scope unit name for a token. Only [a-z0-9-] survive, so the name is
   always a legal unit name and can never smuggle an option or a path."
  [token]
  (let [safe (apply str (filter unit-char? (str/lower-case (str token))))]
    (str "hive-verify-" (if (str/blank? safe) "x" safe) ".scope")))

(defn systemd-run-argv
  "Pure: wrap command in a disposable systemd user scope enforcing limits."
  [binary unit limits command]
  (vec
   (concat
    [binary "--user" "--scope" "--quiet" "--collect"
     (str "--unit=" unit)
     "-p" (str "MemoryMax=" (:memory-max-bytes limits))
     "-p" (str "MemorySwapMax=" (:memory-swap-max-bytes limits))
     "-p" (str "TasksMax=" (:tasks-max limits))
     "--"]
    command)))

(defn reap-argv
  "Pure: argv that stops the scope, killing every descendant left inside it."
  [systemctl unit]
  [systemctl "--user" "stop" unit])

(def wrapper-environment-keys
  "The only parent-environment keys a `systemd-run --user` wrapper is given."
  ["DBUS_SESSION_BUS_ADDRESS" "XDG_RUNTIME_DIR"])

(defn wrapper-environment
  "Pure: the parent environment a `systemd-run --user` wrapper itself needs.

   The verification child gets a cleared, explicitly-written environment, so a
   wrapper launched under it cannot reach the user manager and dies with
   \"$DBUS_SESSION_BUS_ADDRESS and $XDG_RUNTIME_DIR not defined\". Only these
   two keys are handed to the wrapper, and only when the host actually has
   them; the sandboxed worker never sees either, because bubblewrap re-clears
   the environment with --clearenv and writes only its own --setenv keys."
  [parent-environment]
  (let [parent-environment (or parent-environment {})
        needed wrapper-environment-keys]
    (into {}
          (keep (fn [key]
                  (let [value (get parent-environment key)]
                    (when-not (str/blank? (str value))
                      [key (str value)]))))
          needed)))

(defn reap-already-gone?
  "Pure: `systemctl --user stop` on a scope that already exited under --collect
   answers exit 5. That is the expected shape after a clean run, not a failure."
  [reap-result]
  (= 5 (:exit reap-result)))

(defn controller-shortfall
  "Pure: required controllers missing from a cgroup.controllers text. A nil
   (unreadable) text misses all of them."
  [controllers-text]
  (let [present (set (remove str/blank?
                             (str/split (str controllers-text) #"\s+")))]
    (set/difference required-controllers present)))

(defn evidence
  "Pure: what was enforced, for process-evidence."
  [unit limits]
  {:backend :systemd-user-scope
   :unit unit
   :enforced {:memory-max (:memory-max-bytes limits)
              :memory-swap-max (:memory-swap-max-bytes limits)
              :tasks-max (:tasks-max limits)}})

(defn gate
  "Pure fail-closed gate over a probe report: ok with the report when
   containment is available, else a verification-capability-shortfall."
  [probe]
  (if (true? (:available? probe))
    (r/ok probe)
    (r/err :formula/verification-capability-shortfall
           {:shortfall containment-capability
            :missing-capabilities #{containment-capability}
            :capability-evidence probe})))

(defprotocol IContainment
  "Port: disposable hard resource containment around a host command."
  (probe [this]
    "Report {:available? bool :reason kw ...}; never throws.")
  (contain-command [this unit limits command]
    "Return {:command argv :evidence map} running command inside unit.")
  (reap! [this unit]
    "Stop unit and every descendant; return {:exit n}."))

(defn- path-of
  [value]
  (Paths/get (str value) (make-array String 0)))

(defn- executable?
  [binary]
  (let [path (path-of binary)]
    (and (.isAbsolute path) (Files/isExecutable path))))

(defn- user-manager-controllers-path
  []
  (let [uid (long (Files/getAttribute (path-of "/proc/self") "unix:uid"
                                      (make-array LinkOption 0)))]
    (str "/sys/fs/cgroup/user.slice/user-" uid ".slice/user@" uid
         ".service/cgroup.controllers")))

(defn- read-user-manager-controllers
  "Default controllers reader; nil when the user manager cgroup is unreadable."
  []
  (try (slurp (user-manager-controllers-path))
       (catch Throwable _ nil)))

(defn- run-reap-command!
  [argv]
  (try
    (let [process (.start (ProcessBuilder. ^java.util.List argv))]
      (.close (.getOutputStream process))
      (if (.waitFor process 10000 TimeUnit/MILLISECONDS)
        {:exit (.exitValue process)}
        (do (.destroyForcibly process) {:exit nil :timed-out? true})))
    (catch Throwable throwable
      {:exit nil :error (ex-message throwable)})))

(defn probe-report
  "Pure over its inputs: the probe report for binaries' executability and the
   delegated controllers text."
  [{:keys [systemd-run systemctl systemd-run-ok? systemctl-ok? controllers-text]}]
  (let [missing (controller-shortfall controllers-text)]
    (cond
      (not systemd-run-ok?)
      {:available? false :reason :systemd-run-unavailable :binary systemd-run}

      (not systemctl-ok?)
      {:available? false :reason :systemctl-unavailable :binary systemctl}

      (seq missing)
      {:available? false :reason :controllers-missing
       :missing-controllers missing}

      :else
      {:available? true :reason nil :backend :systemd-user-scope})))

(defrecord SystemdUserScopeContainment
           [systemd-run systemctl read-controllers reap-fn]
  IContainment
  (probe [_]
    (try
      (probe-report {:systemd-run systemd-run
                     :systemctl systemctl
                     :systemd-run-ok? (executable? systemd-run)
                     :systemctl-ok? (executable? systemctl)
                     :controllers-text (read-controllers)})
      (catch Throwable throwable
        {:available? false :reason :probe-exception
         :message (ex-message throwable)})))
  (contain-command [_ unit limits command]
    {:command (systemd-run-argv systemd-run unit limits command)
     :evidence (evidence unit limits)})
  (reap! [_ unit]
    (reap-fn (reap-argv systemctl unit))))

(defn systemd-user-scope
  "Production containment adapter; the options are test seams."
  ([] (systemd-user-scope {}))
  ([{:keys [systemd-run systemctl read-controllers reap-fn]
     :or {systemd-run default-systemd-run-binary
          systemctl default-systemctl-binary
          read-controllers read-user-manager-controllers
          reap-fn run-reap-command!}}]
   (->SystemdUserScopeContainment systemd-run systemctl
                                  read-controllers reap-fn)))

(defn contained-command
  "Gate then wrap: ok {:command :evidence :unit} when containment is available,
   else the fail-closed shortfall. No process is created here."
  [containment token limits command]
  (let [gated (gate (probe containment))]
    (if (r/err? gated)
      gated
      (let [unit (unit-name token)]
        (r/ok (assoc (contain-command containment unit limits command)
                     :unit unit))))))
