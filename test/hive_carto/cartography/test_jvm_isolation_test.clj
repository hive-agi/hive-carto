;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.test-jvm-isolation-test
  "No test JVM may be able to COMPUTE the live Datalevin path.

   The host (hive-mcp, on the dev/test classpath through local.deps.edn)
   resolves its KG store at load time from `user.home`:
   `<user.home>/.local/share/hive-mcp/datalevin`. A test that merely OPENS that
   store can migrate it; that is how the shared 0.10.18 store was migrated
   from a test run. The :test alias therefore
   redirects `user.home` to target/test-home, and this namespace fails the
   moment that jvm-opt is dropped.

   CI has no host on the classpath; the host-path assertion then skips with a
   message, and the property assertions still run."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :refer [rescue]]))

(def ^:private live-store-suffix
  "Where the host keeps its KG Datalevin store, relative to a home."
  "/.local/share/hive-mcp/datalevin")

(def ^:private redirected-home
  "The user.home the :test alias must set."
  "target/test-home")

(defn- real-home
  "The operator's real home, read from the environment (the JVM property is
   the thing under test, so it cannot be the witness). nil when unset."
  []
  (some-> (System/getenv "HOME") str/trim not-empty))

(defn- under?
  "True when path `p` is `root` or lies below it."
  [root p]
  (and (string? root) (string? p)
       (or (= p root) (str/starts-with? p (str root "/")))))

(deftest the-test-alias-marks-this-jvm-as-a-test
  (is (= "true" (System/getProperty "hive.carto.test"))
      "deps.edn :test :jvm-opts must keep -Dhive.carto.test=true"))

(deftest the-test-alias-redirects-user-home
  (testing "user.home is the project-local test home, not the real one"
    (is (= redirected-home (System/getProperty "user.home"))
        (str "deps.edn :test :jvm-opts must carry -Duser.home=" redirected-home
             "; user.home reads " (pr-str (System/getProperty "user.home")))))
  (testing "the real home has not leaked into user.home"
    (if-let [home (real-home)]
      (is (not (under? home (System/getProperty "user.home")))
          "user.home must not be the real $HOME or a path inside it")
      (println "SKIP real-home leak check: HOME is unset in this JVM"))))

(deftest the-alias-itself-declares-the-redirect
  (testing "deps.edn is the source of truth, so a JVM started any other way
            still finds the alias pinned"
    (let [opts (get-in (edn/read-string (slurp "deps.edn"))
                       [:aliases :test :jvm-opts])]
      (is (some #{(str "-Duser.home=" redirected-home)} opts) (pr-str opts))
      (is (some #{"-Dhive.carto.test=true"} opts) (pr-str opts)))))

(defn- host-default-db-path
  "The host's load-time default KG store path, or nil when no host is on
   this classpath (the CI case)."
  []
  (some-> (rescue nil (requiring-resolve
                       'hive-mcp.knowledge-graph.store.datalevin-config/default-db-path))
          deref))

(deftest the-host-cannot-compute-the-live-store-path
  (if-let [db-path (host-default-db-path)]
    (do
      (is (str/ends-with? db-path live-store-suffix)
          (str "the host's default path changed shape: " db-path))
      (when-let [home (real-home)]
        (is (not (under? home db-path))
            (str "the host resolved the LIVE store path " db-path))))
    (println "SKIP host default-db-path check: hive-mcp is not on this classpath")))
