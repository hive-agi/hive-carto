;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.hydration-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.candidate.fixtures :as fixtures]
            [hive-carto.candidate.hydration :as hydration]
            [hive-contracts.candidate.world :as world]
            [hive-dsl.result :as r]))

(defn- ok!
  [result]
  (is (r/ok? result) (pr-str result))
  (:ok result))

(deftest exact-source-becomes-operable-data-with-lossless-source
  (doseq [source ["(defn inc2 [x] (+ x 2))"
                  "{:plain :data}"
                  "nil"
                  "^:private (def answer 42)"]]
    (testing source
      (let [parsed (ok! (hydration/source->data source))]
        (is (contains? parsed :form/sexpr)
            "nil is data, never the failure sentinel")
        (is (= source (:form/source parsed)))
        (is (= source (:ok (hydration/data->source parsed))))
        (is (some? (:form/cst parsed)))))))

(deftest parse-outcomes-never-collapse-to-nil
  (is (= :hydration/unreadable
         (:error (hydration/source->data "(defn broken ["))))
  (let [multi (hydration/source->data "(def a 1)\n(def b 2)")]
    (is (= :hydration/multi-form (:error multi)))
    (is (= :multi-form (:outcome multi)))
    (is (= 2 (:form-count multi))))
  (let [conditional
        (hydration/source->data
         "#?(:clj (def platform :clj) :cljs (def platform :cljs))")]
    (is (= :hydration/reader-conditional (:error conditional)))
    (is (= :reader-conditional (:outcome conditional))))
  (is (= :hydration/non-canonical-payload
         (:error (hydration/source->data ["(def a 1)" "...truncated..."])))))

(deftest hits-are-proposals-and-exact-world-source-is-authoritative
  (let [world-ref (fixtures/sealed-world "a")
        source "(defn exact [x] (inc x))"
        calls (atom [])
        store
        (hydration/->FnExactSourceStore
         (fn [source-ref qn]
           (swap! calls conj [source-ref qn])
           (r/ok (hydration/exact-source source-ref qn source))))
        result
        (hydration/hydrate-hit
         store world-ref
         {:qn "demo/exact"
          :content ["(defn exact" "...vector payload truncated..."]
          :projection/basis-hash (:world/basis-hash world-ref)})
        hydrated (ok! result)]
    (is (= [[(:world/source world-ref) "demo/exact"]] @calls))
    (is (= '(defn exact [x] (inc x)) (:form/sexpr hydrated)))
    (is (= source (:form/source hydrated)))
    (is (false? (:proposal/canonical? hydrated)))
    (is (vector? (:proposal/value hydrated)))))

(deftest stale-and-dishonest-source-envelopes-are-refused
  (let [world-ref (fixtures/sealed-world "a")
        good-store
        (hydration/->FnExactSourceStore
         (fn [source-ref qn]
           (r/ok (hydration/exact-source source-ref qn "(def x 1)"))))]
    (is (= :hydration/stale-projection
           (:error
            (hydration/hydrate-hit
             good-store world-ref
             {:qn "demo/x"
              :projection/basis-hash (apply str (repeat 64 "f"))}))))
    (let [bad-store
          (hydration/->FnExactSourceStore
           (fn [source-ref _qn]
             (r/ok (hydration/exact-source source-ref "wrong/qn" "(def x 1)"))))]
      (is (= :hydration/qn-mismatch
             (:error (hydration/hydrate-qn bad-store world-ref "demo/x")))))
    (let [non-result (hydration/->FnExactSourceStore (fn [_ _] "(def x 1)"))]
      (is (= :hydration/non-result-source-store
             (:error (hydration/hydrate-qn non-result world-ref "demo/x")))))))

(defn- run-git!
  [directory & args]
  (let [command (into ["git" "-C" (.getAbsolutePath directory)] args)
        builder (doto (ProcessBuilder.
                       ^"[Ljava.lang.String;"
                       (into-array String command))
                  (.redirectErrorStream true))
        process (.start builder)
        output (slurp (.getInputStream process))
        exit (.waitFor process)]
    (when-not (zero? exit)
      (throw (ex-info "git fixture command failed"
                      {:command command :exit exit :output output})))
    (.trim output)))

(defn- delete-tree!
  [root]
  (doseq [file (reverse (file-seq root))]
    (.delete file)))

(defn- git-world
  [as-of]
  (let [lineage "git-hydration-fixture"
        snapshot
        (fn [system hash-coordinate]
          {:snapshot/system system
           :snapshot/id (str (name system) "-snapshot")
           :snapshot/hash (world/sha256 [system hash-coordinate])
           :snapshot/lineage lineage
           :snapshot/as-of hash-coordinate})]
    (:ok
     (world/seal-world
      {:world/version 1
       :world/source (snapshot :git as-of)
       :world/carto (snapshot :carto "scan-1")
       :world/action-algebra (snapshot :action-algebra "head-1")}))))

(deftest git-adapter-reads-the-worldref-commit-not-head-or-vector-payload
  (let [root (.toFile
              (java.nio.file.Files/createTempDirectory
               "hive-carto-git-hydration"
               (make-array java.nio.file.attribute.FileAttribute 0)))]
    (try
      (run-git! root "init" "-q")
      (run-git! root "config" "user.name" "Hive Test")
      (run-git! root "config" "user.email" "hive-test@example.invalid")
      (run-git! root "config" "commit.gpgsign" "false")
      (let [source-file (java.io.File. root "src/demo/core.clj")]
        (.mkdirs (.getParentFile source-file))
        (spit source-file
              "(ns demo.core)\n\n(defn answer [] :old)\n\n(def other 1)\n")
        (run-git! root "add" "src/demo/core.clj")
        (run-git! root "commit" "-q" "-m" "old")
        (let [old-commit (run-git! root "rev-parse" "HEAD")
              world-ref (git-world old-commit)
              store (hydration/git-exact-source-store
                     (.getAbsolutePath root)
                     {"demo.core/answer" "src/demo/core.clj"})
              hit {:qn "demo.core/answer"
                   :content "(defn answer [] :truncated"
                   :projection/basis-hash (:world/basis-hash world-ref)}]
          (spit source-file
                "(ns demo.core)\n\n(defn answer [] :new)\n\n(def other 2)\n")
          (run-git! root "add" "src/demo/core.clj")
          (run-git! root "commit" "-q" "-m" "new")
          (let [result (hydration/hydrate-hit store world-ref hit)
                hydrated (ok! result)]
            (is (= "(defn answer [] :old)" (:form/source hydrated)))
            (is (= '(defn answer [] :old) (:form/sexpr hydrated)))
            (is (= "(defn answer [] :truncated"
                   (:proposal/value hydrated)))
            (is (false? (:proposal/canonical? hydrated))))
          (testing "missing and unsafe historical coordinates stay explicit"
            (is (= :hydration/unsafe-source-path
                   (:error
                    (hydration/read-exact-source
                     (hydration/git-exact-source-store
                      (.getAbsolutePath root)
                      {"demo.core/answer" "../escape.clj"})
                     (:world/source world-ref)
                     "demo.core/answer"))))
            (is (= :hydration/qn-not-found
                   (:error
                    (hydration/read-exact-source
                     (hydration/git-exact-source-store
                      (.getAbsolutePath root)
                      {"demo.core/missing" "src/demo/core.clj"})
                     (:world/source world-ref)
                     "demo.core/missing")))))))
      (finally
        (delete-tree! root)))))
