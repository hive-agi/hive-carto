(ns hive-carto.candidate.image-safe-test
  "Cold, temp-only proofs for protocol-safe candidate observation."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.candidate.composition :as composition]
            [hive-carto.candidate.image-safe :as image-safe]
            [hive-carto.candidate.observe :as observe]
            [hive-carto.carto-editing.behavior-iso :as biso]
            [hive-dsl.result :as r])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)
           (java.util UUID)))

(defn- tmp-dir
  []
  (str (Files/createTempDirectory "candidate-image-safe-"
                                  (make-array FileAttribute 0))))

(defn- fixture-ns
  []
  (symbol (str "candidate.image-safe-fixture-" (UUID/randomUUID))))

(defn- fixture-source
  [ns-sym divergent?]
  (str "(ns " ns-sym ")\n\n"
       "(defprotocol ImageSafeProtocol\n"
       "  (read-value [x]))\n\n"
       "(defrecord ImageSafeRecord [value]\n"
       "  ImageSafeProtocol\n"
       "  (read-value [_] value))\n\n"
       "(defn moved [x]\n"
       (if divergent?
         "  (inc (read-value (->ImageSafeRecord x))))\n\n"
         "  (read-value (->ImageSafeRecord x)))\n\n")
       "(def sentinel (->ImageSafeRecord 17))\n"))

(defn- ns-file!
  [root ns-sym source]
  (let [relative (-> (str ns-sym)
                     (str/replace "-" "_")
                     (str/replace "." java.io.File/separator))
        file (io/file root "src" (str relative ".clj"))]
    (.mkdirs (.getParentFile file))
    (spit file source)
    (.getAbsolutePath file)))

(defn- fixture-file!
  [root ns-sym divergent?]
  (ns-file! root ns-sym (fixture-source ns-sym divergent?)))

(deftest protocol-defining-preview-is-observed-without-live-reload
  (testing "[CANDIDATE-IMAGE-SAFE] fresh JVM owns the protocol redefinition"
    (let [root (tmp-dir)
          ns-sym (fixture-ns)
          file (fixture-file! root ns-sym false)
          qn (str ns-sym "/moved")
          _ (load-file file)
          pre-bindings (biso/snapshot-bindings [qn])
          protocol-var (ns-resolve ns-sym 'ImageSafeProtocol)
          protocol-root @protocol-var
          read-value-var (ns-resolve ns-sym 'read-value)
          sentinel @(ns-resolve ns-sym 'sentinel)
          samples {qn [[1] [7] [41]]}]
      ;; The materialized POST file still defines the protocol. Reloading this
      ;; path in the parent would replace protocol-root and break sentinel.
      (spit file (str (fixture-source ns-sym false) "\n;; materialized post\n"))
      (let [result
            (with-redefs [observe/malli-samples (fn [_ _] samples)
                          biso/reload-changed-namespaces!
                          (fn [_]
                            (throw (ex-info "live reload forbidden" {})))]
              (observe/behavior-verdict
               root #{qn} pre-bindings [file]))]
        (is (r/ok? result))
        (is (true? (get-in result [:ok :behavior-equivalent?])))
        (is (= :fresh-jvm (get-in result [:ok :behavior/isolation])))
        (is (= 3 (get-in result [:ok :samples-run])))
        (is (empty? (get-in result [:ok :unsamplable])))
        (is (identical? protocol-root @protocol-var)
            "parent protocol identity is unchanged")
        (is (= 17 (@read-value-var sentinel))
            "record compiled against the parent protocol still works")))))

(deftest protocol-defining-cross-namespace-move-is-observed
  (testing "a source anchor follows its unique moved var in the fresh image"
    (let [root (tmp-dir)
          source-ns (fixture-ns)
          target-ns (fixture-ns)
          target-pre
          (str "(ns " target-ns ")\n\n"
               "(defprotocol ImageSafeProtocol\n"
               "  (read-value [x]))\n\n"
               "(defrecord ImageSafeRecord [value]\n"
               "  ImageSafeProtocol\n"
               "  (read-value [_] value))\n\n"
               "(def sentinel (->ImageSafeRecord 23))\n")
          source-pre
          (str "(ns " source-ns "\n"
               "  (:require [" target-ns " :as target]))\n\n"
               "(defn moved [x]\n"
               "  (target/read-value (target/->ImageSafeRecord x)))\n")
          target-file (ns-file! root target-ns target-pre)
          source-file (ns-file! root source-ns source-pre)
          _ (load-file target-file)
          _ (load-file source-file)
          qn (str source-ns "/moved")
          pre-bindings (biso/snapshot-bindings [qn])
          protocol-var (ns-resolve target-ns 'ImageSafeProtocol)
          protocol-root @protocol-var
          read-value-var (ns-resolve target-ns 'read-value)
          sentinel @(ns-resolve target-ns 'sentinel)
          samples {qn [[2] [11] [29]]}]
      (spit source-file
            (str "(ns " source-ns "\n"
                 "  (:require [" target-ns " :as target]))\n"))
      (spit target-file
            (str target-pre
                 "\n(defn moved [x]\n"
                 "  (read-value (->ImageSafeRecord x)))\n"))
      (let [result
            (with-redefs [observe/malli-samples (fn [_ _] samples)
                          biso/reload-changed-namespaces!
                          (fn [_]
                            (throw (ex-info "live reload forbidden" {})))]
              (observe/behavior-verdict
               root #{qn} pre-bindings [source-file target-file]))]
        (is (r/ok? result))
        (is (true? (get-in result [:ok :behavior-equivalent?])))
        (is (= :fresh-jvm (get-in result [:ok :behavior/isolation])))
        (is (= 3 (get-in result [:ok :samples-run])))
        (is (empty? (get-in result [:ok :unsamplable])))
        (is (identical? protocol-root @protocol-var))
        (is (= 23 (@read-value-var sentinel)))))))

(deftest isolated-post-divergence-is-real-refuting-evidence
  (let [root (tmp-dir)
        ns-sym (fixture-ns)
        file (fixture-file! root ns-sym false)
        qn (str ns-sym "/moved")
        _ (load-file file)
        pre-bindings (biso/snapshot-bindings [qn])
        protocol-var (ns-resolve ns-sym 'ImageSafeProtocol)
        protocol-root @protocol-var
        samples {qn [[1] [7]]}]
    (spit file (fixture-source ns-sym true))
    (let [result (image-safe/verify!
                  {:scope root
                   :anchor-qns #{qn}
                   :pre-bindings pre-bindings
                   :samples-by-qn samples
                   :changed-files [file]})]
      (is (r/err? result))
      (is (= :behavior/divergent (:error result)))
      (is (= :fresh-jvm (:behavior/isolation result)))
      (is (= 2 (count (:divergences result))))
      (is (identical? protocol-root @protocol-var)))))

(deftest image-unsafe-siblings-are-valid-move-destinations
  (let [root (tmp-dir)
        dir (io/file root "src" "demo")
        source (io/file dir "source.clj")
        protocol-target (io/file dir "protocol_target.clj")]
    (.mkdirs dir)
    (spit source "(ns demo.source)\n(defn source [] :source)\n")
    (spit protocol-target
          "(ns demo.protocol-target)\n(defprotocol P (p [x]))\n")
    (with-redefs [composition/ns-file
                  (fn [_ _] (.getAbsolutePath source))]
      (is (= [(.getAbsolutePath protocol-target)]
             (composition/sibling-namespaces root "demo.source"))))))

(deftest worker-scope-refusal-is-loud-abstention
  (let [scope (tmp-dir)
        outside (tmp-dir)
        ns-sym (fixture-ns)
        file (fixture-file! outside ns-sym false)
        qn (str ns-sym "/moved")
        result (image-safe/verify!
                {:scope scope
                 :anchor-qns #{qn}
                 :pre-bindings {qn identity}
                 :samples-by-qn {qn [[1]]}
                 :changed-files [file]})]
    (is (r/ok? result))
    (is (= :fresh-jvm (get-in result [:ok :behavior/isolation])))
    (is (= [{:qn qn :reason :isolated-worker-failed}]
           (get-in result [:ok :unsamplable])))
    (is (= :behavior/image-safe-files-outside-scope
           (get-in result [:ok :worker-error :error])))))
