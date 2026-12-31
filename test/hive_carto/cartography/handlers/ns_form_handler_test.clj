(ns hive-carto.cartography.handlers.ns-form-handler-test
  (:require [clojure.string :as str]
            [clojure.data.json :as json]
            [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.handlers.form-ops :as ops]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.carto-editing.ns-docstring :as ns-docstring]))

(def ^:private source
  "(ns demo.core\n  \"old\"\n  ^{:author \"A\"}\n  ;; keep\n  (:require [clojure.string :as str]))\n(defn live [] :ok)\n")

(defn- temp-source []
  (let [f (doto (java.io.File/createTempFile "carto-ns-form-" ".clj") .deleteOnExit)]
    (spit f source)
    (.getAbsolutePath f)))

(defn- payload [result]
  (if-let [text (:text result)]
    (json/read-str text :key-fn keyword)
    result))

(defn- exercise
  [{:keys [operation hit?]}]
  (let [path (temp-source)
        writes (atom [])
        any-calls (atom 0)
        ports {:resolve-scoped (fn [_ _] (when hit? path))
               :resolve-any (fn [_] (swap! any-calls inc) path)
               :read-source slurp
               :write-source (fn [file scope requester hash content]
                               (swap! writes conj [file scope requester hash content])
                               {:write-mode :indexed})}
        params {:qn "demo.core/ns" :scope "isolated"}]
    (binding [ops/*ns-form-ports* ports]
      (let [result (payload (case operation
                              :read (ops/handle-read-form params)
                              :preview (ops/handle-write-form
                                        (assoc params :new-body "\"new\"" :preview? true))
                              :write (ops/handle-write-form
                                      (assoc params :new-body "\"new\""))))]
        {:error? (boolean (:error result))
         :scope-named? (str/includes? (str (:error result)) "isolated")
         :docstring (:docstring result)
         :mode (some-> (:mode result) keyword)
         :write-count (count @writes)
         :any-count @any-calls
         :preserved? (or (not= operation :write) (not hit?)
                         (= (str/replace source "\"old\"" "\"new\"")
                            (nth (first @writes) 4 nil)))
         :guarded? (or (not= operation :write) (not hit?)
                       (= (fg/content-hash source)
                          (nth (first @writes) 3 nil)))}))))

(def ^:private cases
  {:read {:operation :read :hit? true}
   :preview {:operation :preview :hit? true}
   :write {:operation :write :hit? true}
   :read-miss {:operation :read :hit? false}
   :write-miss {:operation :write :hit? false}})

(deftrifecta ns-form-handler-contract exercise
  {:cases cases
   :golden-path "test/golden/hive-carto/ns-form-handler.edn"
   :gen (gen/elements (vec (vals cases)))
   :num-tests 20
   :pred (fn [out] (and (map? out) (zero? (:any-count out))
                        (:preserved? out) (:guarded? out)))
   :mutations [["no-read" (fn [_] {:mode :ns-form})]
               ["no-write" (fn [_] {:write-count 0})]]})

(deftest ns-form-handler-read-preview-and-write
  (let [read (exercise (:read cases))
        preview (exercise (:preview cases))
        write (exercise (:write cases))]
    (is (= "old" (:docstring read)))
    (is (= :ns-form (:mode read)))
    (is (= 0 (:write-count preview)))
    (is (= 1 (:write-count write)))
    (is (= :ns-docstring (:mode write)))
    (is (:preserved? write))
    (is (:guarded? write))))

(deftest explicit-scope-miss-does-not-search-siblings
  (doseq [operation [:read :write]]
    (let [out (exercise (assoc (get cases (if (= operation :read) :read-miss :write-miss))
                          :operation operation))]
      (is (:error? out))
      (is (:scope-named? out))
      (is (zero? (:any-count out)))
      (is (zero? (:write-count out))))))

(deftest ordinary-def-qn-retains-single-file-route
  (let [path (temp-source)
        out (payload (ops/handle-read-form {:qn "demo.core/live" :file path}))]
    (is (= "single-file" (:mode out)))
    (is (str/includes? (:content out) "(defn live [] :ok)"))))

(def ^:private ns-var-source
  "(ns demo.core\n  \"old\")\n\n(def ns \"a var literally named ns\")\n(defn live [] :ok)\n")

(deftest a-var-literally-named-ns-is-refused-with-both-lines-not-guessed
  (let [writes (atom [])
        ports  {:resolve-scoped (fn [_ _] "/scope/demo/core.clj")
                :resolve-any    (fn [_] "/scope/demo/core.clj")
                :read-source    (constantly ns-var-source)
                :write-source   (fn [& args] (swap! writes conj args) {:write-mode :indexed})}
        params {:qn "demo.core/ns" :scope "isolated"}]
    (binding [ops/*ns-form-ports* ports]
      (doseq [[op out] {:read    (payload (ops/handle-read-form params))
                        :preview (payload (ops/handle-write-form
                                           (assoc params :new-body "\"new\"" :preview? true)))
                        :write   (payload (ops/handle-write-form
                                           (assoc params :new-body "\"new\"")))}]
        (is (str/includes? (str (:error out)) "ambiguous") (str op))
        (is (str/includes? (str (:error out)) "ns form (line 1)") (str op))
        (is (str/includes? (str (:error out)) "var named ns (line 4)") (str op))
        (is (str/includes? (str (:error out)) "target-line") (str op))))
    (is (empty? @writes) "an ambiguous qn never writes")))

(deftest ns-var-line-finds-only-a-definition-named-ns
  (is (nil? (ns-docstring/ns-var-line source)))
  (is (= 4 (ns-docstring/ns-var-line ns-var-source)))
  (is (= 2 (ns-docstring/ns-var-line "(ns demo.core)\n(defn ns [x] x)\n")))
  (is (= 2 (ns-docstring/ns-var-line "(ns demo.core)\n(def ^:private ns 1)\n")))
  (is (nil? (ns-docstring/ns-var-line "(ns demo.core)\n(defn other [ns] ns)\n(def nsx 1)\n"))
      "a parameter named ns, or a longer name, is not the var")
  (is (nil? (ns-docstring/ns-var-line "(ns demo.core")) "unparseable source yields no guess"))

(deftest ns-var-line-ignores-def-prefixed-heads-that-define-no-var
  (is (nil? (ns-docstring/ns-var-line
             "(ns demo.core)\n(defmulti f identity)\n(defmethod ns :x [_] 1)\n"))
      "defmethod extends a multimethod, it defines no var named ns")
  (is (nil? (ns-docstring/ns-var-line "(ns demo.core)\n(default ns 1)\n"))
      "a call whose head merely starts with def is not a definition"))

(deftest ns-var-line-sees-every-way-a-var-named-ns-is-defined
  (is (= 2 (ns-docstring/ns-var-line "(ns demo.core)\n(declare ns)\n")))
  (is (= 2 (ns-docstring/ns-var-line "(ns demo.core)\n(declare other ns)\n")))
  (is (= 2 (ns-docstring/ns-var-line "(ns demo.core)\n(m/defn ns [x] x)\n"))
      "an aliased def-like head")
  (is (= 3 (ns-docstring/ns-var-line "(ns demo.core)\n\n#?(:clj (def ns 1))\n"))
      "a reader-conditional branch")
  (is (= 4 (ns-docstring/ns-var-line
            "(ns demo.core)\n\n#?(:cljs (def other 1)\n   :clj (defn ns [] 1))\n")))
  (is (= 2 (ns-docstring/ns-var-line "(ns demo.core)\n#?@(:clj [(def ns 1)])\n")))
  (is (= 2 (ns-docstring/ns-var-line "(ns demo.core)\n(defonce ns (atom nil))\n")))
  (is (nil? (ns-docstring/ns-var-line "(ns demo.core)\n(declare other)\n#?(:clj (def nsx 1))\n"))))

(deftest a-defmethod-on-ns-leaves-the-ns-form-addressable
  (let [text  "(ns demo.core\n  \"old\")\n(defmulti f identity)\n(defmethod ns :x [_] 1)\n"
        ports {:resolve-scoped (fn [_ _] "/scope/demo/core.clj")
               :resolve-any    (fn [_] "/scope/demo/core.clj")
               :read-source    (constantly text)
               :write-source   (fn [& _] {:write-mode :indexed})}]
    (binding [ops/*ns-form-ports* ports]
      (let [out (payload (ops/handle-read-form {:qn "demo.core/ns" :scope "isolated"}))]
        (is (nil? (:error out)))
        (is (= "old" (:docstring out)))))))

(deftest an-absolute-worktree-scope-resolves-its-own-ns-file
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                       "carto-wt-" (make-array java.nio.file.attribute.FileAttribute 0)))
        src  (java.io.File. root "src/demo/wt")
        file (java.io.File. src "core.clj")]
    (try
      (.mkdirs src)
      (spit file source)
      (let [resolve-scoped @#'ops/resolve-ns-scoped
            found (resolve-scoped "demo.wt.core" (.getAbsolutePath root))]
        (is (= (.getCanonicalPath file) (some-> found java.io.File. .getCanonicalPath))
            "an absolute scope is its own root, not a path under the hive root"))
      (finally
        (doseq [f (reverse (file-seq root))] (.delete ^java.io.File f))))))

(deftest a-scoped-miss-names-carto-auto-for-a-cold-scope
  (binding [ops/*ns-form-ports* {:resolve-scoped (fn [_ _] nil)
                                 :resolve-any    (fn [_] nil)
                                 :read-source    slurp
                                 :write-source   (fn [& _] {:write-mode :indexed})}]
    (let [out (payload (ops/handle-read-form {:qn "demo.core/ns" :scope "/cold/wt"}))]
      (is (str/includes? (str (:error out)) "carto auto scope=/cold/wt")))))
