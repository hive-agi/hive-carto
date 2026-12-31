(ns hive-carto.cartography.scan.dependency-semantics-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.adapters :as adapters]
            [hive-carto.cartography.scan.dependency-semantics :as sut]
            [hive-test.sandbox :as sb]
            [hive-cache.core :as hcache]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]])
  (:import [java.io FileOutputStream]
           [java.util.jar JarEntry JarOutputStream]))

(defn- write-jar!
  [file entries]
  (with-open [out (JarOutputStream. (FileOutputStream. file))]
    (doseq [[entry-name source] entries]
      (.putNextEntry out (JarEntry. entry-name))
      (.write out (.getBytes ^String source "UTF-8"))
      (.closeEntry out))))

(deftest config-projects-all-clj-kondo-call-semantics
  (let [entries (sut/config->entries
                 "/tmp/vendor/config.edn"
                 {:lint-as {'reagent.core/with-let 'clojure.core/let}
                  :hooks {:analyze-call
                          {'day8.re-frame.tracing/defn-traced
                           'day8.re-frame.tracing/defn-traced}
                          :macroexpand
                          {'vendor.dsl/route 'vendor.hooks/route}}
                  :config-in-call {'re-frame.core/reg-event-fx
                                   {:linters {:unresolved-symbol {:level :off}}}}})]
    (is (= #{"reagent.core/with-let"
             "day8.re-frame.tracing/defn-traced"
             "vendor.dsl/route"
             "re-frame.core/reg-event-fx"}
           (set (keys entries))))
    (is (every? #(some #{"source:semantic"} (:tags %)) (vals entries)))
    (is (= "(dependency-call reagent.core/with-let\n  {:source :clj-kondo/lint-as\n   :semantics clojure.core/let})"
           (get-in entries ["reagent.core/with-let" :content])))))

(deftest project-discovers-imports-and-local-overrides
  (let [dir (java.nio.file.Files/createTempDirectory
             "carto-dependency-semantics"
             (make-array java.nio.file.attribute.FileAttribute 0))
        root (.toFile dir)
        imports (java.io.File. root ".clj-kondo/imports/vendor/lib")
        local (java.io.File. root ".clj-kondo/config.edn")]
    (try
      (.mkdirs imports)
      (.mkdirs (.getParentFile local))
      (spit (java.io.File. imports "config.edn")
            "{:lint-as {vendor.dsl/route clojure.core/defn}}")
      (spit local
            "{:lint-as {vendor.dsl/route clojure.core/defmacro
                        reagent.core/with-let clojure.core/let}}")
      (let [entries (sut/project->entries (.getAbsolutePath root))]
        (testing "local config wins over imported config"
          (is (str/includes? (get-in entries ["vendor.dsl/route" :content])
                             "clojure.core/defmacro")))
        (is (contains? entries "reagent.core/with-let")))
      (finally
        (doseq [^java.io.File f (reverse (file-seq root))]
          (.delete f))))))

(deftest incremental-scan-embeds-dependency-qnames
  (sb/with-sandbox
    [s {"src/consumer/core.cljs" "(ns consumer.core)\n(defn app [] :ok)\n"
        ".clj-kondo/config.edn"
        "{:lint-as {reagent.core/with-let clojure.core/let
                    re-frame.core/reg-event-fx clj-kondo.lint-as/def-catch-all}}"}
     {:prefix "carto-dependency-scan"}]
    (let [entries* (atom [])
          source   ((:file s) "src/consumer/core.cljs")
          ports    {:lsp-data-fn (fn [_] {:call-graph [] :var-defs []})
                    :remap-fn (fn [_ _ _] identity)
                    :outline-provider
                    (adapters/->StructuralOutlineProvider @#'scan/get-outline)
                    :embed-fn (fn [entries _]
                                (swap! entries* into (keys entries))
                                {})
                    :edge-writer-fn (fn [_ _] 0)
                    :snippet-resolver-fn (fn [_ _] {})}]
      (with-redefs [scan/sync-source-paths! (fn [& _] nil)]
        (scan/scan-files! {:scope (:dir s) :files [source] :ports ports}))
      (is (some #{"reagent.core/with-let"} @entries*))
      (is (some #{"re-frame.core/reg-event-fx"} @entries*))
      (is (some #{"consumer.core/app"} @entries*)))))

(deftest dependency-jars-contribute-exact-macro-bodies
  (let [dir (java.nio.file.Files/createTempDirectory
             "carto-dependency-jar"
             (make-array java.nio.file.attribute.FileAttribute 0))
        root (.toFile dir)
        jar  (java.io.File. root "vendor.jar")
        macro-source (str "(ns vendor.dsl)\n"
                          "(defmacro route [path & body]\n"
                          "  `(register-route ~path (fn [] ~@body)))\n"
                          "(defn helper [] :not-a-macro)\n")]
    (try
      (write-jar! jar {"vendor/dsl.clj" macro-source})
      (let [entries (sut/classpath->macro-entries
                     "/definitely/not/the/project" [(.getAbsolutePath jar)])]
        (is (= #{"vendor.dsl/route"} (set (keys entries))))
        (is (= "(defmacro route [path & body]\n  `(register-route ~path (fn [] ~@body)))"
               (get-in entries ["vendor.dsl/route" :content])))
        (is (some #{"archive-entry:vendor/dsl.clj"}
                  (get-in entries ["vendor.dsl/route" :tags]))))
      (finally
        (doseq [^java.io.File f (reverse (file-seq root))]
          (.delete f))))))

(def ^:private slot-samples
  [[nil [1 2]]
   [{} [1 2]]
   [{:stamp [1 2] :entries {}} [1 2]]
   [{:stamp [1 2] :entries {"a/m" {:content "x"}}} [1 2]]
   [{:stamp [1 2] :entries {"a/m" {:content "x"}}} [1 3]]
   [{:stamp [9 2] :entries {"a/m" {:content "x"}}} [1 2]]
   [[:not :a :slot] [1 2]]])

(deftrifecta fresh-entries-trifecta
  hive-carto.cartography.scan.dependency-semantics/fresh-entries
  {:golden-path "test/golden/cartography/scan/dependency-semantics-fresh-entries.edn"
   :apply?      true
   :cases       (into {} (map-indexed (fn [i s] [(str "slot-" i) s])) slot-samples)
   :gen         (gen/elements slot-samples)
   :pred        #(or (nil? %) (map? %))
   :num-tests   50
   :mutations   [["ignore-stamp" (fn [slot _] (when (map? slot) (:entries slot)))]
                 ["empty-is-miss" (fn [slot stamp]
                                    (when (and (map? slot) (= stamp (:stamp slot))
                                               (seq (:entries slot)))
                                      (:entries slot)))]]})

(deftest macro-cache-is-bounded-and-replaces-an-edited-file
  (let [dir   (java.nio.file.Files/createTempDirectory
               "carto-dependency-cache"
               (make-array java.nio.file.attribute.FileAttribute 0))
        root  (.toFile dir)
        cache (hcache/bounded-cache {:max-entries 2})
        files (mapv #(java.io.File. root (str "f" % ".clj")) (range 3))
        calls (atom 0)
        entry (fn [v] (fn [] (swap! calls inc) {"x/m" {:content v}}))]
    (try
      (doseq [^java.io.File f files] (spit f "(ns x)"))
      (testing "a second read of an unchanged file is answered from the cache"
        (sut/cached-entries-in cache (first files) (entry "a"))
        (is (= {"x/m" {:content "a"}}
               (sut/cached-entries-in cache (first files) (entry "b"))))
        (is (= 1 @calls)))
      (testing "an edited file replaces its own slot instead of adding one"
        (spit (first files) "(ns x)\n(defmacro m [])\n")
        (is (= {"x/m" {:content "c"}}
               (sut/cached-entries-in cache (first files) (entry "c"))))
        (is (= 1 (count @cache))))
      (testing "the cache never holds more files than its bound"
        (doseq [f files] (sut/cached-entries-in cache f (entry "d")))
        (is (<= (count @cache) 2)))
      (finally
        (doseq [^java.io.File f (reverse (file-seq root))]
          (.delete f))))))

(def ^:private classpath-slot-samples
  [["abc" ["a.jar" "b.jar"]]
   ["abc" []]
   [nil ["a.jar"]]
   [nil []]
   ["abc" nil]
   ["abc" '("a.jar")]
   [:not-a-hash ["a.jar"]]])

(deftrifecta classpath-slot-trifecta
  hive-carto.cartography.scan.dependency-semantics/classpath-slot
  {:golden-path "test/golden/cartography/scan/dependency-semantics-classpath-slot.edn"
   :apply?      true
   :cases       (into {} (map-indexed (fn [i s] [(str "cp-" i) s])) classpath-slot-samples)
   :gen         (gen/elements classpath-slot-samples)
   :pred        #(or (nil? %) (and (string? (:stamp %)) (seq (:entries %))))
   :num-tests   50
   :mutations   [["cache-failures" (fn [stamp cp] (when (string? stamp) {:stamp stamp :entries (vec cp)}))]
                 ["cache-unstamped" (fn [stamp cp] (when (seq cp) {:stamp stamp :entries (vec cp)}))]]})

(deftest classpath-cache-keys-on-deps-edn-content
  (let [dir   (java.nio.file.Files/createTempDirectory
               "carto-dependency-classpath"
               (make-array java.nio.file.attribute.FileAttribute 0))
        root  (.toFile dir)
        deps  (java.io.File. root "deps.edn")
        cache (hcache/bounded-cache {:max-entries 2})
        calls (atom 0)
        resolver (fn [cp] (fn [] (swap! calls inc) cp))]
    (try
      (spit deps "{:deps {}}")
      (testing "the stamp is the deps.edn content hash, nil without deps.edn"
        (is (= 64 (count (sut/deps-stamp root))))
        (is (nil? (sut/deps-stamp (java.io.File. root "nope")))))
      (testing "an unchanged deps.edn is answered without re-resolving"
        (is (= ["a.jar"] (sut/cached-classpath-in cache root (resolver ["a.jar"]))))
        (is (= ["a.jar"] (sut/cached-classpath-in cache root (resolver ["b.jar"]))))
        (is (= 1 @calls)))
      (testing "touching deps.edn without changing content still hits"
        (.setLastModified deps (+ 5000 (.lastModified deps)))
        (sut/cached-classpath-in cache root (resolver ["b.jar"]))
        (is (= 1 @calls)))
      (testing "an edited deps.edn re-resolves and replaces its own slot"
        (spit deps "{:deps {foo/bar {:mvn/version \"1\"}}}")
        (is (= ["c.jar"] (sut/cached-classpath-in cache root (resolver ["c.jar"]))))
        (is (= 2 @calls))
        (is (= 1 (count @cache))))
      (testing "a failed (empty) resolution is not cached, so it is retried"
        (spit deps "{:deps {broken/dep {:mvn/version \"0\"}}}")
        (sut/cached-classpath-in cache root (resolver []))
        (sut/cached-classpath-in cache root (resolver []))
        (is (= 4 @calls)))
      (finally
        (doseq [^java.io.File f (reverse (file-seq root))]
          (.delete f))))))

(def ^:private prefilter-samples
  ["(ns a)\n(defmacro m [] 1)"
   "(ns a)\n(clojure.core/defmacro m [] 1)"
   "(ns a)\n( defmacro m [] 1)"
   "(ns a)\n(core/defmacro\nm [] 1)"
   "(ns a)\n;; use defmacro sparingly\n(defn f [] 1)"
   "(ns a)\n(defn f [] :defmacro)"
   "(ns a)\n(defmacro-ish x)"
   "(ns a)\n(defmacros x)"
   "(ns a)\n(defn f [] 1)"
   ""
   nil])

(deftrifecta may-define-macro-trifecta
  hive-carto.cartography.scan.dependency-semantics/may-define-macro?
  {:golden-path "test/golden/cartography/scan/dependency-semantics-may-define-macro.edn"
   :apply?      true
   :cases       (into {} (map-indexed (fn [i s] [(str "src-" i) [s]])) prefilter-samples)
   :gen         (gen/fmap vector (gen/elements prefilter-samples))
   :pred        boolean?
   :num-tests   50
   :mutations   [["substring-only" (fn [s] (boolean (and (string? s) (str/includes? s "defmacro"))))]
                 ["unqualified-only" (fn [s] (boolean (and (string? s) (re-find #"\(defmacro\s" s))))]]})

(def ^:private prune-samples
  [[[] 2]
   [[["a" 1]] 2]
   [[["a" 1] ["b" 2] ["c" 3]] 2]
   [[["a" 3] ["b" 1] ["c" 2] ["d" 4]] 1]
   [[["b" 5] ["a" 5] ["c" 5]] 1]
   [[["a" 1] ["b" 2]] 0]])

(deftrifecta slots-to-prune-trifecta
  hive-carto.cartography.scan.dependency-semantics/slots-to-prune
  {:golden-path "test/golden/cartography/scan/dependency-semantics-slots-to-prune.edn"
   :apply?      true
   :cases       (into {} (map-indexed (fn [i s] [(str "prune-" i) s])) prune-samples)
   :gen         (gen/elements prune-samples)
   :pred        set?
   :num-tests   50
   :mutations   [["newest-first" (fn [slots n]
                                   (let [excess (- (count slots) n)]
                                     (if (pos? excess)
                                       (set (map first (take excess (reverse (sort-by (juxt second first) slots)))))
                                       #{})))]
                 ["off-by-one" (fn [slots n]
                                 (set (map first (take (max 0 (- (count slots) n -1))
                                                       (sort-by (juxt second first) slots)))))]]})

(deftest run-bounded-keeps-order-isolates-failures-and-honours-deadline
  (let [far (+ (System/nanoTime) (* 10 1000000000))]
    (testing "results come back in input order whatever the pool size"
      (is (= (mapv inc (range 50)) (sut/run-bounded 7 far inc (range 50))))
      (is (= [] (sut/run-bounded 4 far inc []))))
    (testing "a throwing item answers ::failed without sinking its siblings"
      (is (= [1 ::sut/failed 3]
             (sut/run-bounded 2 far #(if (= 2 %) (throw (ex-info "boom" {})) %) [1 2 3]))))
    (testing "work past the deadline answers ::timeout and the call returns promptly"
      (let [t0  (System/nanoTime)
            out (sut/run-bounded 2 (+ t0 (* 200 1000000))
                                 #(if (= :slow %) (do (Thread/sleep 5000) :late) %)
                                 [:a :slow :b])]
        (is (= [:a ::sut/timeout :b] out))
        (is (< (- (System/nanoTime) t0) (* 2000 1000000)))))))

(deftest parallel-outline-matches-sequential-and-persists-jar-slots
  (let [dir  (java.nio.file.Files/createTempDirectory
              "carto-dependency-parallel"
              (make-array java.nio.file.attribute.FileAttribute 0))
        root (.toFile dir)
        disk (java.io.File. root "slots")
        jars (mapv (fn [i] (java.io.File. root (str "v" i ".jar"))) (range 6))
        src  (fn [i body] (str "(ns vendor.dsl)\n(defmacro m [] " body ")\n(defmacro only" i " [] :x)\n"))]
    (try
      (doseq [i (range 6)]
        (write-jar! (jars i) {"vendor/dsl.clj" (src i (str ":jar" i))
                              "vendor/plain.clj" "(ns vendor.plain)\n;; no defmacro here\n(defn f [] 1)"}))
      (let [cp   (mapv #(.getAbsolutePath ^java.io.File %) jars)
            seq1 (sut/classpath->macro-entries "/not/the/project" cp
                                               {:cache (hcache/bounded-cache {:max-entries 64})
                                                :pool-size 1 :disk-dir nil})
            par  (sut/classpath->macro-entries "/not/the/project" cp
                                               {:cache (hcache/bounded-cache {:max-entries 64})
                                                :pool-size 8 :disk-dir disk})]
        (testing "a wide pool answers exactly what one worker answers"
          (is (= seq1 par))
          (is (= 7 (count par))))
        (testing "the earliest classpath entry owns a duplicate qn"
          (is (= "(defmacro m [] :jar0)" (get-in par ["vendor.dsl/m" :content]))))
        (testing "each jar persisted one disk slot, which a cold cache replays"
          (is (= 6 (count (filter #(.endsWith (.getName ^java.io.File %) ".edn") (.listFiles disk)))))
          (is (= (get-in par ["vendor.dsl/only3" :content])
                 (get-in (sut/read-disk-slot disk (jars 3)) ["vendor.dsl/only3" :content])))
          (is (= par (sut/classpath->macro-entries "/not/the/project" cp
                                                   {:cache (hcache/bounded-cache {:max-entries 64})
                                                    :pool-size 8 :disk-dir disk}))))
        (testing "a rebuilt jar (new size/mtime) misses its old slot"
          (write-jar! (jars 3) {"vendor/dsl.clj" (src 3 ":rebuilt-with-longer-body")})
          (.setLastModified ^java.io.File (jars 3) (+ 10000 (.lastModified ^java.io.File (jars 3))))
          (is (nil? (sut/read-disk-slot disk (jars 3))))))
      (finally
        (doseq [^java.io.File f (reverse (file-seq root))]
          (.delete f))))))
