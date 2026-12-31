(ns hive-carto.cartography.handlers.read-file-handler-trifecta-test
  "Exercise the public handler with a foreign indexed row and injected adapters."
  (:require [clojure.data.json :as json]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.handlers.read-file :as handler]
            [hive-carto.carto-editing.read-file :as rf]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn handler-foreign-contract
  "Use a real Rust source and a stub index port; keep the handler's routing live."
  [{:keys [explicit? region? raw? deleted?]}]
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                       "carto-indexed-rust" (make-array java.nio.file.attribute.FileAttribute 0)))
        src (doto (java.io.File. dir "src") (.mkdirs))
        file (java.io.File. src "lib.rs")
        path (.getAbsolutePath file)
        text "// keep this comment\nfn important() {}\n"
        entry {:id "rust-1" :project-id "foreign-project"
               :tags ["carto" "ns:rust.lib" "qn:rust.lib/important"
                      "form:function" "vis:public" "line:2"]}
        calls (atom [])
        ports {:file-scope (fn [owned-file]
                             (assert (= path owned-file))
                             "foreign-project")
               :resolve-scope #(or % "server-cwd")
               :tier-for-path #(when (.endsWith ^String % ".rs") :foreign)
               :raw-source rf/raw-source
               :read-file (fn [{:keys [file scope mode region] :as request}]
                            (swap! calls conj request)
                            (if (= mode :raw)
                              (rf/raw-source file region)
                              (rf/build-read-file
                               {:file file :scope scope :mode mode :ns "rust.lib"
                                :forms [entry] :region region
                                :file-missing? (not (.exists (java.io.File. file)))})))}]
    (try
      (spit (java.io.File. dir ".hive-project.edn") "{:project-id \"foreign-project\"}")
      (spit file text)
      (when deleted? (.delete file))
      (let [response (handler/handle-read-file
                      (cond-> {:file path :mode (if raw? "raw" "auto")}
                        explicit? (assoc :scope "chosen")
                        region? (assoc :start-line "2" :end-line "2"))
                      ports)
            payload (json/read-str (:text response) :key-fn keyword)
            request (first @calls)]
        {:scope (:scope payload)
         :requested-scope (:scope request)
         :explicit? explicit?
         :mode (:mode payload)
         :form-count (:form-count payload)
         :forms (mapv :qn (:forms payload))
         :relations? (contains? payload :relations)
         :region (:region payload)
         :text (:text payload)
         :line-count (:line-count payload)
         :file-missing? (:file-missing? payload)
         :error? (contains? payload :error)})
      (finally
        (.delete file)
        (.delete (java.io.File. dir ".hive-project.edn"))
        (.delete src)
        (.delete dir)))))

(deftrifecta handler-indexed-foreign-contract
  hive-carto.cartography.handlers.read-file-handler-trifecta-test/handler-foreign-contract
  {:golden-path "test/golden/hive-carto/read-file-handler-foreign.edn"
   :cases {:inferred {:explicit? false :region? false :raw? false :deleted? false}
           :explicit {:explicit? true :region? false :raw? false :deleted? false}
           :region {:explicit? false :region? true :raw? false :deleted? false}
           :raw {:explicit? false :region? false :raw? true :deleted? false}
           :deleted {:explicit? false :region? false :raw? false :deleted? true}}
   :gen (gen/elements [{:explicit? false :region? false :raw? false :deleted? false}
                       {:explicit? true :region? false :raw? false :deleted? false}
                       {:explicit? false :region? true :raw? false :deleted? false}
                       {:explicit? false :region? false :raw? true :deleted? false}
                       {:explicit? false :region? false :raw? false :deleted? true}])
   :pred (fn [result]
           (and (= (if (:explicit? result) "chosen" "foreign-project")
                   (:requested-scope result))
                (if (= "raw" (:mode result))
                  (and (false? (:relations? result))
                       (= "// keep this comment\nfn important() {}\n" (:text result)))
                  (and (= ["rust.lib/important"] (:forms result))
                       (:relations? result)
                       (if (:file-missing? result)
                         (nil? (:text result))
                         (= (if (:region result)
                              "fn important() {}"
                              "// keep this comment\nfn important() {}\n")
                            (:text result)))))))
   :num-tests 30
   :mutations [["handler-skips-scope-inference"
                (fn [_] {:requested-scope "server-cwd" :mode "auto"})]
               ["handler-skips-source-attachment"
                (fn [_] {:requested-scope "foreign-project" :mode "auto"
                         :forms ["rust.lib/important"] :relations? true})]]})
