(ns hive-carto.cartography.handlers.form-ops-create-scope-test
  "Scoped creation uses the same canonical path for the guard, patch and index."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-dsl.result :as r]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn created [params]
  (let [calls (atom [])
        root (:scope params)
        expected (.getCanonicalPath (io/file root (or (:path params) (:file params))))]
    (binding [form-ops/*create-file-apply*
              (fn [p _] (swap! calls conj [:patch p]) (r/ok {:ops-executed 1}))
              form-ops/*create-file-index*
              (fn [event] (swap! calls conj [:index event]) {:ok? true})]
      (let [answer (json/read-str (:text (form-ops/handle-create-file params)) :key-fn keyword)]
        {:ok? (:ok? answer)
         :path (:path answer)
         :expected expected
         :indexed-file (get-in (second @calls) [1 :file])
         :patch-file (get-in (first @calls) [1 :file])
         :calls (mapv first @calls)}))))

(deftrifecta scoped-create-file created
  {:golden-path "test/golden/hive-carto/scoped-create-file.edn"
   :cases {:relative {:scope (System/getProperty "java.io.tmpdir")
                      :path "scoped-new-file.clj" :content "(ns scoped-new-file)"}
           :alias {:scope (System/getProperty "java.io.tmpdir")
                   :file "scoped-new-file-alias.clj" :content "(ns scoped-new-file-alias)"}}
   :gen (gen/fmap (fn [n] {:scope (System/getProperty "java.io.tmpdir")
                            :path (str "scoped-file-" n ".clj")
                            :content "(ns scoped-file)"})
                   gen/nat)
   :num-tests 20
   :pred (fn [{:keys [ok? path expected indexed-file patch-file calls]}]
           (and ok? (= expected path indexed-file patch-file)
                (= [:patch :index] calls)))
   :mutations [["no-index" (fn [_] {:ok? true :calls [:patch]})]
               ["cwd-path" (fn [p] {:ok? true :path (:path p)})]]})
