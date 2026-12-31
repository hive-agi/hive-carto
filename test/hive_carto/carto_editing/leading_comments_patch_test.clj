(ns hive-carto.carto-editing.leading-comments-patch-test
  (:require [clojure.test.check.generators :as gen]
            [hive-carto.cartography.handlers.refactor-tx :as tx]
            [hive-carto.carto-editing.patch-apply :as apply]
            [hive-dsl.result :as r]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private source
  "(ns comment.example)\n;; owned by target\n(defn target [] 1)\n(defn retained [] 2)\n")

(defn- delete-with-option [{:keys [with-leading-comments?]}]
  (let [file (doto (java.io.File/createTempFile "attached-comment-" ".clj")
               .deleteOnExit)
        _ (spit file source)
        p ((deref #'tx/spec->patch)
           {:op :delete-form :qn "comment.example/target"
            :file (.getAbsolutePath file)
            :with-leading-comments? with-leading-comments?} 0)
        result (apply/execute-op! p)
        content (slurp file)]
    {:ok? (r/ok? result)
     :content content
     :flag (:with-leading-comments? p)}))

(deftrifecta opt-in-delete-form delete-with-option
  {:golden-path "test/golden/hive-carto/leading-comments-patch.edn"
   :cases {:on {:with-leading-comments? true}
           :off {:with-leading-comments? false}}
   :gen (gen/elements [{:with-leading-comments? true}
                       {:with-leading-comments? false}])
   :num-tests 12
   :pred (fn [{:keys [ok? content flag]}]
           (and ok?
                (= (boolean flag) (not (.contains ^String content ";; owned by target")))
                (.contains ^String content "(defn retained [] 2)")))
   :mutations [["ignores-option" (fn [_] {:ok? true :content source :flag true})]
               ["erases-file" (fn [_] {:ok? true :content "" :flag true})]]})
