(ns hive-carto.carto-editing.leading-comments-test
  (:require [clojure.test.check.generators :as gen]
            [hive-carto.carto-editing.leading-comments :as comments]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn- prune [{:keys [source deleted-lines new-content]}]
  (:new-content
   (comments/prune-attached source {:deleted-lines deleted-lines
                                    :new-content new-content})))

(def ^:private examples
  {:attached {:source "(ns demo)\n;; owned\n;; details\n(defn target [] 1)\n(defn kept [] 2)\n"
              :deleted-lines [4 4]
              :new-content "(ns demo)\n;; owned\n;; details\n(defn kept [] 2)\n"}
   :blank-separator {:source ";; section\n\n(defn target [] 1)\n"
                     :deleted-lines [3 3]
                     :new-content ";; section\n\n"}
   :section-heading {:source ";;; section\n(defn target [] 1)\n"
                     :deleted-lines [2 2]
                     :new-content ";;; section\n"}
   :indented {:source "  ;; uncertain\n(defn target [] 1)\n"
              :deleted-lines [2 2]
              :new-content "  ;; uncertain\n"}
   :modified-prefix {:source ";; owned\n(defn target [] 1)\n"
                     :deleted-lines [2 2]
                     :new-content ";; changed\n"}
   :nested {:source "(defn outer []\n;; uncertain\n  (inc 1))\n"
            :deleted-lines [3 3]
            :new-content "(defn outer []\n;; uncertain\n"}})

(deftrifecta attached-comment-pruning prune
  {:golden-path "test/golden/hive-carto/leading-comments.edn"
   :cases examples
   :gen (gen/elements (vec (vals examples)))
   :num-tests 20
   :pred (fn [out]
           (some #{out} ["(ns demo)\n(defn kept [] 2)\n"
                            ";; section\n\n"
                            ";;; section\n"
                            "  ;; uncertain\n"
                            ";; changed\n"
                            "(defn outer []\n;; uncertain\n"]))
   :mutations [["always-preserve" (fn [x] (:new-content x))]
               ["always-drop-prefix" (fn [_] "")]]})
