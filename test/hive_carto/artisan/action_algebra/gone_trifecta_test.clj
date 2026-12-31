(ns hive-carto.artisan.action-algebra.gone-trifecta-test
  "Trifecta for the boot-reconcile filter `commit/gone?`: a snapshot or owed
   path is judged gone only when it is ABSOLUTE and missing. A relative path
   is never gone, since it would resolve against user.dir, not its scope."
  (:require [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [hive-carto.artisan.action-algebra.commit]
            [hive-test.trifecta :refer [deftrifecta]]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def gone?
  "The private subject, re-bound so the trifecta can call it."
  @#'hive-carto.artisan.action-algebra.commit/gone?)

(def ^:private gen-relative-path
  (gen/fmap #(str/join "/" (map (fn [n] (str "seg-" n)) %))
            (gen/vector gen/nat 1 4)))

(deftrifecta gone-trifecta
  #'hive-carto.artisan.action-algebra.gone-trifecta-test/gone?
  {:golden-path "test/golden/action-algebra/gone.edn"
   :cases       {:absolute-existing-dir "/"
                 :absolute-missing      "/nonexistent-carto-worktree/src/a.clj"
                 :relative-missing      "nonexistent-carto-worktree/src/a.clj"
                 :relative-dot          "./nonexistent-x.clj"}
   ;; A relative path is never gone, whatever it names.
   :gen         gen-relative-path
   :pred        false?
   :num-tests   200
   :mutations   [["always-false" (constantly false)]
                 ["missing-is-gone" (fn [f] (not (.exists (java.io.File. (str f)))))]
                 ["absolute-is-gone" (fn [f] (.isAbsolute (java.io.File. (str f))))]]})
