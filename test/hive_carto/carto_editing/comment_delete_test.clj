;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.carto-editing.comment-delete-test
  "The bounded comment delete plan: what it removes, and everything it refuses."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.carto-editing.comment-delete :as cd]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private source
  (str "(ns demo)\n"              ; 1
       "\n"                       ; 2
       ";;; ====\n"               ; 3
       ";;; Stale\n"              ; 4
       ";;; ====\n"               ; 5
       "\n"                       ; 6
       "(defn alive\n"            ; 7
       "  \"doc\n"                ; 8
       ";;; not a comment\"\n"    ; 9
       "  []\n"                   ; 10
       "  1) ; trailing\n"        ; 11
       "  ;; indented\n"))        ; 12

(def ^:private heading ";;; ====\n;;; Stale\n;;; ====")

(deftest a-shebang-line-is-not-a-comment
  (let [script "#!/usr/bin/env bb\n;;; stale\n(ns demo)\n"
        out    (cd/plan script {:start-line 1 :expected-text "#!/usr/bin/env bb"})]
    (is (= :comment/not-a-comment (:reason out)))
    (is (= 1 (:line out)))
    (is (= :comment/not-a-comment
           (:reason (cd/plan script {:start-line 1 :end-line 2
                                     :expected-text "#!/usr/bin/env bb\n;;; stale"}))))
    (is (= "#!/usr/bin/env bb\n(ns demo)\n"
           (:new-content (cd/plan script {:start-line 2 :expected-text ";;; stale"})))
        "a comment below the shebang is still removable")))

(deftest the-text-guard-tolerates-only-a-trailing-line-ending
  (let [crlf ";;; a\r\n;;; b\r\n(ns demo)\r\n"]
    (is (= "(ns demo)\r\n"
           (:new-content (cd/plan crlf {:start-line 1 :end-line 2
                                        :expected-text ";;; a\r\n;;; b\r\n"}))))
    (is (= :comment/guard-mismatch
           (:reason (cd/plan crlf {:start-line 1 :end-line 2
                                   :expected-text ";;; a\n;;; b"})))
        "an interior line ending that differs is still a mismatch")))

(defn- outcome
  [{:keys [source] :as request}]
  (let [planned (cd/plan source request)]
    (if (:error planned)
      {:refused (:reason planned)}
      {:removed     (:removed-lines planned)
       :new-content (:new-content planned)})))

(def ^:private cases
  {:by-text        {:source source :start-line 3 :end-line 5
                    :expected-text (str heading "\n")}
   :by-hash        {:source source :start-line 3 :end-line 5
                    :expected-hash (str "sha256:" (fg/content-hash heading))}
   :single-line    {:source source :start-line 4 :expected-text ";;; Stale"}
   :indented       {:source source :start-line 12 :end-line 12
                    :expected-text "  ;; indented"}
   :no-guard       {:source source :start-line 3 :end-line 5}
   :drifted        {:source source :start-line 3 :end-line 5
                    :expected-text ";;; ====\n;;; Other\n;;; ===="}
   :one-guard-wrong {:source source :start-line 3 :end-line 5
                     :expected-text heading :expected-hash "00ff"}
   :string-line    {:source source :start-line 9 :end-line 9
                    :expected-text ";;; not a comment\""}
   :trailing       {:source source :start-line 11 :end-line 11
                    :expected-text "  1) ; trailing"}
   :code           {:source source :start-line 7 :end-line 7
                    :expected-text "(defn alive"}
   :blank-inside   {:source source :start-line 3 :end-line 6
                    :expected-text (str heading "\n")}
   :out-of-range   {:source source :start-line 40 :end-line 41
                    :expected-text ";;; x"}
   :reversed       {:source source :start-line 5 :end-line 3
                    :expected-text heading}
   :too-large      {:source source :start-line 1 :end-line 300
                    :expected-text heading}
   :unparseable    {:source "(ns demo\n;;; x\n" :start-line 2 :end-line 2
                    :expected-text ";;; x"}})

(deftrifecta bounded-comment-delete outcome
  {:golden-path "test/golden/hive-carto/comment-delete.edn"
   :cases cases
   :gen (gen/elements (vec (vals cases)))
   :num-tests 30
   :pred (fn [out]
           (or (keyword? (:refused out))
               (and (pos-int? (:removed out))
                    (string? (:new-content out))
                    ;; Code is never touched by an accepted plan.
                    (str/includes? (:new-content out) "(defn alive"))))
   :mutations [["ignores-the-guard"
                (fn [{:keys [source start-line end-line] :as request}]
                  (outcome (assoc request
                                  :expected-hash nil
                                  :expected-text (or (cd/range-text source start-line
                                                                    (or end-line start-line))
                                                     "x"))))]
               ["deletes-any-line"
                (fn [{:keys [source start-line end-line]}]
                  (let [lines (str/split source #"\n" -1)
                        end   (or end-line start-line)]
                    {:removed     (max 1 (inc (- end start-line)))
                     :new-content (str/join "\n" (concat (take (dec start-line) lines)
                                                         (drop end lines)))}))]]})

(deftest an-accepted-plan-removes-exactly-the-range
  (let [planned (cd/plan source {:start-line 3 :end-line 5 :expected-text heading})]
    (is (= (str/replace source (str heading "\n") "") (:new-content planned)))
    (is (= heading (:text planned)))
    (is (= (fg/content-hash heading) (:hash planned)))
    (is (= 3 (:removed-lines planned)))))

(deftest a-refusal-says-what-the-file-holds-now
  (let [refused (cd/plan source {:start-line 3 :end-line 5 :expected-text ";;; gone"})]
    (is (= :comment/guard-mismatch (:reason refused)))
    (is (= heading (:actual-text refused)))
    (is (= (fg/content-hash heading) (:actual-hash refused)))
    (is (nil? (:new-content refused)))))

(defspec deleting-an-inserted-block-restores-the-file 60
  (prop/for-all [n   (gen/choose 1 6)
                 pos (gen/choose 1 3)]
    (let [base   ["(ns demo)" "(def a 1)" "(def b 2)"]
          block  (mapv #(str ";;; heading " %) (range n))
          lines  (vec (concat (take pos base) block (drop pos base)))
          text   (str (str/join "\n" lines) "\n")
          plan   (cd/plan text {:start-line    (inc pos)
                                :end-line      (+ pos n)
                                :expected-text (str/join "\n" block)})]
      (= (str (str/join "\n" base) "\n") (:new-content plan)))))
