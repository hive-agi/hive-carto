;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.ns-form-splice-test
  "D2: ns-edit never changes a byte outside the edited ns form. The edited form
   is spliced into the ORIGINAL bytes (`ns-form/edit-ns-form`), on the top-level
   route and beneath reader metadata alike, and only the new form's text takes
   the ns form's own line ending."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.carto-editing.ns-form :as ns-form]
            [hive-carto.cartography.handlers.structural :as structural]
            [hive-carto.test-support.law-property :as law]
            [hive-shape.validate :as validate]
            [hive-test.trifecta :refer [deftrifecta]]
            [rewrite-clj.zip :as z]))

(def ^:private request {:op :add-require :ns "c.d" :as "cd"})

(defn- tail-after-ns
  "Every byte of `source` after its first `(def`: the text outside the ns form."
  [source]
  (subs source (str/index-of source "(def")))

(def ^:private gen-ending (gen/elements ["\n" "\r\n" "\r"]))

(def ^:private gen-ns-source
  "[source ns-loc request]: an ns form (optionally beneath `^:m` metadata) whose
   lines end in one generated ending, followed by defs whose string literals hold
   generated CR/LF bytes and whose lines end in other generated endings."
  (gen/fmap
   (fn [[meta? ns-end tail-ends strs]]
     (let [ns-text (str "(ns g" ns-end "  (:require [a.b]))")
           source  (str (when meta? (str "^:m" ns-end)) ns-text (first tail-ends)
                        (str/join (map (fn [s e] (str "(def s " (pr-str s) ")" e)) strs (rest tail-ends))))
           ;; pr-str escapes CR/LF; put the RAW bytes inside the literals.
           source  (str/replace source "\\r" "\r")
           source  (str/replace source "\\n" "\n")]
       [source (ns-form/locate-ns-form source) request]))
   (gen/tuple gen/boolean gen-ending
              (gen/vector gen-ending 4)
              (gen/vector (gen/fmap str/join (gen/vector (gen/elements ["a" "\r" "\n" "\r\n"]) 1 4)) 3))))

(defn- line-endings
  "The set of line endings (\"\\r\\n\", \"\\r\", \"\\n\") `text` holds."
  [text]
  (loop [i 0 acc #{}]
    (if (>= i (count text))
      acc
      (let [c (.charAt ^String text i)]
        (cond
          (and (= c \return) (< (inc i) (count text)) (= \newline (.charAt ^String text (inc i))))
          (recur (+ i 2) (conj acc "\r\n"))
          (= c \return)  (recur (inc i) (conj acc "\r"))
          (= c \newline) (recur (inc i) (conj acc "\n"))
          :else          (recur (inc i) acc))))))

(defn- outside-bytes-law
  "Every byte outside the ns form is unchanged (the prefix before `(ns` and
   everything after the form's closing paren), the new ns form holds the added
   require, and it breaks lines only with the ending the original ns form used."
  [[source _ _] {:keys [new-content changed?]}]
  (let [ns-start (str/index-of source "(ns")
        ns-end   (first (line-endings (subs source ns-start (str/index-of source ")"))))
        tail     (subs source (inc (str/index-of source "))")))
        new-form (subs new-content ns-start (max ns-start (- (count new-content) (count tail))))]
    (and changed?
         (= (subs source 0 ns-start) (subs new-content 0 ns-start))
         (str/ends-with? new-content tail)
         (str/includes? new-form "[c.d :as cd]")
         (= (line-endings new-form) #{ns-end}))))

(defn- whole-file-lf
  "LOGIC mutant (round-4 behaviour): edit the LF text of the WHOLE file and
   turn every LF of the result into CRLF when the file held CRLF."
  [source _ns-loc req]
  (let [lf     (str/replace source "\r\n" "\n")
        loc    (ns-form/locate-ns-form lf)
        result (validate/ns-edit (assoc req :source (z/string loc)))
        out    (z/root-string (z/replace loc (z/node (z/of-string (:new-content result)))))]
    {:new-content (if (str/includes? source "\r\n") (str/replace out "\n" "\r\n") out)
     :changed?    true
     :reason      (:reason result)}))

(defn- unconverted-ns-text
  "LOGIC mutant: splice at the right offsets but leave the new ns form in LF."
  [source ns-loc req]
  (let [result (ns-form/edit-ns-form source ns-loc req)]
    (update result :new-content str/replace "\r\n" "\n")))

(deftrifecta edit-ns-form-splice ns-form/edit-ns-form
  {:golden-path "test/golden/hive-carto/ns-form-splice.edn"
   :apply? true
   :xf :new-content
   :cases (into {}
                (for [[k s] {:crlf-meta  "^:m\r\n(ns crlf4\r\n  (:require [a.b]))\r\n(def s \"a\nb\")\r\n"
                             :mixed-meta "^:meta\n(ns crlf3\r\n  (:require [a.b]))\n(def s \"a\nb\")\r\n"
                             :crlf-plain "(ns crlf2\r\n  (:require [a.b]))\r\n(def x \"line1\r\nline2\")\r\n"
                             :lf-plain   "(ns lf1\n  (:require [a.b]))\n\n(def x \"q\r\")\n"}]
                  [k [s (ns-form/locate-ns-form s) request]]))
   :property-type :law
   :gen gen-ns-source
   :pred outside-bytes-law
   :mutations [["whole-file-lf" whole-file-lf]
               ["unconverted-ns-text" unconverted-ns-text]]
   :assert (fn [] (is (law/law-holds? 100 gen-ns-source
                                      #(ns-form/edit-ns-form %1 %2 %3) outside-bytes-law)))})

(def ^:private fixture-dir
  (str (io/file (System/getProperty "java.io.tmpdir") "carto-ns-form-splice")))

(deftest ns-edit-keeps-bytes-outside-the-ns-form-witness
  (testing "D2: the three files of finding 2 through handle-ns-edit"
    (doseq [[n source] [["crlf4" "^:m\r\n(ns crlf4\r\n  (:require [a.b]))\r\n(def s \"a\nb\")\r\n"]
                        ["crlf3" "^:meta\n(ns crlf3\r\n  (:require [a.b]))\n(def s \"a\nb\")\r\n"]
                        ["crlf2" "(ns crlf2\r\n  (:require [a.b]))\r\n(def x \"line1\r\nline2\")\r\n"]]]
      (let [f (io/file fixture-dir (str n ".clj"))]
        (io/make-parents f)
        (spit f source)
        (let [reply (structural/handle-ns-edit {:file (.getPath f) :op "add-require" :ns "c.d" :as "cd"})
              after (slurp f)]
          (is (not (:isError reply)) (str n " " (:text reply)))
          (is (str/ends-with? after (tail-after-ns source)) n)
          (is (str/includes? after "[a.b]\r\n            [c.d :as cd]))") n)
          (is (= (str/index-of source "(ns") (str/index-of after "(ns")) n))))))
