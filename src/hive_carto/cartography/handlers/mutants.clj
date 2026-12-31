;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.mutants
  "Boundary for `carto mutants`: resolve the target file, read its text
   through an ISourceReader port, and answer the pure mutant core's report.
   Read-only: no file is written and no mutant is applied.

   Params:
     :file | :ns        absolute source path, or a namespace resolved to one
     :scope             project scope the ns is resolved under
     :qn                limit to one top-level form
     :operators         operator names: a vector, a JSON-array string (how an
                        MCP array arrives) or a comma string; all when absent
     :limit             max mutants (default 200)

   Ports ({:reader ISourceReader :resolver INsResolver}) are a separate
   argument, never read from the wire params."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.handlers.multi.op :as op]
            [hive-carto.cartography.handlers.resolve-support :as resolve-support]
            [hive-carto.cartography.mutants.core :as mc]
            [hive-carto.cartography.mutants.operators :as ops]
            [hive-shape.fs.ops :as file-ops]
            [hive-dsl.result :as r]))

(defprotocol ISourceReader
  (read-source [this file]
    "Text of the source `file`, or nil when it cannot be read."))

(defprotocol INsResolver
  (ns-file [this ns-name scope]
    "Absolute source path of namespace `ns-name` under `scope`, or nil."))

(defrecord DiskSourceReader []
  ISourceReader
  (read-source [_ file]
    (let [f (io/file file)]
      (when (.isFile f) (slurp f)))))

(defrecord ScopeNsResolver []
  INsResolver
  (ns-file [_ ns-name scope]
    (or (some->> (config/resolve-scope-or-pwd scope)
                 config/scope->project-dir
                 (file-ops/resolve-ns-to-file ns-name))
        (resolve-support/ns-file-any ns-name))))

(def default-limit
  "Mutants answered when :limit is absent."
  200)

(defn- coerce-limit
  [limit]
  (cond (integer? limit) limit
        (and (string? limit) (re-matches #"\d+" limit)) (parse-long limit)
        :else default-limit))

(def ^:private accepted-shapes
  "The tail of every :mutants/bad-operators message: what to send instead."
  (str "Send operator names as a JSON or EDN array ([\"flip-comparison\"]), "
       "a comma-separated string (\"flip-comparison,return-nil\"), "
       "or a list of strings or keywords."))

(defn- bad-operators
  "The :mutants/bad-operators error whose message is `problem` followed by
   the accepted shapes."
  [problem]
  (r/err :mutants/bad-operators {:message (str problem " " accepted-shapes)}))

(defn- array-end
  "Index just past the bracket that closes the array opening `text` at 0, or
   nil when it never closes. Brackets inside strings, and an escaped
   character (in a string, or an EDN character literal), do not count."
  [^String text]
  (loop [i 0 depth 0 in-str? false]
    (when (< i (count text))
      (let [c (.charAt text i)]
        (cond
          (= c \\)                  (recur (+ i 2) depth in-str?)
          (= c \")                  (recur (inc i) depth (not in-str?))
          in-str?                   (recur (inc i) depth true)
          (#{\[ \( \{} c)           (recur (inc i) (inc depth) false)
          (and (#{\] \) \}} c)
               (= 1 depth))         (inc i)
          (#{\] \) \}} c)           (recur (inc i) (dec depth) false)
          :else                     (recur (inc i) depth false))))))

(defn- array-names
  "Result of the elements of the array source `text` (JSON or EDN, read
   through the shared `op/decode-text` chain). Text after the closing
   bracket is refused, never ignored."
  [text]
  (let [end  (array-end text)
        tail (when end (str/trim (subs text end)))
        read (when end (op/decode-text (subs text 0 end)))]
    (cond
      (seq tail)                    (bad-operators (str ":operators has text after the array: "
                                                        (pr-str tail) "."))
      (sequential? (:ok read))      (r/ok (seq (:ok read)))
      :else                         (bad-operators (str ":operators " (pr-str text)
                                                        " could not be read as an array.")))))

(defn- operator-names
  "Result of the raw name seq the wire value `operators` carries: nil when
   absent; array source text (the shape an MCP array arrives in) read by
   `array-names`; any other string split on commas and whitespace; a keyword
   or symbol as one name; a sequential collection or set as is."
  [operators]
  (cond
    (nil? operators)             (r/ok nil)
    (string? operators)          (let [text (str/trim operators)]
                                   (if (str/starts-with? text "[")
                                     (array-names text)
                                     (r/ok (remove str/blank? (str/split text #"[\s,]+")))))
    (or (keyword? operators)
        (symbol? operators))     (r/ok [operators])
    (or (sequential? operators)
        (set? operators))        (r/ok (seq operators))
    :else                        (bad-operators (str ":operators must be operator names, got "
                                                     (pr-str operators) "."))))

(defn- name-token
  "The text of one operator name as the caller sent it: a string trimmed, a
   keyword or symbol printed (`:ops/flip-comparison`)."
  [n]
  (if (string? n) (str/trim n) (str n)))

(defn- token-operator
  "The operator keyword a name token denotes: a leading colon dropped and a
   namespace ignored, so \"ops/flip-comparison\" is :flip-comparison."
  [token]
  (let [bare (str/replace token #"^:" "")]
    (keyword (subs bare (inc (or (str/last-index-of bare "/") -1))))))

(defn normalize-operators
  "Result of the operator keywords the wire value `operators` names, checked
   against `registry` (default `ops/registry`), each named once in the order
   given; nil when absent or empty, meaning every operator.

   Accepts a vector, list or set of strings, keywords or symbols; JSON or EDN
   array text (an MCP array arrives as JSON text); and a comma- or
   space-separated string. A leading colon and a namespace on a name are
   dropped (\"ops/flip-comparison\" is :flip-comparison).

   An unknown name is (r/err :mutants/unknown-operator {:unknown [token ...]
   :known [kw ...]}), :unknown holding each offending token exactly as sent
   and the message listing the valid names. A value that is not a list of
   names, unreadable array text, or text after the array is
   :mutants/bad-operators, whose message names the accepted shapes. Pure."
  ([operators] (normalize-operators ops/registry operators))
  ([registry operators]
   (r/let-ok [names (operator-names operators)]
     (let [bad (remove (some-fn string? keyword? symbol?) names)]
       (if (seq bad)
         (bad-operators (str ":operators holds values that are not names, got "
                             (pr-str (vec bad)) "."))
         (let [tokens  (remove str/blank? (map name-token names))
               unknown (vec (distinct (remove (comp registry token-operator) tokens)))
               wanted  (vec (distinct (map token-operator tokens)))
               known   (vec (sort (keys registry)))]
           (cond
             (seq unknown) (r/err :mutants/unknown-operator
                                  {:message (str "Unknown mutation operator(s): "
                                                 (str/join ", " (map pr-str unknown))
                                                 ". Valid: " (str/join ", " (map name known)))
                                   :unknown unknown
                                   :known   known})
             (seq wanted)  (r/ok wanted)
             :else         (r/ok nil))))))))

(defn- target-file
  "Result of the source path the params name: :file, else :ns resolved
   through `resolver`."
  [resolver {:keys [file ns scope]}]
  (let [file (not-empty (some-> file str))
        ns   (not-empty (some-> ns str))]
    (cond
      file       (r/ok file)
      (nil? ns)  (r/err :mutants/no-target
                        {:message "Provide :file (absolute source path) or :ns (namespace name)"})
      :else      (if-let [f (ns-file resolver ns scope)]
                   (r/ok f)
                   (r/err :mutants/unresolved-ns
                          {:message (str "Could not resolve :ns " ns " to a source file"
                                         (when scope (str " under scope " scope)))})))))

(defn- source-text
  "Result of the text of `file` read through `reader`: :mutants/read-failed
   when the port throws, :mutants/unreadable when it answers nil."
  [reader file]
  (r/let-ok [text (r/try-effect* :mutants/read-failed (read-source reader file))]
    (if text
      (r/ok text)
      (r/err :mutants/unreadable {:message (str "Could not read " file)}))))

(defn- generate
  "Result of the mutant vector of the analyzed source under the wire `params`.
   :operators is normalised (and unknown names refused) by
   `normalize-operators` before the core runs."
  [file analysis {:keys [qn operators]}]
  (r/let-ok [chosen (normalize-operators operators)]
    (mc/mutants analysis {:file      file
                          :qn        (some-> qn str not-empty)
                          :operators chosen})))

(defn- present
  "The answer map for one file's mutants, cut to the params' :limit."
  [file analysis ms {:keys [limit]}]
  (assoc (mc/report ms (coerce-limit limit))
         :file      file
         :ns        (:ns analysis)
         :operators (vec (keys ops/registry))))

(defn collect-mutants
  "Result of {:count :total :truncated? :by-operator :mutants :file :ns
   :operators} for the wire `params`, reading the file through
   `(:reader ports)` and resolving :ns through `(:resolver ports)`. The
   source is parsed once. Ports never come from `params`. Writes nothing."
  [{:keys [reader resolver]} params]
  (r/let-ok [file     (target-file resolver params)
             text     (source-text reader file)
             analysis (mc/analyze-source text)
             ms       (generate file analysis params)]
    (r/ok (present file analysis ms params))))

(defn default-ports
  "The production ports: disk reader and carto scope ns resolver."
  []
  {:reader (->DiskSourceReader) :resolver (->ScopeNsResolver)})

(defn handle-mutants
  "Structural mutants of one source file, answered as a text result of
   {:command \"mutants\" :count :total :truncated? :by-operator :mutants :file
   :ns :operators}. The one-arity form is the verb and uses `default-ports`. An error answer
   carries :reason (the Result's error keyword) and, for an unknown operator,
   :unknown and :known. Read-only."
  ([params] (handle-mutants (default-ports) params))
  ([ports params]
   (let [res (collect-mutants ports params)]
     (if (r/ok? res)
       (common/text-result (assoc (:ok res) :command "mutants"))
       (common/error-result (or (:message res) (str (:error res)))
                            (merge {:reason (:error res)} (select-keys res [:unknown :known])))))))
