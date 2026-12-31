(ns hive-carto.carto-editing.ns-docstring
  "Address a namespace's `ns` form, and its docstring, by the qn `<ns>/ns`.

   The ns form is not an indexed definition, so read-form / write-form could
   not reach it by qn and a docstring edit meant retyping the whole form (which
   the ns-spec-loss guard then had to police). This namespace is the pure
   half of that reach: it recognises the qn, locates the first top-level ns
   form in a source string, reads its docstring, and plans a write that
   changes ONLY the docstring (comments, attr-map and :require specs inside the
   ns form are untouched, because the edit replaces one rewrite-clj node).

   Effects (file resolution, the write itself) stay in the form-ops handlers."
  (:require [clojure.string :as str]
            [rewrite-clj.node :as n]
            [rewrite-clj.parser :as p]
            [rewrite-clj.zip :as z]))

(def ^:private ns-suffix "/ns")

(defn ns-ref
  "The namespace name a qn like `my.ns/ns` addresses, or nil.

   Only the exact `<ns>/ns` shape counts; a dispatch-qualified qn, a qn with a
   second slash or a blank namespace part is not an ns-form reference."
  [qn]
  (when (and (string? qn) (str/ends-with? qn ns-suffix))
    (let [ns-name (subs qn 0 (- (count qn) (count ns-suffix)))]
      (when (and (not (str/blank? ns-name))
                 (not (str/includes? ns-name "/"))
                 (not (str/includes? ns-name "::")))
        ns-name))))

(defn docstring-literal?
  "True when `body` is a string literal (starts with a double quote), i.e. a
   request to replace only the docstring rather than the whole ns form."
  [body]
  (and (string? body) (str/starts-with? (str/triml body) "\"")))

(defn- newline-count [^String s]
  (count (filter #{\newline} s)))

(def ^:private zip-opts {:track-position? true})

(defn- ns-loc?
  "True for a zipper location holding a list whose head is the symbol `ns`."
  [loc]
  (boolean (and loc
                (z/list? loc)
                (some-> loc z/down z/string (= "ns")))))

(defn- locate
  "Zipper location of the first top-level ns form in `source`, or nil when
   there is none or the source does not parse."
  [source]
  (try
    (loop [loc (z/of-string source zip-opts)]
      (cond
        (nil? loc)    nil
        (ns-loc? loc) loc
        :else         (recur (z/right loc))))
    (catch Exception _ nil)))

(defn- slots
  "{:name-loc :doc-loc} inside the ns list at `loc`: the namespace name and
   the docstring that directly follows it, when present."
  [loc]
  (let [name-loc (some-> loc z/down z/right)
        next-loc (some-> name-loc z/right)]
    {:name-loc name-loc
     :doc-loc  (when (and next-loc
                          (str/starts-with? (z/string next-loc) "\""))
                 next-loc)}))

(defn describe
  "What read-form reports for the ns form of `source`, or nil when it has none.

   -> {:ns-name str :line int :end-line int :form-str str :docstring str-or-nil}"
  [source]
  (when-let [loc (locate source)]
    (let [form-str          (z/string loc)
          {:keys [name-loc doc-loc]} (slots loc)
          [line _]          (z/position loc)]
      {:ns-name   (some-> name-loc z/sexpr str)
       :line      line
       :end-line  (+ line (newline-count form-str))
       :form-str  form-str
       :docstring (some-> doc-loc z/sexpr)})))

(def ^:private non-defining-heads
  "Heads that start with `def` yet define no var named by their first
   argument: `defmethod` extends an existing multimethod, the rest are words."
  #{"defmethod" "default" "defer"})

(defn- defines-ns-var?
  "True when the list at `loc` defines a var named `ns`: a def-like head,
   aliased or not (`def`, `defn`, `m/defn`, any other `def...` macro), whose
   name is `ns`, or a `declare` that lists it."
  [loc]
  (boolean
   (when (and (z/list? loc) (not (ns-loc? loc)))
     (let [head-name (some-> loc z/down z/string (str/split #"/") last)
           args      (->> (some-> loc z/down z/right)
                          (iterate z/right)
                          (take-while some?))
           named-ns? (fn [arg]
                       (= 'ns (try (z/sexpr arg)
                                   (catch Exception _unreadable-name nil))))]
       (cond
         (nil? head-name)        false
         (= "declare" head-name) (some named-ns? args)
         :else                   (and (str/starts-with? head-name "def")
                                      (not (contains? non-defining-heads head-name))
                                      (some-> (first args) named-ns?)))))))

(defn- definition-sites
  "The locations at or under top-level `loc` that can hold a definition: the
   form itself, or each branch of a reader conditional (the elements of a
   branch vector, for the splicing form)."
  [loc]
  (if (and (= :reader-macro (z/tag loc))
           (contains? #{"?" "?@"} (some-> loc z/down z/string)))
    (->> (some-> loc z/down z/right z/down z/right)
         (iterate #(some-> % z/right z/right))
         (take-while some?)
         (mapcat (fn [branch]
                   (if (z/vector? branch)
                     (->> (z/down branch) (iterate z/right) (take-while some?))
                     [branch]))))
    [loc]))

(defn ns-var-line
  "1-based line of a top-level definition of a var NAMED `ns` (see
   `defines-ns-var?`; a reader-conditional branch counts), or nil. Such a var
   has the same qn, `<ns>/ns`, as the namespace's ns form."
  [source]
  (try
    (loop [loc (z/of-string source zip-opts)]
      (when loc
        (if-let [site (first (filter defines-ns-var? (definition-sites loc)))]
          (first (z/position site))
          (recur (z/right loc)))))
    (catch Exception _unparseable-source nil)))

(defn target
  "What the qn `<ns>/ns` resolves to in `source`: the ns-form target map, or
   {:error msg} when the file ALSO defines a var named `ns`. The qn then names
   two forms, and guessing would edit the wrong one, so it is refused with
   both lines and the positional route that reaches either."
  [ns-name file source described]
  (if-let [var-line (ns-var-line source)]
    {:error (str ns-name "/ns is ambiguous in " file ": it names both the ns form "
                 "(line " (:line described) ") and a var named ns (line " var-line
                 "). Address either one positionally: write-form with file and "
                 "target-line (no qn), or read-file with start-line/end-line.")}
    {:ns-name ns-name :file file :source source :described described}))

(defn- parse-literal
  "The string-literal node `literal` denotes, or {:error msg}."
  [literal]
  (try
    (let [text (str/trim (str literal))
          node (p/parse-string text)]
      (if (and (str/starts-with? text "\"")
               (= text (n/string node))
               (string? (n/sexpr node)))
        node
        {:error "The docstring must be exactly ONE string literal, e.g. \"Does X.\""}))
    (catch Exception e
      {:error (str "The docstring is not a readable string literal: " (ex-message e))})))

(defn with-docstring
  "Plan a docstring-only change of the ns form in `source`.

   `literal` is the new docstring as a Clojure string literal. An existing
   docstring is replaced in place; when the form has none the literal is
   inserted directly after the namespace name (before any attr-map).

   -> {:line int :end-line int :new-content str} | {:error msg}
   :new-content is the WHOLE file, so every byte outside the docstring is
   preserved."
  [source literal]
  (if-let [loc (locate source)]
    (let [doc-node (parse-literal literal)]
      (if (:error doc-node)
        doc-node
        (let [{:keys [name-loc doc-loc]} (slots loc)
              [line _] (z/position loc)]
          (if-not name-loc
            {:error "The ns form has no namespace name to attach a docstring to."}
            (let [edited (if doc-loc
                           (z/replace doc-loc doc-node)
                           (z/insert-right name-loc doc-node))]
              {:line        line
               :end-line    (+ line (newline-count (z/string loc)))
               :new-content (z/root-string edited)})))))
    {:error "No ns form found in the file."}))

(defn plan-write
  "Plan a write-form against the ns form of `source`.

   A `new-body` that is a string literal edits only the docstring and answers
   {:mode :docstring :line :end-line :new-content}. Anything else is a
   replacement of the WHOLE ns form and answers {:mode :form :line :end-line}
   - the handler splices it and runs the ns-spec-loss guard on that path.

   -> map above | {:error msg}"
  [source new-body]
  (cond
    (str/blank? new-body)
    {:error "Provide 'new-body' - a string literal (docstring only) or a whole ns form."}

    (docstring-literal? new-body)
    (let [planned (with-docstring source new-body)]
      (if (:error planned)
        planned
        (assoc planned :mode :docstring)))

    :else
    (if-let [{:keys [line end-line]} (describe source)]
      {:mode :form :line line :end-line end-line}
      {:error "No ns form found in the file."})))
