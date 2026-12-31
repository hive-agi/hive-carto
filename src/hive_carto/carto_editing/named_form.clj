;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.named-form
  "Which form of a source DEFINES a name.

   An index row's `line:` is measured in the bytes that were indexed. A write
   that trusts it on other bytes replaces whatever stands there now, so the
   edit verbs ask this namespace instead, and it answers from the source alone.

   A form defines a name when it declares it (metadata, hints and unregistered
   def macros included), is the defmethod of that dispatch value, is the
   protocol member of that name, or is the record or type a constructor name
   (`->X`, `map->X`) comes from. A parameter, a call or a docstring word is a
   mention, never a definition.

   Two heads count only when no other form defines the name: a namespaced def
   (`t/deftest`) for the symbol after it, and a `declare` of that one name.

   A form whose second element is the name, under a head this namespace cannot
   read, is `:unknown`: only the row can vouch for it, and only while it
   describes these bytes (`row-describes-file?`)."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.bridges :as bridges]
            [hive-carto.cartography.scan.tags :as tags]
            [hive-dsl.result :as r]
            [hive-shape.parse.anchor :as anchor]
            [hive-shape.parse.forms :as pforms]
            [hive-shape.parse.tokens :as tokens]
            [malli.core :as m]
            [rewrite-clj.zip :as z]))

;; =============================================================================
;; Domain (pure)
;; =============================================================================

(def Form
  "One form of a source: 1-based inclusive span, exact text, the `:name` it
   declares (nil when it declares none) and whether another form holds it.
   `:rank` marks a form that defines its name only when no form without one,
   or of a lower one, does: 1 a namespaced def head, 2 a lone `declare`."
  [:map
   [:line pos-int?] [:col pos-int?] [:end-line pos-int?] [:end-col nat-int?]
   [:text :string] [:nested? :boolean]
   [:rank {:optional true} [:enum 1 2]]
   [:type {:optional true} [:maybe :keyword]]
   [:name {:optional true} [:maybe :string]]])

(def ^:private closed-heads
  "Form kinds that declare their own name and nothing this namespace does not
   already read; `:=>` declares only its typed name. Any other kind may be a
   macro that declares more."
  #{:ns :def :defn :defn- :defmacro :defmacro- :defonce :defmulti :defmethod
    :defprotocol :defprotocol-method :defrecord :deftype :definterface
    :definline :defstruct :deftest :deftest- :=>})

(defn- with-span
  [{:keys [line col body-str] :as form}]
  (let [lines (str/split body-str #"\n" -1)
        last* (count (peek lines))]
    (-> (select-keys form [:type :name :dispatch :line :anchors :rank])
        (assoc :col      (or col 1)
               :text     body-str
               :end-line (+ line (dec (count lines)))
               :end-col  (if (next lines) last* (+ (or col 1) (dec last*)))))))

(defn- starts-by? [{:keys [line col]} [l c]] (not (pos? (compare [line col] [l c]))))
(defn- ends-from? [{:keys [end-line end-col]} [l c]] (not (neg? (compare [end-line end-col] [l c]))))

(defn covers?
  "True when `form` spans the position `[line col]`. Pure."
  [form position]
  (and (starts-by? form position) (ends-from? form position)))

(defn- holds?
  "True when `outer` spans all of `inner` and is not `inner`."
  [outer inner]
  (and (not= (:text outer) (:text inner))
       (covers? outer [(:line inner) (:col inner)])
       (covers? outer [(:end-line inner) (:end-col inner)])))

(def ^:private quoting #{:quote :syntax-quote :uneval})

(defn- lists-within
  "Zipper locations of every list inside `text` that is code: nothing quoted,
   syntax-quoted or discarded is entered, nor is a location `closed?` holds for."
  [text closed?]
  (loop [todo [(z/of-string text {:track-position? true})] found []]
    (if-let [loc (peek todo)]
      (let [kids (when-not (or (quoting (z/tag loc)) (closed? loc))
                   (->> (z/down loc) (iterate z/right) (take-while some?)))]
        (recur (into (pop todo) kids)
               (cond-> found (= :list (z/tag loc)) (conj loc))))
      found)))

(defn- head-of [loc]
  (r/rescue nil (some-> (z/down loc) z/sexpr)))

(defn- second-of
  "The second element of the list at `loc` when it is a plain symbol, else nil."
  [loc]
  (let [nm (r/rescue nil (some-> loc z/down z/right z/sexpr))]
    (when (simple-symbol? nm) nm)))

(def ^:private no-definer
  "Names that start with `def` and define no symbol of their own."
  #"default.*|defer|defer[-!*].*|deferred.*|defmethod|.*\?")

(defn- aliased-def?
  "True for a namespaced head that defines the symbol after it (`t/deftest`)."
  [head]
  (and (qualified-symbol? head)
       (str/starts-with? (name head) "def")
       (not (re-matches no-definer (name head)))))

(defn- def-head? [loc]
  (let [head (head-of loc)]
    (and (symbol? head) (or (tokens/def-form? head) (aliased-def? head)))))

(defn- weakly-named
  "What the list at `loc` declares when only its shape says so, as
   {:type :name :rank}: the plain symbol after a namespaced def head, or the
   only name of a `declare`. Else nil."
  [loc]
  (let [head (head-of loc)]
    (when-let [nm (second-of loc)]
      (cond
        (aliased-def? head)
        {:type (keyword (name head)) :name (str nm) :rank 1}
        (and (= 'declare head) (nil? (some-> loc z/down z/right z/right)))
        {:type :declare :name (str nm) :rank 2}))))

(defn- within
  "The list at `loc` of the top-level form `top` as a definition: `declared`
   with its anchors and its span in the source."
  [namespace {:keys [line col text]} loc declared]
  (let [body-str (z/string loc)
        [l c]    (z/position loc)]
    (assoc (with-span (assoc declared
                             :body-str body-str
                             :anchors (pforms/form-anchors namespace declared)
                             :line (+ line (dec l))
                             :col (if (= 1 l) (+ col (dec c)) c)))
           :nested? (not= text body-str))))

(defn- definitions-within
  "The definitions inside `top`, a top-level form the outline names nothing in
   (a `let` around a `defn`)."
  [namespace top]
  (for [loc   (r/rescue [] (lists-within (:text top) (constantly false)))
        :let  [head (head-of loc)]
        :when (and (symbol? head) (tokens/def-form? head))
        :let  [declared (first (:forms (pforms/file-outline (z/string loc))))]
        :when (:name declared)]
    (assoc (within namespace top loc declared) :nested? true)))

(defn- wrapper?
  "True when `top` only holds other forms: a reader conditional, a `do`."
  [{:keys [text]}]
  (or (str/starts-with? text "#?")
      (boolean (some-> (re-find #"^\(\s*([^\s()]+)" text) second symbol tokens/descend-wrappers))))

(defn- weak-definitions
  "The definitions in `top` that only their shape tells (`weakly-named`). A
   definition is not entered: what stands in its body is a call."
  [namespace top]
  (when (re-find #"/def|\(\s*declare\s" (:text top))
    (for [loc   (r/rescue [] (lists-within (:text top) def-head?))
          :let  [declared (weakly-named loc)]
          :when declared]
      (within namespace top loc declared))))

(defn outline
  "`source` read as `{:tops [Form] :definitions [Form]}`: its top-level forms,
   and every form in it that declares a name. Empty for a source that does not
   parse. `source` is what the reader of its dialect sees
   (`hive-shape.nav.dialect/normalize`). Pure."
  [source]
  (let [{:keys [ns forms]} (r/rescue nil (pforms/file-outline source))
        spans    (mapv with-span (filter :body-str forms))
        tops     (into [] (comp (remove (fn [f] (some #(holds? % f) spans)))
                                (map #(assoc % :nested? false)))
                       spans)
        declared (into []
                       (comp (map (fn [{:keys [form anchors]}]
                                    (with-span (assoc form :anchors anchors))))
                             (map (fn [f] (assoc f :nested? (boolean (some #(holds? % f) tops))))))
                       (r/rescue [] (pforms/addressable-forms source)))
        silent?  (fn [t] (not-any? #(or (= (:text t) (:text %)) (holds? t %)) declared))]
    {:tops        tops
     :definitions (-> declared
                      (into (mapcat #(definitions-within ns %)) (filter silent? tops))
                      (into (mapcat #(weak-definitions ns %))
                            (filter #(or (wrapper? %) (silent? %)) tops)))}))

(defn- constructor-of
  "The record or type name a constructor name is generated from, with the
   kinds that generate it, or nil."
  [short-name]
  (condp #(when (str/starts-with? %2 %1) (subs %2 (count %1))) short-name
    "map->" :>> (fn [nm] [nm #{:defrecord}])
    "->"    :>> (fn [nm] [nm #{:defrecord :deftype}])
    nil))

(defn defines?
  "True when `definition` (of `outline`) defines `qn`, a possibly qualified
   name with an optional `::dispatch`. A defmethod answers only to a name that
   carries its dispatch value. Pure."
  [definition qn]
  (boolean
   (when-let [asked (some-> qn anchor/parse-anchor)]
     (let [[owner kinds] (constructor-of (anchor/anchor->short-name asked))]
       (or (and (some (:anchors definition #{}) [asked (anchor/unqualified-anchor asked)])
                (or (not= :defmethod (:type definition))
                    (some? (anchor/anchor->discriminator asked))))
           (and owner
                (= owner (:name definition))
                (contains? kinds (:type definition))))))))

(defn declares?
  "True when source text `text` holds a definition of `qn`. Pure."
  [text qn]
  (boolean (some #(defines? % qn) (:definitions (outline text)))))

(defn generates?
  "True when source text `text` holds a record or type that generates the
   constructor name `qn`. Pure."
  [text qn]
  (let [short-name (some-> qn anchor/parse-anchor anchor/anchor->short-name)]
    (boolean (some #(and (not= short-name (:name %)) (constructor-of (str short-name)) (defines? % qn))
                   (:definitions (outline text))))))

(defn- namesake?
  "True when `form` carries the short name of `qn`, whether or not it defines
   it: a defmethod of that multimethod, a schema of that function."
  [form qn]
  (= (some-> qn anchor/parse-anchor anchor/anchor->short-name)
     (or (:name form) ::unnamed)))

(defn- opaque?
  "True when `top` may declare the name of `qn` though its text does not tell:
   that name is its second element, and it holds no definition, or one of a
   kind that may declare more than its name. A `declare` of several names and a
   `defmethod` are read, not opaque."
  [{:keys [definitions]} top qn]
  (let [inside (filter #(or (= (:text top) (:text %)) (holds? top %)) definitions)
        loc    (r/rescue nil (z/of-string (:text top)))
        head   (head-of loc)]
    (and (= (some-> qn anchor/parse-anchor anchor/anchor->short-name)
            (some-> loc second-of str))
         (symbol? head)
         (not (#{"declare" "defmethod"} (name head)))
         (or (empty? inside)
             (boolean (some #(not (closed-heads (:type %))) inside))))))

(defn- verdict
  [status forms] {:status status :forms (vec forms)})

(defn- on-line
  "What stands on `line` when no form of `outlined` defines `qn`."
  [{:keys [tops] :as outlined} qn line]
  (let [here (filterv #(<= (:line %) line (:end-line %)) (when line tops))]
    (if (and (= 1 (count here)) (opaque? outlined (first here) qn))
      (verdict :unknown here)
      (verdict :other here))))

(defn- defining
  "The forms of `definitions` that define `qn`, of the lowest `:rank` only."
  [definitions qn]
  (let [ours (filterv #(defines? % qn) definitions)
        rank (reduce min 2 (map #(:rank % 0) ours))]
    (filterv #(= rank (:rank % 0)) ours)))

(defn locate
  "The form of `source` that defines `qn`; `line` is where an index row places
   it, or nil.

     {:status :defined   :forms [f]}      f defines qn, wherever it stands
     {:status :ambiguous :forms [f f..]}  several do and none, or more than
                                          one, starts on `line`
     {:status :unknown   :forms [f]}      none does; f, on `line`, may
     {:status :other     :forms [f..]}    none does, nor what is on `line`:
                                          those forms, else qn's namesakes

   Pure."
  [source qn line]
  (let [{:keys [definitions] :as outlined} (outline source)
        ours  (defining definitions qn)
        there (filterv #(= line (:line %)) ours)]
    (cond
      (= 1 (count ours))  (verdict :defined ours)
      (= 1 (count there)) (verdict :defined there)
      (seq ours)          (verdict :ambiguous ours)
      :else               (let [{:keys [forms] :as found} (on-line outlined qn line)]
                            (if (seq forms)
                              found
                              (verdict :other (filter #(namesake? % qn) definitions)))))))

(defn locate-at
  "`locate` for an edit INSIDE a form, at the position `[line col]` the caller
   chose: `:defined` when a form that defines `qn`, or carries its name (one
   defmethod of several), covers the position; `:unknown` when none does and
   the form there, which `row-line` lies in too, may; else `:other` with the
   top-level form there. Pure."
  [source qn row-line position]
  (let [{:keys [tops definitions] :as outlined} (outline source)
        ours?    (fn [f] (or (defines? f qn) (namesake? f qn)))
        covering (filterv #(and (ours? %) (covers? % position)) definitions)
        here     (filterv #(covers? % position) tops)]
    (cond
      (seq covering)           (verdict :defined covering)
      (some ours? definitions) (verdict :other here)
      (and row-line (some #(<= (:line %) row-line (:end-line %)) here))
      (on-line (assoc outlined :tops here) qn (first position))
      :else                    (verdict :other here))))

(defn- taken-out
  "The top-level forms of `source` that `remaining`, the source an edit would
   leave, no longer holds. Pure."
  [source remaining]
  (first (reduce (fn [[gone kept] {:keys [text] :as top}]
                   (if (pos? (kept text 0))
                     [gone (update kept text dec)]
                     [(conj gone top) kept]))
                 [[] (frequencies (map :text (:tops (outline remaining))))]
                 (:tops (outline source)))))

(defn- unnamed-verdict
  "nil when `text` is a top-level form of `source` that stands for `qn`; else
   the `locate` verdict. `by-line?` as in `removal-refusal`."
  [source qn text by-line?]
  (let [ours? (fn [f] (and (not (:nested? f)) (= text (:text f))
                           (or (defines? f qn) (and by-line? (namesake? f qn)))))]
    (when-not (some ours? (:definitions (outline source)))
      (locate source qn nil))))

(defn- top-level? [{:keys [status forms]}]
  (= [:defined false] [status (:nested? (first forms))]))

(defn removal-refusal
  "nil when an edit of `qn` takes exactly one top-level form that defines `qn`
   out of `source`; else a `locate` verdict, or `:neighbour` with the other
   forms it would take out.

   `:deleted` is the text the edit says it takes out and `:remaining`, when
   given, the source it would leave: the two can disagree on a line that holds
   several forms. With `:by-line?` the caller chose the form by its line, so
   carrying the name is enough (one defmethod of several). Pure."
  [source qn {:keys [deleted remaining by-line?]}]
  (let [text  (str/trim (str deleted))
        found (unnamed-verdict source qn text by-line?)
        gone  (if remaining
                (taken-out source remaining)
                (filter #(= text (:text %)) (:tops (outline source))))]
    (cond
      (top-level? found)             (verdict :neighbour gone)
      found                          found
      (not= [text] (map :text gone)) (verdict :neighbour (remove #(= text (:text %)) gone)))))

(defn first-line
  "The first line of `text`, cut at 100 characters. Pure."
  [text]
  (let [line (str (first (str/split-lines (str/triml (str text)))))]
    (if (> (count line) 100) (str (subs line 0 100) " …") line)))

(defn describe
  "`forms` as refusal text: the line and the first text line of each. Pure."
  [forms]
  (if (seq forms)
    (str/join "; " (map #(str "line " (:line %) " holds `" (first-line (:text %)) "`") forms))
    "no form stands there"))

(def ^:private row-reasons
  "What the stored hash of the indexed file says about an index row that does
   not fit the file (`row-state`)."
  {:changed   (str "the index was made from other bytes than this file holds now (another"
                   " checkout of the project, or the file before a change)")
   :same      (str "the hash stored for the indexed file is that of the bytes this file holds"
                   " now, so why the row does not fit is not known")
   :not-known (str "no hash is stored for the indexed file, so whether it changed after it was"
                   " indexed is not known")})

(def ^:private advice
  "What a caller can do about a refusal, by verdict status."
  {:neighbour   "Put the forms on lines of their own first."
   :unreachable (str "write-form replaces it by name; raw-splice with :file and a line range"
                     " can take it out.")
   :defined     "Edit the form around it."})

(defn refusal
  "The refusal text of an `op` that would touch a form of `file` not known to
   define `qn`: names the file, and the line and text of what stands there.
   `:row` is the `row-state` of the index row the write came from, when it came
   from one. Pure."
  [op qn file {:keys [status forms row]}]
  (str op " refused (data-safety): "
       (case status
         :defined     (str "qn '" qn "' is not a top-level form of its own in " file ": "
                           (describe forms) " inside another form")
         :neighbour   (str "it would not take out just the form that defines '" qn "' in " file
                           (when (seq forms) (str ", but also or instead: " (describe forms))))
         :unreachable (str "'" qn "' stands in " file " (" (describe forms) "), and this call"
                           " cannot reach a form with that head by name")
         :ambiguous   (str "qn '" qn "' is defined " (count forms) " times in " file ": "
                           (describe forms))
         :unknown     (str "cannot tell whether the form in " file " defines '" qn "' ("
                           (describe forms) ")")
         (str "no form known to define '" qn "' is in " file "; " (describe forms)))
       (when-let [reason (and (#{:unknown :other} status) (row-reasons row))]
         (str "; " reason))
       ". Nothing was written. "
       (advice status (str "Rescan the checkout (`carto sync`), or read the file and address"
                           " the form by :file + :target-line."))))

(defn stale-hint
  "Why an index row of `qn` answers nothing in `file`: `line` is where it places
   the form, `text` what is on that line, `verdict` what `locate` says, `row`
   the row's `row-state`. Pure."
  [qn file {:keys [line form-text verdict row]}]
  (str "the index row for " qn " places it at line " line " of " file
       ", and that line holds `" (first-line form-text) "`; "
       (case (:status verdict)
         :ambiguous (str "the file defines the name " (count (:forms verdict)) " times: "
                         (describe (:forms verdict)))
         :unknown   (str "whether that form defines the name cannot be told, and " (row-reasons row))
         (str "no form of the file is known to define the name, and " (row-reasons row)))
       ". Nothing was resolved. Rescan this checkout (`carto scan :directory <root>`) and"
       " pass its scope, or address the form by :file."))

;; =============================================================================
;; Boundary
;; =============================================================================

(defn row-state
  "What the per-file hash stored for the file of index row `entry` says about
   `file`: `:same` bytes, `:changed`, or `:not-known` when either hash is
   missing (a scan stores none for a file with an unnamed form). nil without a
   row."
  [entry file]
  (when entry
    (r/rescue :not-known
      (let [indexed (tags/entry-file-path entry)
            now     (bridges/file-content-hash file)
            stored  (when (and indexed now)
                      (->> (bridges/query-memory
                            ["carto" tags/perfile-hash-tag (tags/file-path-tag indexed)]
                            (:project-id entry) :limit 10)
                           (filter #(= indexed (tags/entry-file-path %)))
                           (map tags/entry-sha)
                           (remove str/blank?)))]
        (cond
          (empty? stored)         :not-known
          (some #(= now %) stored) :same
          :else                   :changed)))))

(defn row-describes-file?
  "True when index row `entry` was indexed from the bytes `file` holds."
  [entry file]
  (= :same (row-state entry file)))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(def Located
  "What `locate`, `locate-at` and `removal-refusal` answer."
  [:map
   [:status [:enum :defined :ambiguous :unknown :other :neighbour]]
   [:forms [:vector Form]]])

(def RowState
  "What `row-state` answers."
  [:maybe [:enum :same :changed :not-known]])

(m/=> outline [:=> [:cat :string] [:map [:tops [:vector Form]] [:definitions [:vector Form]]]])
(m/=> defines? [:=> [:cat :map [:maybe :string]] :boolean])
(m/=> declares? [:=> [:cat :string [:maybe :string]] :boolean])
(m/=> locate [:=> [:cat :string :string [:maybe :int]] Located])
(m/=> locate-at [:=> [:cat :string :string [:maybe :int] [:tuple :int :int]] Located])
(m/=> row-describes-file? [:=> [:cat [:maybe :map] [:maybe :string]] :boolean])
