(ns hive-carto.cartography.form-qn
  "Pure semantic form-name parsing. A dispatch suffix is a balanced Clojure
   form, not a whitespace-free token; boundaries share this Result gate."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-shape.parse.anchor :as anchor]
            [rewrite-clj.parser :as rparser]
            [rewrite-clj.node :as rnode]
            [hive-shape.parse.forms :as shape-forms]))

(def ^:private trivia-tags
  "rewrite-clj node tags that are layout or comments, never a form."
  #{:whitespace :newline :comma :comment})

(defn- invalid [input reason message]
  (r/err {:type :carto/invalid-qn :reason reason :input input
          :message message}))

(def ^:private test-decl-qn
  "A Zig test declaration's qn, as the Zig tier names it: `module/test \"title\"`
   for a string-named test, `module/test ident` for a decltest. It is the only
   qn shape whose name holds whitespace. Group 1 is the module, group 2 the
   string literal or identifier after `test`."
  #"([^\s/\"]+)/test\s+(\"(?:[^\"\\]|\\.)*\"|[A-Za-z_][A-Za-z0-9_]*)")

(defn test-decl
  "The canonical spelling of a Zig test-declaration qn (exactly one space
   after `test`), or nil when `text` is not one. Pure."
  [text]
  (when (string? text)
    (when-let [[_ module title] (re-matches test-decl-qn (str/trim text))]
      (str module "/test " title))))

(defn parse
  "Validate decoded semantic qn. The base follows hive-shape's anchor grammar;
   the optional ::dispatch is exactly one balanced rewrite-clj form.

   A Zig test declaration (`module/test \"adds two\"`, `module/test total`,
   see `test-decl`) is the one qn whose name holds whitespace. It is accepted
   whole, in its canonical spelling, BEFORE the `::` split, so a test title
   that contains `::` is never read as a dispatch suffix."
  ([input] (parse input {}))
  ([input {:keys [allow-short?]}]
   (if-let [zig-test (test-decl input)]
     (r/ok zig-test)
     (if-not (string? input)
       (invalid input :not-string
                (str "Invalid qn: expected a string in ns/name shape, got "
                     (if (nil? input) "nil" (.getName (class input)))))
       (let [text (str/trim input)
             marker (.indexOf ^String text "::")
             base (if (neg? marker) text (subs text 0 marker))
             suffix (when-not (neg? marker) (subs text (+ marker 2)))
             parsed (anchor/parse-anchor base)
             ns-part (anchor/anchor->ns parsed)
             valid-base? (and parsed (if ns-part
                                       (not (str/includes? ns-part "/"))
                                       allow-short?))
             shape-message (str "Invalid qn: expected ns/name with exactly one '/' before "
                                "an optional ::dispatch suffix"
                                (when allow-short? ", or a slash-free short anchor")
                                "; got " (pr-str text))]
         (cond
           (str/blank? text) (invalid input :blank "Invalid qn: expected a non-blank ns/name")
           (some #(Character/isWhitespace ^char %) base)
           (invalid input :whitespace "Invalid qn: whitespace is allowed only around, not inside, an ns/name")
           (not valid-base?) (invalid input :shape shape-message)
           (str/blank? suffix) (if (some? suffix)
                                 (invalid input :blank-dispatch (str "Invalid qn: ::dispatch suffix must not be blank; got " (pr-str text)))
                                 (r/ok text))
           :else
           (let [slashed-symbol? (and (str/includes? suffix "/")
                                      (not-any? #(or (Character/isWhitespace ^char %)
                                                     (contains? #{\( \) \[ \] \{ \} \" \; \,} %)) suffix)
                                      (let [a (anchor/parse-anchor suffix)]
                                        (and (anchor/anchor->ns a)
                                             (not (str/includes? (anchor/anchor->ns a) "/"))
                                             (= suffix (anchor/anchor->string a)))))]
             (if slashed-symbol?
               (r/ok text)
               (try
                 (let [nodes (->> (:children (rparser/parse-string-all suffix))
                                  (remove #(contains? trivia-tags (rnode/tag %))))]
                   (if (= 1 (count nodes))
                     (r/ok text)
                     (invalid input :dispatch (str "Invalid qn: ::dispatch must be one balanced value; got " (pr-str suffix)))))
                 (catch Exception _
                   (invalid input :dispatch (str "Invalid qn: ::dispatch must be one balanced value; got " (pr-str suffix)))))))))))))

(defn top-level-spans
  "Collect the span of every top-level node of `source`, in file order: a
   vector of {:line :col :end-line :end-col}, 1-based, as rewrite-clj
   positions them. Whitespace, newlines, commas and comments are not nodes.
   A wrapper is ONE node: a reader conditional, a #_ discard, a metadata-
   prefixed form and a (comment ...) block each span their whole extent, so
   a form inside one of them starts at no top-level node.

   Pure. nil when the source does not parse (the parser's throw is rescued
   into that nil): an unparsed file has no known top level, never an empty
   one."
  [source]
  (r/rescue nil
    (into []
          (comp (remove #(contains? trivia-tags (rnode/tag %)))
                (map (fn [node]
                       (let [{:keys [row col end-row end-col]} (meta node)]
                         {:line row :col col :end-line end-row :end-col end-col}))))
          (:children (rparser/parse-string-all source)))))

(defn- addressable
  "The entries an anchor may resolve to: a reference is never an insertion
   target."
  [forms]
  (into [] (remove #(= :reference (get-in % [:form :address-style]))) forms))

(defn- match-entries
  "The entries `address` (a parsed Anchor) names, by hive-shape's preference:
   the source-local short candidate first, then the exact qualified one.
   Always a vector, empty when nothing matches."
  [entries address]
  (or (some (fn [candidate]
              (not-empty (filterv #(contains? (:anchors %) candidate) entries)))
            (distinct [(anchor/unqualified-anchor address) address]))
      []))

(defn- file-ns
  "The namespace the file declares (its ns form's name), or nil."
  [entries]
  (some #(when (= :ns (get-in % [:form :type])) (get-in % [:form :name])) entries))

(defn- spellings
  "`entry`'s anchors as strings, best first: qualified by the file's own
   namespace, then by any other namespace, then short; shorter before
   longer. Only spellings `parse` accepts, so each one can be fed straight
   back as an anchor."
  [entries entry]
  (let [own  (file-ns entries)
        rank (fn [text]
               (let [ns-part (anchor/anchor->ns (anchor/parse-anchor text))]
                 (cond (and own (= own ns-part)) 0
                       ns-part                   1
                       :else                     2)))]
    (->> (:anchors entry)
         (map anchor/anchor->string)
         (filter #(r/ok? (parse % {:allow-short? true})))
         (sort-by (fn [text] [(rank text) (count text) text])))))

(defn- unique-spelling
  "The best spelling that, fed back through the resolver's own matching,
   names `entry` and no other entry; nil when none does."
  [entries entry]
  (some #(when (= [entry] (match-entries entries (anchor/parse-anchor %))) %)
        (spellings entries entry)))

(defn- starts-at?
  [span {:keys [line col]}]
  (and (= line (:line span)) (= col (:col span))))

(defn- top-level?
  "True when `form` IS a top-level node: its start equals the start of one of
   `spans`. A protocol member (:member?) never is, wherever it starts."
  [spans form]
  (and (not (:member? form))
       (boolean (some #(starts-at? % form) spans))))

(defn- enclosing-span
  "The top-level span that contains `form`'s start, or nil."
  [spans {:keys [line col]}]
  (let [at-or-before? (fn [[l1 c1] [l2 c2]] (or (< l1 l2) (and (= l1 l2) (<= c1 c2))))]
    (some #(when (and (at-or-before? [(:line %) (:col %)] [line col])
                      (at-or-before? [line col] [(:end-line %) (:end-col %)]))
             %)
          spans)))

(defn- span-anchor
  "The unique spelling of the addressable form that IS top-level `span`, or
   nil when no form there has one."
  [entries span]
  (some (fn [entry]
          (when (and (not (get-in entry [:form :member?]))
                     (starts-at? span (:form entry)))
            (unique-spelling entries entry)))
        entries))

(defn- dispatch-spelling
  "For a defmethod entry: its own-namespace, dispatch-qualified spelling
   (`ns/run::dispatch`), or nil."
  [entries entry]
  (when (= :defmethod (get-in entry [:form :type]))
    (first (filter #(str/includes? % "::") (spellings entries entry)))))

(defn top-level-qns
  "Map of [line col] -> qn string for every top-level form of the Clojure
   `source` that has one: a defmethod's dispatch-qualified spelling
   (`ns/run::dispatch`, the qn the scan indexes), else the form's unique
   anchor, qualified by the file's own namespace when it declares one. Forms
   without one (e.g. `comment`, a form inside a reader conditional) are
   absent. Pure."
  [source]
  (let [entries (shape-forms/addressable-forms source)]
    (into {}
          (keep (fn [span]
                  (let [entry (some #(when (and (not (get-in % [:form :member?]))
                                                (starts-at? span (:form %)))
                                       %)
                                    entries)
                        qn    (when entry
                                (or (dispatch-spelling entries entry)
                                    (unique-spelling entries entry)))]
                    (when qn [[(:line span) (:col span)] qn]))))
          (top-level-spans source))))

(defn- not-top-level
  "Refusal for an anchor that resolved to a NESTED form: a protocol member,
   or a form inside a reader conditional, a (comment ...) block or any other
   wrapper. Splicing at its lines would land the new form INSIDE the wrapper
   (where a reader conditional can drop it entirely), so nothing is guessed.
   The refusal names the enclosing top-level form (its anchor when it has a
   unique one, always its lines) and the re-addressed requests that land
   outside it: next to the enclosing form itself, or, when it has no anchor,
   next to its nearest addressable top-level neighbours."
  [entries spans input form]
  (let [span        (enclosing-span spans form)
        named       (when span (span-anchor entries span))
        at          (when span (.indexOf ^java.util.List spans span))
        previous    (when (and span (not named))
                      (some #(span-anchor entries %) (rseq (subvec spans 0 at))))
        following   (when (and span (not named))
                      (some #(span-anchor entries %) (subvec spans (inc at))))
        suggestions (if named
                      [{:after named} {:before named}]
                      (cond-> []
                        previous  (conj {:after previous})
                        following (conj {:before following})))
        readdress   (str/join " or " (map (fn [s] (let [[k v] (first s)] (str k " " (pr-str v))))
                                          suggestions))]
    (r/err (cond-> {:type    :carto/anchor-not-top-level
                    :anchor  input
                    :line    (:line form)
                    :message (str "insert-form anchor " (pr-str input) " names the form at line "
                                  (:line form) ", which is not a top-level form"
                                  (cond
                                    named (str ": it is nested inside " named " (lines "
                                               (:line span) "-" (:end-line span) ")")
                                    span  (str ": it is nested inside the unnamed top-level form"
                                               " at lines " (:line span) "-" (:end-line span)
                                               " (a reader conditional, a (comment ...) block"
                                               " or another wrapper)"))
                                  ". insert-form places only top-level forms"
                                  (when (seq suggestions)
                                    (str "; re-address it: " readdress))
                                  ".")}
             span              (assoc :enclosing {:line     (:line span)
                                                  :end-line (:end-line span)
                                                  :anchor   named})
             (seq suggestions) (assoc :suggestions suggestions)))))

(defn- shared-spelling
  "For an entry with NO unique spelling (an exact duplicate): its spelling
   that names the fewest entries, best first among equals."
  [entries entry]
  (first (sort-by #(count (match-entries entries (anchor/parse-anchor %)))
                  (spellings entries entry))))

(defn- ambiguous
  "Refusal for an anchor that names several forms (decision D3).

   :candidates lists, in file order, every matched form that HAS a unique
   spelling, as {:anchor :line}: the spelling is qualified by the file's
   namespace when it can be and carries THAT form's own discriminator (its
   dispatch value, or its type when only the type tells it apart, as in
   sample.scene/draw::square vs sample.scene/defmulti:draw). Fed back as the
   anchor it resolves to exactly that form, never to an ambiguity again.

   Forms that share every spelling (duplicate defs, or dispatch values
   hive-shape reads as one) have no unique spelling: they are listed under
   :duplicates as {:anchor shared-spelling :lines [...]}, and the message
   says so instead of offering a spelling that cannot work."
  [entries input matches]
  (let [described  (mapv (fn [entry] {:entry entry :anchor (unique-spelling entries entry)})
                         matches)
        candidates (into [] (keep (fn [{:keys [entry anchor]}]
                                    (when anchor {:anchor anchor :line (get-in entry [:form :line])})))
                         described)
        duplicates (->> described
                        (remove :anchor)
                        (group-by #(shared-spelling entries (:entry %)))
                        (map (fn [[spelling group]]
                               {:anchor spelling
                                :lines  (mapv #(get-in % [:entry :form :line]) group)}))
                        (sort-by (comp first :lines))
                        vec)
        listed     (fn [items render] (str/join ", " (map render items)))
        no-unique  (when (seq duplicates)
                     (str "unique spelling exists for "
                          (listed duplicates
                                  (fn [{:keys [anchor lines]}]
                                    (str "the forms at lines " (str/join ", " lines)
                                         " (each answers to " (pr-str anchor) ")")))
                          "; rename or remove the duplicate first"))]
    (r/err (cond-> {:type       :carto/anchor-ambiguous
                    :anchor     input
                    :candidates candidates
                    :message    (str "insert-form anchor ambiguous: " (pr-str input)
                                     " names " (count matches) " forms"
                                     (when (seq candidates)
                                       (str ". Address exactly one: "
                                            (listed candidates
                                                    (fn [{:keys [anchor line]}]
                                                      (str (pr-str anchor) " (line " line ")")))))
                                     (when no-unique
                                       (str (if (seq candidates) ". No " "; no ") no-unique))
                                     ".")}
             (seq duplicates) (assoc :duplicates duplicates)))))

(defn resolve-in-forms
  "Resolve exactly one addressable form. `forms` are hive-shape.parse.forms/
   addressable-forms entries (each {:form .. :anchors #{Anchor ..}}). Prefer
   the source-local short candidate, then the exact qualified candidate, as
   hive-shape does. References are never insertion targets. Return the resolved
   FORM, not its name: callers must not perform a second name lookup.

   `top-level` is `top-level-spans` of the SAME source the forms were read
   from. A resolved form is an insertion target only when it IS a top-level
   node: its start equals the start of one of those spans (the parsed nodes
   decide, never a column heuristic), and a protocol member (:member?) never
   is. A form nested inside a reader conditional, a (comment ...) block, a
   defprotocol or any other wrapper is refused as
   :carto/anchor-not-top-level, naming the enclosing top-level form's anchor
   (when it has one) and lines plus the re-addressed :after/:before requests
   that land outside it. Every anchor spelling reaches this one check.

   An anchor that names several forms is refused as :carto/anchor-ambiguous
   (decision D3): :candidates gives each matched form's own unique spelling
   with its :line, and every candidate fed back resolves to exactly that
   form; forms with no unique spelling (duplicate defs) are listed by line
   under :duplicates.

   Result: ok FORM, or a typed refusal: :carto/invalid-qn (from `parse`),
   :carto/anchor-not-found, :carto/anchor-ambiguous (with :candidates and,
   for duplicates, :duplicates), :carto/anchor-not-top-level (with
   :enclosing and :suggestions)."
  [forms top-level input]
  (let [parsed (parse input {:allow-short? true})]
    (if (r/err? parsed)
      parsed
      (let [entries (addressable forms)
            matches (match-entries entries (anchor/parse-anchor (:ok parsed)))]
        (case (count matches)
          0 (r/err {:type :carto/anchor-not-found :anchor input
                    :message (str "insert-form anchor not found: " (pr-str input))})
          1 (let [form (:form (first matches))]
              (if (top-level? top-level form)
                (r/ok form)
                (not-top-level entries (vec top-level) input form)))
          (ambiguous entries input matches))))))
