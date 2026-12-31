;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.form-insert
  "The pure core of insert-form, kept out of the handler namespace so the
   handler (`hive-carto.cartography.handlers.form-ops/handle-insert-form`)
   holds only its boundary: read the source, write it back, emit the facts.

   Everything here takes VALUES and returns values. No file IO, no index, no
   events, so each step is testable alone.

   `splice-at-form` lands an already-validated block next to an already-
   resolved form, keeping every byte of the source outside that block."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.cartography.form-qn :as form-qn]
            [hive-shape.core :as structural]
            [hive-shape.nav.dialect :as dialect]
            [hive-shape.parse.forms :as shape-forms]))

(def anchor-keys
  "Every insert-form param that names the anchor form, in the precedence the
   handler reads them. The MCP boundary decodes each of them in this same
   order (tools/qn-field-groups), so the key it decodes is the key the
   handler uses."
  [:before :after :anchor :qn :function])

(defn- refuse
  [type message data]
  (r/err (merge {:type type :message (str message " Nothing was inserted.")} data)))

(defn position
  "Promote a raw `:position` value: Result of :before, :after, :replace, or
   nil when absent or blank; a typed :carto/invalid-position refusal for any
   other value (a number, a map, an unknown word). Never throws: the wire may
   carry anything here."
  [v]
  (let [k (cond
            (nil? v)                         nil
            (and (string? v) (str/blank? v)) nil
            (not (or (string? v) (keyword? v))) ::invalid
            :else (let [text (str v)
                        k    (keyword (if (str/starts-with? text ":") (subs text 1) text))]
                    (if (#{:after :before :replace} k) k ::invalid)))]
    (if (= ::invalid k)
      (refuse :carto/invalid-position
              (str "insert-form :position must be before or after; got " (pr-str v) ".")
              {:position v})
      (r/ok k))))

(defn insert-request
  "Promote insert-form's addressing params into ONE request, or refuse.

   Reads the anchor keys (`anchor-keys`), `:position` and `:target-line`
   and answers Result {:direction :before|:after|nil, :anchor str|nil,
   :field key|nil}. The direction comes from :before / :after, else from
   :position, else :after (an anchor named by :qn / :anchor / :function with
   no :position inserts after it). No anchor at all is the end-of-file
   append, direction and field nil.

   Refusals, each typed and closing with \"Nothing was inserted.\":
     :carto/invalid-position       :position other than before/after
                                   (replace included: insert never replaces)
     :carto/contradictory-direction :before and :after both given, or a
                                   :position that disagrees with either
     :carto/conflicting-anchors    two anchor keys naming DIFFERENT forms
                                   ({:after X :qn Y}); the same name under
                                   two keys is one anchor
     :carto/anchor-required        :position or :target-line with no anchor,
                                   never an implicit end-of-file append
     :carto/target-line-with-anchor :target-line together with an anchor:
                                   the anchor alone places the form, so
                                   :target-line would be silently ignored

   Pure; it reads no file, so the foreign tiers get the same refusals as the
   Clojure tier before either is consulted."
  [params]
  (let [present (->> (map vector anchor-keys [(:before params) (:after params)
                                          (:anchor params) (:qn params)
                                          (:function params)])
                     (filter (comp some? second))
                     (mapv first))
        named   (into {} (map (juxt identity #(get params %))) present)
        values  (distinct (map #(let [v (get params %)] (if (string? v) (str/trim v) v))
                               present))
        keyed   (filterv #{:before :after} present)
        pos     (position (:position params))]
    (cond
      (r/err? pos)
      pos

      (= :replace (:ok pos))
      (refuse :carto/invalid-position
              "insert-form :position must be before or after; got \"replace\" (insert-form never replaces; use write-form)."
              {:position (:position params)})

      (or (= 2 (count keyed))
          (and (:ok pos) (seq keyed) (not= (:ok pos) (first keyed))))
      (refuse :carto/contradictory-direction
              (str "insert-form: contradictory directions "
                   (pr-str (cond-> (select-keys params keyed)
                             (:ok pos) (assoc :position (:position params))))
                   "; choose one direction: :before X, :after X, or one anchor with :position.")
              {:directions keyed})

      (< 1 (count values))
      (refuse :carto/conflicting-anchors
              (str "insert-form: conflicting anchors " (pr-str named)
                   " name different forms; name ONE anchor.")
              {:anchors named})

      (and (empty? present) (or (some? (:position params)) (some? (:target-line params))))
      (refuse :carto/anchor-required
              (str "insert-form: :position/:target-line requires an anchor; refusing EOF append."
                   " Name the anchor with :before/:after, or drop :position/:target-line to append at end of file.")
              {})

      (and (seq present) (some? (:target-line params)))
      (refuse :carto/target-line-with-anchor
              (str "insert-form: :target-line cannot be combined with an anchor ("
                   (pr-str (first present)) " " (pr-str (get params (first present)))
                   "); the anchor alone places the form, and :target-line would be ignored."
                   " Drop :target-line, or drop the anchor.")
              {:target-line (:target-line params) :field (first present)})

      :else
      (r/ok (if (empty? present)
              {:direction nil :anchor nil :field nil}
              {:direction (or (first keyed) (:ok pos) :after)
               :anchor    (get params (first present))
               :field     (first present)})))))

(defn directed-params
  "`params` normalised for delegation: the request's anchor under its own
   direction key, {:before X} or {:after X}, with :position and every other
   anchor key removed, so a tier that reads only :before/:after sees exactly
   the direction the caller asked for. Unchanged when there is no anchor."
  [params {:keys [direction anchor]}]
  (if (some? anchor)
    (-> (apply dissoc params :position anchor-keys)
        (assoc direction anchor))
    params))

(defn- raw-lines
  "`text` split on \\n ONLY, with every segment kept: one trailing empty
   string per trailing newline, and each \\r left on the line it ends.
   (str/join \"\\n\" (raw-lines s)) is s again, byte for byte, which
   str/split-lines is not: that drops trailing empty lines and eats every
   \\r. It is the split hive-shape's own insert-form splices with (split on
   the newline, limit -1), written without a regex."
  [^String text]
  (loop [from 0
         acc  (transient [])]
    (let [at (.indexOf text "\n" (int from))]
      (if (neg? at)
        (persistent! (conj! acc (subs text from)))
        (recur (inc at) (conj! acc (subs text from at)))))))

(defn- source-eol
  "The source's line ending, detected from its first newline: \"\\r\\n\" when
   that newline follows a \\r, else \"\\n\" (also for a source with none)."
  [^String text]
  (let [at (.indexOf text "\n")]
    (if (and (pos? at) (= \return (.charAt text (dec at)))) "\r\n" "\n")))

(defn splice-at-form
  "Splice `content`, the new block (already validated and edge-trimmed by
   hive-shape), next to `form`, an already-resolved form's {:line :end-line}:
   before it when `before?`, else after it. Returns
   {:new-content str :insert-line int}.

   One blank line separates the block from its anchor, as hive-shape's own
   insert-form lays it out: before -> block, blank, anchor; after -> anchor,
   blank, block. :insert-line is the block's first line for before, and the
   separating blank line for after, hive-shape's convention, so both insert
   paths report the same coordinate.

   Line fidelity: the source is split with `raw-lines` and joined back with
   \\n, so every byte outside the block survives. A CRLF file keeps each \\r,
   and a file ending in blank lines keeps every one of them. The block's own
   separators are \\n, as hive-shape's splice writes them, in an LF file. In
   a CRLF file (`source-eol`) the block's lines, its blank separator, and an
   unterminated last line the block now follows end in \\r\\n instead, so
   the result never mixes line endings.

   Pure: the caller resolved `form` against this same `source`."
  [source content {:keys [line end-line]} before?]
  (let [lines (raw-lines source)
        row   (if before? (dec line) end-line)
        head  (subvec lines 0 row)
        tail  (subvec lines row)
        block (if before? [content ""] ["" content])
        [head block]
        (if (= "\r\n" (source-eol source))
          (let [cr    #(if (str/ends-with? % "\r") % (str % "\r"))
                block (mapv #(str/replace % #"\r?\n" "\r\n") block)]
            (if (seq tail)
              [head (mapv cr block)]
              [(update head (dec (count head)) cr)
               (conj (mapv cr (pop block)) (peek block))]))
          [head block])]
    {:new-content (str/join "\n" (concat head block tail))
     :insert-line (if before? line (inc end-line))}))

(defn- anchor-refusal
  "A resolver refusal, tagged with the param `field` that named the anchor.
   An invalid qn also says the fix: before/after take a NAME, never the
   source text of a form."
  [field failure]
  (cond-> (assoc failure :field field)
    (= :carto/invalid-qn (:type failure))
    (assoc :message (str "Invalid " (name field)
                         ": before/after take a qualified name like ns/name or"
                         " ns/name::dispatch, not form text. "
                         (:message failure)))))

(defn plan
  "Promote: the whole Clojure-tier insertion decided from VALUES. `file`
   names the dialect only (nothing is read); `source` is the file's text;
   `request` is {:direction :before|:after, :anchor qn-or-nil, :field k}, the
   param `field` that named the anchor.

   Steps, in this order:
     1. hive-shape validates the SOURCE and the new body first, so an
        unparseable file is refused as unparseable (\"Source does not parse;
        refusing to insert\"), never misreported as a missing anchor;
     2. no anchor: hive-shape's own end-of-file append;
     3. the anchor is resolved ONCE (`form-qn/resolve-in-forms`) against the
        dialect-normalised source's addressable forms AND its top-level
        nodes (`form-qn/top-level-spans`), so a form nested in a wrapper or
        a protocol is refused, never spliced around;
     4. the block is spliced at the resolved form (`splice-at-form`).

   Returns Result {:new-content :insert-line :new-form-str :form-count
   :multi-form?}, or a typed refusal: :carto/source-unparseable,
   :carto/insert-refused (any other hive-shape refusal, its :reason kept), or
   the resolver's own (:carto/invalid-qn, :carto/anchor-not-found,
   :carto/anchor-ambiguous, :carto/anchor-not-top-level), tagged with :field."
  [file source new-body {:keys [direction anchor field]}]
  (let [validated (structural/insert-form {:source source :file file :new-body new-body})]
    (cond
      (:error validated)
      (r/err (cond-> {:type    (if (= :unparseable-source (:reason validated))
                                 :carto/source-unparseable
                                 :carto/insert-refused)
                      :message (:error validated)}
               (:reason validated) (assoc :reason (:reason validated))))

      (nil? anchor)
      (r/ok validated)

      :else
      (let [checked  (dialect/normalize file source)
            resolved (form-qn/resolve-in-forms (shape-forms/addressable-forms checked)
                                               (form-qn/top-level-spans checked)
                                               anchor)]
        (if (r/err? resolved)
          (r/err (anchor-refusal field (:error resolved)))
          (r/ok (merge validated
                       (splice-at-form source (:new-form-str validated) (:ok resolved)
                                       (= :before direction)))))))))
