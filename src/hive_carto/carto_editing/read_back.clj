;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.read-back
  "Read-back gate for rewritten source: does the text a rewrite produced still
   READ as Clojure? Pure over source text; nothing is resolved or evaluated.

   rewrite-clj parses text the Clojure reader rejects (nested `#()`, duplicate
   map keys, `#=`), so a structural rewrite can emit source that no longer
   loads. `read-source` reads it the way the compiler would, with `*read-eval*`
   false, aliases left unresolved, unknown tagged literals kept as data and
   reader conditionals preserved (every branch of a `.cljc` form is read).

   `gate-rewrite` is the one rule every rewrite write path obeys (the rewrite
   planner and, through `gate-splice`, the recipe applicator): a rewrite may
   not turn source that reads into source that does not. `nested-reader-fn?`
   is the precise per-site refusal both paths share."
  (:require [clojure.tools.reader :as reader]
            [clojure.tools.reader.reader-types :as reader-types]
            [hive-dsl.result :as r]
            [hive-shape.edit :as shape-edit]
            [rewrite-clj.node :as node]
            [rewrite-clj.zip :as z]))

(defn- read-all
  "Every form in `source`, read with the gate's reader settings. Throws the
   reader's exception on the first form that does not read."
  [source]
  (binding [reader/*read-eval*              false
            reader/*alias-map*              (fn [alias-sym] alias-sym)
            reader/*default-data-reader-fn* tagged-literal]
    (let [rdr (reader-types/string-push-back-reader source)]
      (loop [forms []]
        (let [form (reader/read {:eof ::eof :read-cond :preserve} rdr)]
          (if (identical? ::eof form)
            forms
            (recur (conj forms form))))))))

(defn read-source
  "Read every form of the source text `source` as the Clojure reader would.

   Returns (r/ok forms) when the whole text reads, else
   (r/err :rewrite/unreadable {:message reader-message :class ...}): the error
   names the reader's complaint (`Nested #()s are not allowed`, `Duplicate
   key: :a`, `#= not allowed when *read-eval* is false`, an EOF). A source
   that is not a string is refused the same way. Pure."
  [source]
  (if (string? source)
    (r/try-effect* :rewrite/unreadable (read-all source))
    (r/err :rewrite/unreadable {:message (str "Not source text: " (pr-str source))})))

(defn gate-rewrite
  "The ONE read-back rule every rewrite write path obeys: a rewrite may not make
   source that reads into source that does not.

   `original` is the source text before the rewrite and `rewritten` the text
   after it (one top-level form, or a whole file). Returns (r/ok rewritten) when
   `rewritten` reads (`read-source`), or when `original` itself did not read
   (a record literal or `#=` the gate's reader declines was there before the
   rewrite, so the rewrite is not what broke it). Otherwise returns
   (r/err :rewrite/unreadable {:message reader-message}) naming the reader's
   complaint about `rewritten`. Pure."
  [original rewritten]
  (let [after (read-source rewritten)]
    (if (or (r/ok? after) (r/err? (read-source original)))
      (r/ok rewritten)
      (r/err :rewrite/unreadable {:message (:message after)}))))

(defn inside-reader-fn?
  "True when a STRICT ancestor of `zloc` is a `#()`, which survives the
   replacement of `zloc`."
  [zloc]
  (boolean (some #(= :fn (z/tag %)) (take-while some? (iterate z/up (z/up zloc))))))

(defn- holds-reader-fn?
  "True when the rewrite-clj `node` is, or holds, a `#()` node."
  [n]
  (boolean (some #(= :fn (node/tag %))
                 (tree-seq node/inner? node/children n))))

(defn nested-reader-fn?
  "True when the replacement `node` would put a `#()` inside another `#()`,
   which the Clojure reader rejects: a `#()` anywhere in `node` while
   `in-reader-fn?` (the site sits inside a surviving source `#()`), or a `#()`
   nested inside a `#()` of `node` itself. Pure."
  [n in-reader-fn?]
  (boolean
   (some (fn [m]
           (and (= :fn (node/tag m))
                (or in-reader-fn?
                    (some holds-reader-fn? (node/children m)))))
         (tree-seq node/inner? node/children n))))

(defn- site-loc
  "The outermost zloc of `source` starting at [line col], or nil."
  [source line col]
  (r/rescue nil
            (some->> (z/of-string* source {:track-position? true})
                     (iterate z/next)
                     (take-while #(and % (not (z/end? %))))
                     (some #(when (= [line col] (z/position %)) %)))))

(defn gate-splice
  "The read-back rule applied to one recipe patch: splice `new-body` over the
   sexp at [line col] of the file text `source` (hive-shape's `splice-sexp-at`,
   the same splice the recipe applicator writes) and answer the spliced text.

   Returns (r/ok new-source), or a refusal value:
   - (r/err :rewrite/nested-reader-fn {...}) when the body would put a `#()`
     inside another `#()` (`nested-reader-fn?`, the rewrite planner's rule);
   - (r/err :rewrite/unreadable {...}) when the spliced text does not read
     though `source` did (`gate-rewrite`);
   - (r/err :rewrite/splice-failed {...}) when the address names no sexp.
   Every refusal carries :message :line :col. Pure: takes text, writes nothing."
  [source {:keys [line col new-body]}]
  (let [where   {:line line :col col}
        loc     (when (and (string? source) line col) (site-loc source line col))
        body    (when (string? new-body) (r/rescue nil (z/node (z/of-string new-body))))
        spliced (when loc
                  (shape-edit/splice-sexp-at {:source source :target-line line
                                              :target-col col :new-body new-body}))]
    (cond
      (or (nil? loc) (nil? body) (:error spliced))
      (r/err :rewrite/splice-failed
             (assoc where :message (str "No sexp to splice at " line ":" col
                                        (some->> (:error spliced) (str ": ")))))

      (nested-reader-fn? body (inside-reader-fn? loc))
      (r/err :rewrite/nested-reader-fn
             (assoc where :message (str "Replacement " (pr-str new-body)
                                        " would nest a #() inside another #(), which the reader rejects")))

      :else
      (let [gated (gate-rewrite source (:new-content spliced))]
        (if (r/ok? gated)
          gated
          (r/err :rewrite/unreadable
                 (assoc where :message (str "Rewritten file does not read: " (:message gated)))))))))
