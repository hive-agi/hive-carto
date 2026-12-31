;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.coll-insert
  "`carto coll-insert`: add one element to a vector / set / map literal
   inside a named top-level form, without retyping the form.

   Addressing: the top-level form is named by :qn (ns/name) or by :file plus
   :name; the literal is the form's VALUE (its last child, so a docstring or
   metadata is skipped) reached through :path, a vector whose segments are
   map keys as source text (\":aliases\", \"\\\"foo/bar\\\"\") or integer
   indices into a vector/list. An empty :path is the value itself.

   :element is the source text of what is added: exactly one form for a
   vector/set, a key and a value for a map. :index (0-based) inserts
   before that element (map: before that entry); omitted appends.

   The edit is TEXTUAL at a structurally computed point, so nothing else in
   the form is reformatted: a literal whose elements already sit one per line
   receives the new element on its own line at the same indentation, an
   inline literal receives it after a single space. The result is re-read and
   must hold exactly one more element (one more entry for a map), else it is
   refused. The write delegates to raw-splice (file lock, hash guard against
   the planning read, tier verdict, ActionCommit journal, reindex). Preview by
   default; apply? true (or preview? false) writes."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [rewrite-clj.node :as n]
            [rewrite-clj.parser :as p]
            [rewrite-clj.zip :as z]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.cartography.handlers.common :as common
             :refer [text-result coerce-int]]
            [hive-carto.cartography.handlers.raw-splice :as raw-splice]))

;; =============================================================================
;; Pure: locate
;; =============================================================================

(defn- children [loc]
  (when-let [c (z/down loc)]
    (take-while some? (iterate z/right c))))

(defn- top-level-named
  "Every top-level loc whose second child is the symbol `nm`."
  [source nm]
  (let [root (z/of-string source {:track-position? true})]
    (->> (iterate z/right root)
         (take-while some?)
         (filter #(and (= :list (z/tag %))
                       (some-> % z/down z/right z/sexpr-able?)
                       (= (symbol nm) (try (some-> % z/down z/right z/sexpr)
                                           (catch Exception _ nil)))))
         vec)))

(defn- step
  "Descend from coll `loc` by one path segment. r/ok loc | r/err."
  [loc seg]
  (case (z/tag loc)
    :map (let [kids  (vec (children loc))
               pairs (partition 2 kids)
               hit   (some (fn [[k v]] (when (= (str/trim (str seg)) (z/string k)) v)) pairs)]
           (if hit
             (r/ok hit)
             (r/err :coll/path-miss
                    {:message (str "path segment " (pr-str seg) " is not a key of the map at line "
                                   (first (z/position loc)) "; keys: "
                                   (str/join " " (map (comp z/string first) pairs)))})))
    (:vector :list)
    (let [i    (coerce-int seg)
          kids (vec (children loc))]
      (if (and (integer? i) (< -1 i (count kids)))
        (r/ok (kids i))
        (r/err :coll/path-miss
               {:message (str "path segment " (pr-str seg) " is not an index of the "
                              (name (z/tag loc)) " (size " (count kids) ") at line "
                              (first (z/position loc)))})))
    (r/err :coll/path-miss
           {:message (str "path segment " (pr-str seg) " descends into a " (name (z/tag loc))
                          ", which is not a collection literal")})))

(defn- line-starts [^String source]
  (into [0] (keep-indexed (fn [i c] (when (= c \newline) (inc i)))) source))

(defn- offset
  "Char offset of 1-based [line col] in source."
  [starts [line col]]
  (+ (nth starts (dec line)) (dec col)))

(defn- element-count [^String text]
  (count (filter #(not (#{:whitespace :newline :comment :comma} (n/tag %)))
                 (n/children (p/parse-string-all text)))))

(declare plan-check)

(defn plan
  "Plan an insert. Pure.

   Input: {:source :name :path [seg..] :element str :index int?}.
   Output: {:ok {:offset char-offset :insert text :new-source s :kind kw
                 :line l :col c}} | {:error {:reason kw :message s}}."
  [{:keys [source name path element index]}]
  (let [forms (top-level-named source name)]
    (cond
      (empty? forms)
      {:error {:reason :coll/form-not-found
               :message (str "no top-level form defines " name " in this file")}}

      (> (count forms) 1)
      {:error {:reason :coll/ambiguous-form
               :message (str (count forms) " top-level forms define " name
                             " (lines " (str/join ", " (map (comp first z/position) forms)) ")")}}

      :else
      (let [value (last (children (first forms)))
            target (reduce (fn [acc seg] (if (r/err? acc) (reduced acc) (step (:ok acc) seg)))
                           (r/ok value) path)]
        (if (r/err? target)
          {:error {:reason (:error target) :message (:message target)}}
          (let [coll  (:ok target)
                kind  (z/tag coll)
                per   (if (= :map kind) 2 1)
                n-el  (try (element-count element) (catch Exception _ -1))]
            (cond
              (not (#{:vector :set :map} kind))
              {:error {:reason :coll/not-a-collection
                       :message (str "the addressed node is a " (clojure.core/name kind)
                                     " (" (let [s (z/string coll)] (subs s 0 (min 60 (count s))))
                                     "), not a vector/set/map literal (a list is code, never a target)")}}

              (not= n-el per)
              {:error {:reason :coll/bad-element
                       :message (str "element must be " (if (= 2 per) "a key and a value" "exactly one form")
                                     " for a " (clojure.core/name kind) "; it reads as "
                                     (if (neg? n-el) "unparseable source" (str n-el " form(s)")))}}

              :else
              (let [kids    (vec (children coll))
                    entries (vec (map first (partition per kids)))
                    idx     (if (some? index) (coerce-int index) (count entries))]
                (if-not (and (integer? idx) (<= 0 idx (count entries)))
                  {:error {:reason :coll/bad-index
                           :message (str "index " (pr-str index) " is outside 0.." (count entries))}}
                  (let [starts    (line-starts source)
                        rows      (map (comp first z/position) entries)
                        multiline (and (> (count entries) 1) (apply distinct? rows))
                        [open-pos close-pos] (z/position-span coll)
                        open-len  (if (= :set kind) 2 1)
                        [off text pos]
                        (cond
                          (empty? kids)
                          [(+ (offset starts open-pos) open-len) element
                           [(first open-pos) (+ (second open-pos) open-len)]]

                          (< idx (count entries))
                          (let [at (z/position (entries idx))
                                sep (if multiline (str "\n" (apply str (repeat (dec (second at)) \space))) " ")]
                            [(offset starts at) (str element sep) at])

                          :else
                          (let [lastk (peek kids)
                                end   (second (z/position-span lastk))
                                col   (second (z/position (peek entries)))
                                sep   (if multiline (str "\n" (apply str (repeat (dec col) \space))) " ")]
                            [(offset starts end) (str sep element) end]))
                        new-source (str (subs source 0 off) text (subs source off))
                        ;; re-read: the literal must have grown by exactly one element
                        recheck (plan-check new-source name path (count kids) per)]
                    (if (:error recheck)
                      recheck
                      {:ok {:offset off :insert text :new-source new-source :kind kind
                            :line (first pos) :col (second pos)
                            :count-before (count entries) :count-after (inc (count entries))}})))))))))))

(defn- plan-check
  "Re-read `new-source`: the addressed literal must hold `before` + `per` children."
  [new-source name path before per]
  (let [forms (try (top-level-named new-source name) (catch Exception _ nil))
        coll  (when (= 1 (count forms))
                (reduce (fn [acc seg] (when acc (let [s (step acc seg)] (when (r/ok? s) (:ok s)))))
                        (last (children (first forms))) path))]
    (if (and coll (= (+ before per) (count (children coll))))
      {:ok true}
      {:error {:reason :coll/recheck-failed
               :message "the edited source does not read back with exactly one more element; nothing was written"}})))

;; =============================================================================
;; Handler
;; =============================================================================

(defn- refuse [m]
  (text-result (merge {:command "coll-insert" :ok? false :applied? false} m)))

(defn- resolve-target
  "{:file abs :name nm} from :file + :name, or :qn (+ :file, else the index)."
  [{:keys [qn file scope] nm :name}]
  (let [nm (or nm (when qn (subs (str qn) (inc (or (str/last-index-of (str qn) "/") -1)))))
        file (or file
                 (when qn
                   (when-let [resolve (try (requiring-resolve
                                            'hive-carto.artisan.carto.read.resolve/resolve-qn)
                                           (catch Throwable _ nil))]
                     (get-in (resolve (str qn) scope) [:location :file]))))]
    (cond
      (str/blank? nm) (r/err :coll/no-target {:message "Provide :qn (ns/name) or :file plus :name"})
      (str/blank? file) (r/err :coll/no-target
                               {:message (str "could not resolve a file for " qn
                                              "; pass :file (absolute) as well")})
      (not (.isAbsolute (io/file file))) (r/err :coll/no-target {:message ":file must be an absolute path"})
      :else (r/ok {:file file :name nm}))))

(defn handle-coll-insert
  "Add an element to a collection literal inside a named top-level form. See
   the namespace doc. Params: qn | file + name, path (vector of segments),
   element (source text; map: key and value), index (0-based, default
   append), scope, apply? / preview?."
  [{element :element path :coll-path index :index :as params}]
  (let [target (resolve-target params)
        path   (cond (nil? path) [] (sequential? path) (vec path) :else [path])]
    (cond
      (r/err? target) (refuse {:reason (:error target) :error (:message target)})
      (not (and (string? element) (not (str/blank? element))))
      (refuse {:error "Provide :element, the source text of the element to add"})
      :else
      (let [{:keys [file] nm :name} (:ok target)]
        (if-not (.isFile (io/file file))
          (refuse {:file file :error "Target file does not exist"})
          (let [source (slurp file)
                pl (try (plan {:source source :name nm :path path :element element :index index})
                        (catch Exception e {:error {:reason :coll/unparseable
                                                    :message (str "could not read " file ": " (ex-message e))}}))]
            (if-let [e (:error pl)]
              (refuse (merge {:file file :name nm} e {:error (:message e)}))
              (let [{:keys [line col insert kind count-before count-after]} (:ok pl)
                    out (raw-splice/handle-raw-splice
                         (-> (select-keys params [:scope :apply? :preview?])
                             (assoc :file file
                                    :line-range {:start {:line line :col col}
                                                 :end   {:line line :col col}}
                                    :new-text insert
                                    :planned-hash (fg/content-hash source))))
                    payload (common/result-payload out)]
                (if (map? payload)
                  (text-result (merge payload {:command "coll-insert" :via "raw-splice"
                                               :name nm :path path :kind kind
                                               :count-before count-before
                                               :count-after count-after}))
                  out)))))))))
