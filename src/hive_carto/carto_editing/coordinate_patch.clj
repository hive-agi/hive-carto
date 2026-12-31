(ns hive-carto.carto-editing.coordinate-patch
  "Nameless write-form addressing by [line col].

   Stratum 1, pure: `coordinate-kind` says whether a coordinate names an
   inner sexp or a top-level form start.
   Stratum 2, ports: `patch-inner!` replaces the inner sexp and
   `write-nameless!` routes a nameless write, both through injected ports;
   `default-ports` binds them to hive-shape."
  (:require [hive-shape.core :as structural]
            [hive-shape.fs.port :as fs-port]
            [rewrite-clj.zip :as z]
            [hive-shape.fs.ops :as file-ops]))

;; =============================================================================
;; Stratum 1 - pure classification
;; =============================================================================

(defn- top-level-loc?
  "True when `loc` is a direct child of the implicit :forms root."
  [loc]
  (= :forms (some-> loc z/up z/tag)))

(defn coordinate-kind
  "Classify the 1-based [line col] of `source`. Pure.

   :inner     - a sexp below top level starts exactly at [line col]; a
                string, keyword or other token counts as a sexp.
   :top-level - anything else: a top-level form starts there, no sexp starts
                there, or `source` does not parse. The positional whole-form
                splice owns those answers, its errors included."
  [source line col]
  (or (try
        (loop [loc (z/of-string source {:track-position? true})]
          (cond
            (or (nil? loc) (z/end? loc)) nil
            (= [line col] (z/position loc)) (when-not (top-level-loc? loc) :inner)
            :else (recur (z/next loc))))
        (catch Exception _ nil))
      :top-level))

(defn- top-level-forms
  "[{:line :col :end-line :head :name}] for each top-level form of `source`
   (:head and :name are the first two children of a list form), or nil when
   `source` does not parse. Pure."
  [source]
  (try
    (loop [loc (z/of-string source {:track-position? true})
           acc []]
      (if (nil? loc)
        acc
        (let [[[line col] [end-line]] (z/position-span loc)
              list?    (= :list (z/tag loc))
              head     (when list? (some-> loc z/down z/sexpr))
              nm       (when list? (some-> loc z/down z/right z/sexpr))]
          (recur (z/right loc)
                 (conj acc {:line line :col col :end-line end-line
                            :head head :name (when (symbol? nm) nm)})))))
    (catch Exception _ nil)))

(defn- defining-name
  "The symbol a def-like `head` form names, else nil."
  [head nm]
  (when (and (symbol? head) (symbol? nm)
             (re-find #"^def" (name head)))
    nm))

(defn- body-defining-name
  "The name the single top-level form in `new-body` defines, else nil."
  [new-body]
  (let [[f] (top-level-forms (str new-body))]
    (when f (defining-name (:head f) (:name f)))))

(defn positional-identity-error
  "Nil when a whole-form positional write of `new-body` at `line` [`col`] of
   `source` addresses the form it means, else {:error str :reason kw}. Pure.

   A positional whole-form write replaces the top-level form that STARTS on
   :target-line. A line inside a form, or between forms, is refused with the
   real start lines around it rather than resolved to the enclosing form, so
   an off-by-one never replaces a neighbouring sibling. When both the target
   form and `new-body` define a name (a def-like head), the names must match:
   a rename goes through rename-symbol or a qn write.

   An unparseable `source` answers nil; the splice owns that error."
  [source line col new-body]
  (when-let [forms (seq (top-level-forms source))]
    (let [starting (filter #(= line (:line %)) forms)
          target   (if col
                     (or (first (filter #(= col (:col %)) starting)) (first starting))
                     (first starting))]
      (if-not target
        (let [enclosing (first (filter #(<= (:line %) line (:end-line %)) forms))
              describe  (fn [f] (str (or (defining-name (:head f) (:name f)) (:head f))
                                     " at line " (:line f)))]
          {:reason :positional/not-a-form-start
           :error  (str "write-form: no top-level form starts on target-line " line
                        (if enclosing
                          (str "; it lies inside " (describe enclosing)
                               ". Pass :target-line " (:line enclosing)
                               " to replace that form, or address it by :qn.")
                          (let [before (last (filter #(< (:line %) line) forms))
                                after  (first (filter #(> (:line %) line) forms))]
                            (str "; the nearest forms are "
                                 (if before (describe before) "none above") " and "
                                 (if after (describe after) "none below")
                                 ". Pass the start line of the form to replace."))))})
        (let [old-name (defining-name (:head target) (:name target))
              new-name (body-defining-name new-body)]
          (when (and old-name new-name (not= old-name new-name))
            {:reason :positional/identity-mismatch
             :error  (str "write-form: target-line " line " starts " (:head target) " "
                          old-name ", but :new-body defines " new-name
                          ". Refusing to replace one form with another by position; "
                          "pass the start line of " new-name ", address it by :qn, "
                          "or use rename-symbol to rename.")}))))))

;; =============================================================================
;; Stratum 2 - read / splice / write through ports
;; =============================================================================

(def default-ports
  "Ports bound to hive-shape: the filesystem seam, splice-sexp-at and the
   positional write-form-file."
  {:read-file        #'fs-port/read-file
   :write-file!      #'fs-port/write-file!
   :splice-sexp      #'structural/splice-sexp-at
   :write-positional #'file-ops/write-form-file})

(defn- truncate-240
  [s]
  (let [s (str s)]
    (if (> (count s) 240) (str (subs s 0 240) " …") s)))

(defn patch-inner!
  "Replace the inner sexp starting at :target-line/:target-col of :file with
   :new-body (exactly one form), through `ports`.

   Ports:  {:read-file   (fn [path] -> str)
            :write-file! (fn [path content])
            :splice-sexp (fn [{:file :target-line :target-col :new-body}]
                           -> splice-sexp-at result)}
   Params: {:file str :target-line int :target-col int :new-body str
            :preview? bool?}
   Output: {:ok true :file str :replaced-lines [s e] :replaced str
            :mode :single-file :sub-form? true :target-line int
            :target-col int :old-sub-str str :new-sub-str str}
           plus :preview? :new-content :old-form-str :new-form-str on preview
           (nothing written), or :unchanged? true when the splice is
           byte-identical (nothing written);
           or the splice's {:error str :reason kw? :key str? :value-target map?},
           or {:error str} when :write-file! throws."
  [{:keys [read-file write-file! splice-sexp]}
   {:keys [file target-line target-col new-body preview?]}]
  (let [splice (splice-sexp {:file        file
                             :target-line target-line
                             :target-col  target-col
                             :new-body    new-body})]
    (if (:error splice)
      (select-keys splice [:error :reason :key :value-target])
      (let [base {:ok             true
                  :file           file
                  :replaced-lines (:replaced-lines splice)
                  :replaced       (truncate-240 (:old-sub-str splice))
                  :mode           :single-file
                  :sub-form?      true
                  :target-line    target-line
                  :target-col     target-col
                  :old-sub-str    (:old-sub-str splice)
                  :new-sub-str    (:new-sub-str splice)}]
        (cond
          preview?
          (assoc base
                 :preview?     true
                 :new-content  (:new-content splice)
                 :old-form-str (:old-form-str splice)
                 :new-form-str (:new-form-str splice))

          (= (:new-content splice) (read-file file))
          (assoc base :unchanged? true)

          :else
          (try (write-file! file (:new-content splice))
               base
               (catch Exception e
                 {:error (str "Failed to write file: " file ": " (ex-message e))})))))))

(defn write-nameless!
  "Nameless write-form at :file + :target-line [+ :target-col], through
   `ports` (see `default-ports`).

   A coordinate where an inner sexp starts is patched alone by
   `patch-inner!`; any other coordinate goes to the :write-positional port
   with :qn nil (whole top-level form at :target-line, :target-col picking
   among forms that start on that line), after `positional-identity-error`
   has confirmed a form starts there and, when both define a name, that
   :new-body names the same one. Call inside the file's lock.

   Params: {:file str :target-line int :target-col int? :new-body str
            :preview? bool? :allow-ns-spec-loss? bool?}
   Output: the patch-inner! or :write-positional result map, or
           {:error str :reason kw} from `positional-identity-error`."
  [{:keys [read-file write-positional] :as ports}
   {:keys [file target-line target-col new-body] :as params}]
  (let [source (read-file file)]
    (if (and target-col
             (= :inner (coordinate-kind source target-line target-col)))
      (patch-inner! ports params)
      (or (positional-identity-error source target-line target-col new-body)
          (write-positional (assoc params :qn nil))))))
