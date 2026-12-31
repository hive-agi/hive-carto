(ns hive-carto.carto-editing.leading-comments
  "Conservative, opt-in removal of comments directly adjacent to a deleted form.

   Lines are numbered as the reader numbers them, and a line counts as a
   comment only when the reader reads a top-level comment node starting in
   its first column (see `hive-carto.carto-editing.reader-lines`). A `;;` or
   `;;;` line inside a multi-line string is text, never a comment. A pruned
   result that does not parse is never returned: the plain deletion is."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.reader-lines :as rl]))

(defn- line-end
  "Offset just past the text of line index `n`, its line break excluded."
  [^String source starts n]
  (rl/content-end source starts n))

(defn- line-text
  [^String source starts n]
  (subs source (starts n) (line-end source starts n)))

(defn- column-one-comment?
  "True when the reader reads a top-level comment node starting in the first
   column of line index `n`. `comments` is `(rl/comment-columns source true)`."
  [comments n]
  (= 1 (get comments (inc n))))

(defn- comment-line?
  [^String source starts comments n]
  ;; No indentation, blank lines, reader macros or inline code: these can
  ;; belong to the surrounding section instead of this particular form.
  (let [text (line-text source starts n)]
    (and (column-one-comment? comments n)
         (str/starts-with? text ";;")
         (not (str/starts-with? text ";;;")))))

(defn- blank-line?
  [^String source starts n]
  (str/blank? (line-text source starts n)))

(defn- heading-line?
  "True for an unindented ;;; line the reader reads as a comment."
  [^String source starts comments n]
  (and (column-one-comment? comments n)
       (str/starts-with? (line-text source starts n) ";;;")))

(defn- block-level
  "Fewest leading semicolons among lines `from` (inclusive) to `to`
   (exclusive): 3 for a ;;; heading block, 4 for a ;;;; sub-heading."
  [^String source starts from to]
  (reduce min
          (map (fn [n]
                 (count (take-while #(= \; %) (line-text source starts n))))
               (range from to))))

(defn- heading-run-end
  "Index just past the contiguous heading lines that start at line `n`."
  [^String source starts comments n]
  (loop [n n]
    (if (and (< n (count starts)) (heading-line? source starts comments n))
      (recur (inc n))
      n)))

(defn- preamble?
  "True when no form starts above line index `n`: every earlier line is
   blank, a comment or a shebang."
  [^String source starts n]
  (every? (fn [i]
            (let [text (str/triml (line-text source starts i))]
              (or (str/blank? text)
                  (str/starts-with? text ";")
                  (str/starts-with? text "#!"))))
          (range n)))

(defn- tail-offset
  "Source offset of the text a delete preview keeps after the form that
   started at `form-start`, or nil when the preview is not the source with one
   contiguous span removed there."
  [^String source ^String new-content form-start]
  (when (<= form-start (count new-content))
    (let [tail (subs new-content form-start)
          at   (- (count source) (count tail))]
      (when (and (<= form-start at) (= tail (subs source at)))
        at))))

(defn- owned-heading-start
  "Index of the first line of the ;;; heading block that belongs SOLELY to the
   form whose attached block starts at line index `begin`, or nil. `tail-at`
   is the source offset of the first text the delete leaves after the form.

   The heading is the contiguous run of ;;; lines above the form, with nothing
   but blank lines between it and the form's own block. It belongs to the form
   alone only when the section holds nothing else: after the form comes the
   end of the file, or a heading of the same or a shallower level (a deeper
   ;;;; sub-heading is still this section). Anything else there keeps the
   heading: a form, a comment, or text left on the form's own last line. A
   heading with no form above it is the file's, never a form's."
  [^String source starts comments begin tail-at]
  (let [line-count (count starts)
        gap-top    (loop [n begin]
                     (if (and (pos? n) (blank-line? source starts (dec n)))
                       (recur (dec n))
                       n))
        head-top   (loop [n gap-top]
                     (if (and (pos? n) (heading-line? source starts comments (dec n)))
                       (recur (dec n))
                       n))
        tail-line  (dec (count (take-while #(<= % tail-at) starts)))
        mid-line?  (< (starts tail-line) tail-at)
        sibling?   (and mid-line?
                        (not (str/blank? (subs source (min tail-at (line-end source starts tail-line))
                                               (line-end source starts tail-line)))))
        following  (loop [n (if mid-line? (inc tail-line) tail-line)]
                     (cond
                       (>= n line-count)             nil
                       (blank-line? source starts n) (recur (inc n))
                       :else                         n))]
    (when (and (< head-top gap-top)
               (not (preamble? source starts head-top))
               (not sibling?)
               (or (nil? following)
                   (and (heading-line? source starts comments following)
                        (<= (block-level source starts following
                                         (heading-run-end source starts comments following))
                            (block-level source starts head-top gap-top)))))
      head-top)))

(defn delete-flags
  "The comment opt-ins a delete-form op-spec carries, as CartoPatch fields:
   only a literal true counts, and an absent flag adds no key."
  [spec]
  (cond-> {}
    (true? (:with-leading-comments? spec)) (assoc :with-leading-comments? true)
    (true? (:with-section-heading? spec))  (assoc :with-section-heading? true)))

(defn prune-attached
  "Return a delete preview with the comments the caller opted into removed.

   The caller must have explicitly opted in and validated the form. If the
   deletion changed the pre-form prefix, leave it intact rather than guess.
   :deleted-lines stays at the original form coordinate for KG retraction;
   only :new-content changes. Lines are the reader's (`\\n`, `\\r\\n` and a
   lone `\\r` each end one), and only reader comment nodes count as comments.
   When the source does not parse, or the pruned result would not, the
   deletion comes back unchanged.

   `opts`, two separate opt-ins:
     :leading-comments? (default true) the ;; lines directly above the form.
       Neither blank-separated blocks nor ;;; headings count as the form's.
     :section-heading?  the ;;; heading above the form, but only when the form
       is the section's sole content (see `owned-heading-start`). A heading
       with anything else under it is never removed. Without
       :leading-comments? the form's own ;; lines stay, and a heading they
       separate from the form stays with them."
  ([source deletion] (prune-attached source deletion nil))
  ([source {:keys [deleted-lines new-content] :as deletion} opts]
   (if (and (string? source) (string? new-content)
            (integer? (first deleted-lines))
            (pos? (first deleted-lines)))
     (let [leading-comments? (get opts :leading-comments? true)
           starts   (rl/line-starts source)
           comments (rl/comment-columns source true)
           line (dec (first deleted-lines))
           form-start (get starts line)]
       (if (and comments form-start (pos? line)
                ;; Only top-level forms at column 1. A nested target can have
                ;; leading comments owned by its enclosing expression.
                (= \( (get source form-start)))
         (let [begin (if leading-comments?
                       (loop [n line]
                         (if (and (pos? n)
                                  (comment-line? source starts comments (dec n)))
                           (recur (dec n))
                           n))
                       line)
               tail-at (when (:section-heading? opts)
                         (tail-offset source new-content form-start))
               top (or (when tail-at
                         (owned-heading-start source starts comments begin tail-at))
                       begin)
               offset (starts top)
               block (subs source offset form-start)
               pruned (when (and (< top line)
                                 ;; File-leading headers may describe the whole
                                 ;; namespace, not the form following them.
                                 (pos? offset)
                                 (<= form-start (count new-content))
                                 (= (subs source 0 form-start)
                                    (subs new-content 0 form-start))
                                 (= block (subs new-content offset form-start)))
                        (str (subs new-content 0 offset)
                             (subs new-content form-start)))]
           (if (and pruned (rl/parses? pruned))
             (assoc deletion :new-content pruned)
             deletion))
         deletion))
     deletion)))

(defn prune-for
  "`prune-attached` under exactly the comment opt-ins delete-form op `op`
   carries: :with-leading-comments? and :with-section-heading?."
  [source deletion op]
  (prune-attached source deletion
                  {:leading-comments? (boolean (:with-leading-comments? op))
                   :section-heading?  (true? (:with-section-heading? op))}))
