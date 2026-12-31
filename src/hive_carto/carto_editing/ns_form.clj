;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.ns-form
  "A file's ns form wherever it stands: at top level, or beneath reader
   metadata (`^{:nextjournal.clerk/visibility {:code :hide}} (ns …)`,
   `^:a ^:b (ns …)`). `locate-ns-form` finds it, `edit-ns-form` applies one
   hive-shape ns-edit op to it in place, and `edit-ns-file!` is the file
   boundary of carto's ns-edit."
  (:require [hive-dsl.result :as r]
            [hive-shape.fs.ops :as file-ops]
            [hive-shape.fs.port :as fs-port]
            [hive-shape.nav :as shape-nav]
            [hive-shape.validate :as validate]
            [rewrite-clj.zip :as z]
            [clojure.string :as str]))

(defn locate-ns-form
  "Locate the first live ns form of `source`, beneath any stack of reader
   metadata (the legacy `#^` included), skipping comments and `#_` discarded
   forms at top level and inside the metadata. Pure zipper traversal.

   Returns the position-tracking zloc of the `(ns …)` list, or nil."
  [source]
  (let [root (z/of-string source {:track-position? true})]
    (letfn [(live [loc]
              (->> loc (iterate z/right) (take-while some?)
                   (remove #(= :uneval (z/tag %)))))
            (ns-body [loc]
              (case (z/tag loc)
                (:meta :meta*) (some-> (z/down loc) live last ns-body)
                :list          (when (= 'ns (r/rescue nil (some-> loc z/down z/sexpr))) loc)
                nil))]
      (some ns-body (live (if (= :forms (z/tag root)) (z/down root) root))))))

(defn beneath-metadata?
  "True when the located ns zloc `ns-loc` sits inside reader metadata rather
   than at the top level of its source."
  [ns-loc]
  (contains? #{:meta :meta*} (some-> ns-loc z/up z/tag)))

(defn source-offset
  "The char offset in the raw `source` of the rewrite-clj position [row col]
   (1-based, as `z/position` reports it). rewrite-clj counts `\\r\\n`, a lone
   `\\r` and `\\n` each as ONE line break, so the walk does too, which keeps
   offsets exact in CRLF and mixed-ending text. Nil when the position lies
   beyond `source`. Pure."
  [source [row col]]
  (let [n (count source)]
    (loop [i 0 r 1]
      (cond
        (= r row)  (let [o (+ i (dec col))] (when (<= o n) o))
        (>= i n)   nil
        :else      (let [c (.charAt ^String source i)]
                     (cond
                       (and (= c \return) (< (inc i) n) (= \newline (.charAt ^String source (inc i))))
                       (recur (+ i 2) (inc r))

                       (or (= c \return) (= c \newline))
                       (recur (inc i) (inc r))

                       :else (recur (inc i) r)))))))

(defn ns-form-line-ending
  "The line ending the ns form spanning [start end) of `source` uses: the first
   break inside the form, else the break that follows it, else `\\n`. Pure."
  [source start end]
  (let [span-ending (fn [^String s]
                      (let [cr (.indexOf s "\r") lf (.indexOf s "\n")]
                        (cond
                          (and (neg? cr) (neg? lf)) nil
                          (neg? cr)                 "\n"
                          (= lf (inc cr))           "\r\n"
                          (or (neg? lf) (< cr lf))  "\r"
                          :else                     "\n")))]
    (or (span-ending (subs source start end))
        (span-ending (subs source end))
        "\n")))

(defn edit-ns-form
  "Apply one hive-shape ns-edit op to the ns form at `ns-loc` (a zloc from
   `locate-ns-form` over `source`, at top level or beneath reader metadata) and
   splice the edited form into the ORIGINAL bytes at the form's own offsets
   (`source-offset`), so no byte outside the ns form changes: a string literal
   holding CR or LF elsewhere in the file keeps its value, whatever endings
   the file mixes. Only the NEW ns-form text has its line endings converted,
   to the ending the original ns form used (`ns-form-line-ending`). Pure.

   `request` is a `hive-shape.validate/ns-edit` params map (:op :ns :as :refer
   :new-ns :new-as :symbol :class); a :file only selects the dialect. The form
   is edited at the column it starts on, so the indentation hive-shape derives
   from positions lines up with the file.

   Returns {:new-content str :changed? bool :reason str} or {:error str}."
  [source ns-loc request]
  (let [[start-pos end-pos] (z/position-span ns-loc)
        start  (source-offset source start-pos)
        end    (source-offset source end-pos)
        pad    (apply str (repeat (dec (second start-pos)) \space))
        result (validate/ns-edit (assoc request :source (str pad (z/string ns-loc))))]
    (cond
      (:error result)          (select-keys result [:error])
      (not (and start end))    {:error "ns form position does not map onto the source"}
      (not (:changed? result)) {:new-content source :changed? false :reason (:reason result)}
      :else
      (let [ending  (ns-form-line-ending source start end)
            ns-text (z/string (z/of-string (:new-content result)))
            ns-text (if (= "\n" ending) ns-text (str/replace ns-text "\n" ending))]
        {:new-content (str (subs source 0 start) ns-text (subs source end))
         :changed?    true
         :reason      (:reason result)}))))

(defn edit-ns-file!
  "Run one ns-edit `request` — `hive-shape.fs.ops/ns-edit-file` params:
   {:file :op :preview? …} — against its :file, writing unless :preview?.

   Collect: the file's text and its ns form (`locate-ns-form`, at top level or
   beneath reader metadata). Promote: `edit-ns-form`, which splices the edited
   form into the original bytes and changes nothing outside it. Boundary: one
   write through hive-shape's filesystem port. A file with no ns form goes
   through `hive-shape.fs.ops/ns-edit-file` unchanged, which reports it.

   Returns hive-shape's shape: {:ok true :file :op :changed? :reason}, plus
   {:preview? true :new-content s} on a preview, or {:error str}."
  [{:keys [file op preview?] :as request}]
  (let [source (shape-nav/read-source {:file file})
        failed (fn [e] {:error (str "ns-edit failed: " (ex-message e))})
        ns-loc (try (some-> source locate-ns-form) (catch Exception e (failed e)))]
    (cond
      (:error ns-loc) ns-loc
      (nil? ns-loc)   (file-ops/ns-edit-file request)
      :else
      (let [result (try (edit-ns-form source ns-loc (dissoc request :preview?))
                        (catch Exception e (failed e)))
            base   {:ok       true
                    :file     file
                    :op       op
                    :changed? (boolean (:changed? result))
                    :reason   (:reason result)}]
        (cond
          (:error result)    result
          preview?           (assoc base :preview? true :new-content (:new-content result))
          (:changed? result) (do (fs-port/write-file! file (:new-content result)) base)
          :else              base)))))
