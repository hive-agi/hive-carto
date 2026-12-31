;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.recipes.inline-form.classify
  "Eligibility classification for the inline-form recipe: decides whether a
   defn's source text is inlinable and, if so, extracts its shape (name,
   per-arity params and body text). Every refusal is a LOUD `{:error kw
   :reason str}` map (honesty axiom).

   Pure — text in, data out; no KG reads, no disk, no patch construction.
   Split out of `hive-carto.artisan.carto.recipes.inline-form`, which keeps
   delegating aliases for `parse-inlinable-defn` and `non-ws-node?`."
  (:require [clojure.string :as str]
            [rewrite-clj.zip :as z]
            [hive-dsl.result :refer [rescue]]))

(defn non-ws-node?
  "True for a zipper node that is not whitespace/newline/comma."
  [zloc]
  (not (#{:whitespace :newline :comma} (z/tag zloc))))

;; name/docstring/attr-map

(defn- validate-params-vec
  "Validate one params vector. Returns
   {:params [str] :variadic? bool [:rest str]} or {:error kw :reason str}.
   Refuses destructuring and malformed `&` placement."
  [params-vec]
  (if-not (vector? params-vec)
    {:error :malformed-arity :reason "missing param vector"}
    (let [amp-idx (.indexOf ^java.util.List params-vec '&)]
      (if (neg? amp-idx)
        (if (every? simple-symbol? params-vec)
          {:params (mapv str params-vec) :variadic? false}
          {:error :destructuring-params :reason "destructured params forbidden"})
        (let [fixed (subvec params-vec 0 amp-idx)
              tail  (subvec params-vec (inc amp-idx))]
          (cond
            (not= 1 (count tail))
            {:error :malformed-arity :reason "& must be followed by exactly one symbol"}
            (not (every? simple-symbol? fixed))
            {:error :destructuring-params :reason "destructured params forbidden"}
            (not (simple-symbol? (first tail)))
            {:error :destructuring-params :reason "destructured & rest forbidden"}
            :else
            {:params    (mapv str fixed)
             :variadic? true
             :rest      (str (first tail))}))))))

(defn- arity-list-body-text
  "Inside an arity-list zloc `([params] body...)`, return body-text as
   ORIGINAL text after the param vector, space-joined. Walks the zipper so
   `#(..)`, metadata, and reader conditionals survive verbatim."
  [list-zloc]
  (loop [c            (some-> list-zloc z/down)
         seen-params? false
         acc          []]
    (cond
      (nil? c)                 (str/join " " acc)
      (not (non-ws-node? c))   (recur (z/right c) seen-params? acc)
      (and (not seen-params?) (= :vector (z/tag c)))
      (recur (z/right c) true acc)
      seen-params?             (recur (z/right c) true (conj acc (z/string c)))
      :else                    (recur (z/right c) seen-params? acc))))

(defn- meta-skipped-zloc
  "Walk past `defn`, name, optional docstring, optional attr-map. Returns
   the zloc at the first non-meta sibling — a `:vector` for single-arity, a
   `:list` for multi-arity, or nil if shape is unrecognized."
  [form-text]
  (loop [c          (some-> form-text z/of-string z/down z/right) ;; past 'defn
         past-name? false
         past-doc?  false
         past-meta? false]
    (cond
      (nil? c) nil
      (not (non-ws-node? c)) (recur (z/right c) past-name? past-doc? past-meta?)
      (not past-name?)       (recur (z/right c) true past-doc? past-meta?)
      (and (not past-doc?) (= :token (z/tag c)) (string? (rescue nil (z/sexpr c))))
      (recur (z/right c) past-name? true past-meta?)
      (and (not past-meta?) (= :map (z/tag c)))
      (recur (z/right c) past-name? past-doc? true)
      :else c)))

(defn- extract-arities
  "From `form-text`, return a vec of {:params-sexpr v :body-text str} — one
   entry per arity. Single-arity: one entry. Multi-arity: one per arity-list.
   Returns nil if shape is unrecognized."
  [form-text]
  (when-let [zloc (meta-skipped-zloc form-text)]
    (cond
      (= :vector (z/tag zloc))
      (let [params-vec (rescue nil (z/sexpr zloc))
            body-text  (->> (iterate z/right (z/right zloc))
                            (take-while some?)
                            (filter non-ws-node?)
                            (map z/string)
                            (str/join " "))]
        (when (vector? params-vec)
          [{:params-sexpr params-vec :body-text body-text}]))

      (= :list (z/tag zloc))
      (->> (iterate z/right zloc)
           (take-while some?)
           (filter #(= :list (z/tag %)))
           (mapv (fn [arity-list]
                   (let [params-zloc (->> (iterate z/right (z/down arity-list))
                                          (take-while some?)
                                          (filter non-ws-node?)
                                          first)
                         params-vec  (rescue nil (z/sexpr params-zloc))]
                     {:params-sexpr params-vec
                      :body-text    (arity-list-body-text arity-list)}))))

      :else nil)))

(defn parse-inlinable-defn
  "Validate `form-text` is an inlinable defn and extract its shape. Returns
   one of:

   - SINGLE fixed-arity (regression shape, preserved verbatim):
       {:short-name str :params [str] :body-text str}

   - MULTI-arity OR variadic (new shape):
       {:short-name str :arities [{:params [str] :body-text str :variadic? bool
                                   [:rest str]} ...]}

   - REFUSAL:
       {:error kw :reason str}  ;; LOUD reverse-report (honesty axiom).

   Refuses non-defn, destructured params, `:pre`/`:post` maps, empty bodies,
   self-recursion, and (post-extension) more than one variadic arity."
  [form-text]
  (let [form (rescue ::unreadable (read-string form-text))]
    (cond
      (= form ::unreadable) {:error :unreadable :reason "form did not parse"}
      (not (seq? form))     {:error :not-a-form :reason "form is not a list"}
      (not (#{"defn" "defn-"} (some-> (first form) name)))
      {:error :not-a-defn :reason (str "head is not defn/defn-: "
                                       (some-> (first form) name))}

      :else
      (let [[_ nm & more] form
            more (cond->> more (string? (first more)) rest)   ;; docstring
            more (cond->> more (map? (first more))   rest)]   ;; attr-map
        (cond
          (not (symbol? nm))
          {:error :no-name :reason "defn missing a name symbol"}

          :else
          (let [arity-sexprs (cond
                               (vector? (first more))
                               [{:params (first more) :body (rest more)}]
                               (every? seq? more)
                               (mapv (fn [a] {:params (first a) :body (rest a)}) more)
                               :else nil)
                arities-text (extract-arities form-text)
                prepost?     (fn [{:keys [body]}]
                               (and (map? (first body))
                                    (or (:pre (first body)) (:post (first body)))))
                empty-body?  (fn [{:keys [body]}] (empty? body))
                recurs?      (fn [{:keys [body]}]
                               (some #(and (symbol? %) (= (name %) (name nm)))
                                     (tree-seq coll? seq body)))]
            (cond
              (or (nil? arity-sexprs) (nil? arities-text)
                  (not= (count arity-sexprs) (count arities-text)))
              {:error  :multi-arity-or-malformed
               :reason "could not extract a consistent arity shape"}

              (some prepost? arity-sexprs)
              {:error :prepost-map :reason ":pre/:post maps forbidden"}

              (some empty-body? arity-sexprs)
              {:error :empty-body :reason "arity has no body forms"}

              (some recurs? arity-sexprs)
              {:error :recursive :reason "self-reference in body"}

              :else
              (let [validated (mapv (fn [{:keys [params-sexpr body-text]}]
                                      (let [pv (validate-params-vec params-sexpr)]
                                        (if (:error pv)
                                          pv
                                          (assoc pv :body-text body-text))))
                                    arities-text)
                    err       (first (filter :error validated))]
                (cond
                  err err

                  (> (count (filter :variadic? validated)) 1)
                  {:error  :multi-arity-or-malformed
                   :reason "more than one variadic arity"}

                  ;; Single fixed-arity → backward-compat shape.
                  (and (= 1 (count validated))
                       (not (:variadic? (first validated))))
                  {:short-name (name nm)
                   :params     (:params (first validated))
                   :body-text  (:body-text (first validated))}

                  :else
                  {:short-name (name nm)
                   :arities    (mapv #(select-keys % [:params :variadic? :rest :body-text])
                                     validated)})))))))))
