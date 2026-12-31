(ns hive-carto.cartography.formulas.emit.names
  (:require [clojure.string :as str]
            [malli.core :as m]))

(declare camel->kebab kebab->pascal derive-names adapter-names args-str method-kw method-in-forms)

(defn camel->kebab
  "PascalCase/camelCase string -> kebab-case string."
  [s]
  (-> s
      (str/replace #"([a-z0-9])([A-Z])" "$1-$2")
      (str/lower-case)))

(defn kebab->pascal
  "kebab-case string -> PascalCase string."
  [s]
  (->> (str/split s #"-")
       (map str/capitalize)
       (apply str)))

(defn derive-names
  "Formula bindings -> ?var substitution names. Base: :base-ns :base-path
   :src-dir :test-dir. With :port-name (dip-port): adds :port-sym :port-name
   :port-kw. With :multi-name (multi-dispatch): adds :multi-name. With
   :fn-name (effect-boundary): adds :fn-name. With :adt-name (adt-sum): adds
   :adt-name."
  [bindings]
  (let [base {:base-ns (:base-ns bindings)
              :base-path (:base-path bindings)
              :src-dir (or (:src-dir bindings) "src")
              :test-dir (or (:test-dir bindings) "test")}
        base (if-let [port (:port-name bindings)]
               (let [port-sym (str port)
                     port-name (camel->kebab port-sym)]
                 (assoc base
                        :port-sym port-sym
                        :port-name port-name
                        :port-kw (keyword (:base-ns bindings) port-name)))
               base)]
    (cond-> base
      (:multi-name bindings) (assoc :multi-name (str (:multi-name bindings)))
      (:fn-name bindings)    (assoc :fn-name (str (:fn-name bindings)))
      (:adt-name bindings)   (assoc :adt-name (str (:adt-name bindings))))))

(defn adapter-names
  "Merge per-adapter names (:adapter-key :adapter-sym :adapter-ns) into `names`."
  [names adapter]
  (let [adapter-key (name (:key adapter))]
    (merge names
           {:adapter-key adapter-key
            :adapter-sym (kebab->pascal adapter-key)
            :adapter-ns (str (:base-ns names) ".adapters." adapter-key)})))

(defn args-str
  [args]
  (apply str (map #(str " " %) args)))

(defn method-kw
  [method]
  (keyword (camel->kebab (str (:name method)))))

(defn method-in-forms
  "Per-arg input schema forms: [] for arity-0, [in-schema] for arity-1,
   :any-padded otherwise."
  [{:keys [args in-schema]}]
  (cond
    (empty? args) []
    (= 1 (count args)) [in-schema]
    :else (vec (repeat (count args) :any))))

(m/=> camel->kebab [:=> [:cat :string] :string])

(m/=> derive-names [:=> [:cat :map] :map])
