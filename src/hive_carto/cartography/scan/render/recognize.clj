(ns hive-carto.cartography.scan.render.recognize
  "Pure hiccup recognizer + render-edge resolver. Walks a source file's
   rewrite-clj node tree and, per component-defining top-level form, emits
   RenderRefs (owner renders target) + ElementUsages (keyword elements). Two
   syntactic families are handled by IFormRecognizer strategy records
   (VectorHiccupRecognizer / DollarMacroRecognizer). No IO.

   Target qns resolve against the file's ns + :require alias/refer map; local or
   unresolvable heads self-filter downstream in name->id (=> misses, never false
   edges). arglist/binding/arity vectors are skipped so params never masquerade
   as components. Rationale: an earlier design decision."
  (:require [clojure.string :as str]
            [hive-carto.cartography.scan.render.protocol :as p]
            [hive-carto.cartography.scan.render.schema :as rs]
            [hive-dsl.result :as r]
            [hive-shape.parse.forms :as shape-forms]
            [malli.core :as m]
            [rewrite-clj.node :as n]
            [rewrite-clj.zip :as z]
            [hive-shape.parse.meta :as pmeta]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-carto.cartography.ns-context :as nsctx]))

;; ------------------------------------------------------------- node helpers

(defn- node-sexpr [nd] (try (n/sexpr nd) (catch Exception _ nil)))

(defn- inner-children
  "Non-whitespace/comment child nodes of an inner node, else nil."
  [nd]
  (when (n/inner? nd) (remove n/whitespace-or-comment? (n/children nd))))

;; ------------------------------------------------------------- form vocab

(def ^:private def-forms
  "Top-level heads that DEFINE a (possibly hiccup-rendering) component/owner."
  '#{defn defn- defnc defnc- defui defcomponent defhtml defelem def defmethod
     defview defcard})

(def ^:private arglist-forms
  "Heads whose first vector child is an ARGLIST (params, not hiccup)."
  '#{defn defn- defnc defnc- defui defcomponent defhtml defelem defmethod fn fn*})

(def ^:private binding-forms
  "Heads whose first vector child is a BINDING vector (not hiccup)."
  '#{let let* loop for doseq binding when-let if-let when-some if-some
     with-open with-local-vars letfn with-redefs doall})

;; ------------------------------------------------------------- ns context

(defn ns-context
  "Extract {:ns-name str|nil :aliases {alias->ns} :refers {sym->ns}} from `source`.

   Delegates to cartography.ns-context — ONE builder for this shape; see that
   namespace for the contract."
  [source]
  (nsctx/ns-context source))

(defn- resolve-qn
  "Resolve a component head symbol to a fully-qualified name string via the file's
   alias/refer map; bare symbols assume same-ns."
  [sym {:keys [ns-name aliases refers]}]
  (let [s (str sym)]
    (if-let [i (str/index-of s "/")]
      (let [al (subs s 0 i) nm (subs s (inc i))]
        (str (get aliases al al) "/" nm))
      (if-let [rns (get refers s)]
        (str rns "/" s)
        (when ns-name (str ns-name "/" s))))))

;; ------------------------------------------------------------- tag sugar

(defn parse-tag
  "Parse a hiccup element keyword into {:tag :id :classes}. :div.a.b#i ->
   {:tag \"div\" :id \"i\" :classes [\"a\" \"b\"]}. Leading #/. defaults tag to \"div\"."
  [kw]
  (let [s (subs (str kw) 1)]
    (reduce (fn [m t]
              (cond
                (str/starts-with? t "#") (assoc m :id (subs t 1))
                (str/starts-with? t ".") (update m :classes (fnil conj []) (subs t 1))
                :else (assoc m :tag t)))
            {:tag "div"} (re-seq #"[#.]?[^#.]+" s))))

(defn- prop-keys-of
  "Keyword prop keys (as strings) of the first map node in `nodes`, else nil."
  [nodes]
  (when-let [mnode (let [f (first nodes)] (when (and f (= :map (n/tag f))) f))]
    (->> (inner-children mnode)
         (partition-all 2)
         (map (comp node-sexpr first))
         (filter keyword?)
         (mapv str))))

;; ------------------------------------------------------------- classify

(defn- add-element [acc owner tag-kw after-head]
  (let [{:keys [tag id classes]} (parse-tag tag-kw)
        pks (prop-keys-of after-head)]
    (update acc :element-usages conj
            (cond-> {:owner-qn owner :tag tag}
              id            (assoc :id id)
              (seq classes) (assoc :classes classes)
              (seq pks)     (assoc :prop-keys pks)))))

(defn- add-ref [acc owner target-sym head-node ctx]
  (if-let [tqn (resolve-qn target-sym ctx)]
    (update acc :refs conj
            (cond-> {:owner-qn owner :target-qn tqn}
              head-node (assoc :head-form (n/string head-node))))
    acc))

(defn- classify-vector [kids ctx owner acc]
  (let [d    (:dialect ctx)
        head (first kids)
        hs   (node-sexpr head)
        itag (p/interop-tag d)]
    (cond
      (and itag (= hs itag))
      (let [t (some-> (second kids) node-sexpr)]
        (if (symbol? t) (add-ref acc owner t (second kids) ctx) acc))
      (keyword? hs) (add-element acc owner hs (rest kids))
      (and (symbol? hs) (p/component-symbol? d hs)) (add-ref acc owner hs head ctx)
      :else acc)))

(defn- dollar-head? [kids dialect]
  (let [h (some-> (first kids) node-sexpr) ms (p/macro-heads dialect)]
    (boolean (and h ms (contains? ms (str h))))))

(defn- classify-dollar [kids ctx owner acc]
  (let [d    (:dialect ctx)
        head (second kids)
        hs   (node-sexpr head)]
    (cond
      (keyword? hs) (add-element acc owner hs (drop 2 kids))
      (and (symbol? hs) (p/component-symbol? d hs)) (add-ref acc owner hs head ctx)
      :else acc)))

;; ------------------------------------------------------------- recognizers

(defrecord VectorHiccupRecognizer []
  p/IFormRecognizer
  (recognize-form [_ node ctx owner acc]
    (if (= :vector (n/tag node))
      (classify-vector (inner-children node) ctx owner acc)
      acc)))

(defrecord DollarMacroRecognizer []
  p/IFormRecognizer
  (recognize-form [_ node ctx owner acc]
    (if (and (= :list (n/tag node)) (dollar-head? (inner-children node) (:dialect ctx)))
      (classify-dollar (inner-children node) ctx owner acc)
      acc)))

(def ^:private recognizer-for-family
  {:vector-hiccup (->VectorHiccupRecognizer)
   :dollar-macro  (->DollarMacroRecognizer)})

;; ------------------------------------------------------------- walk

(defn- skip-vectors
  "Set of child :vector nodes that are params/binding/arity vectors — NOT hiccup,
   though still recursed for hiccup in their values."
  [tag kids]
  (when (= :list tag)
    (let [head (some-> (first kids) node-sexpr)]
      (cond
        (or (contains? arglist-forms head) (contains? binding-forms head))
        (some-> (first (filter #(= :vector (n/tag %)) kids)) hash-set)
        (= :vector (some-> (first kids) n/tag)) #{(first kids)}
        :else nil))))

(defn- walk [recognizer node ctx owner acc skip-self?]
  (if-not (n/inner? node)
    acc
    (let [tag  (n/tag node)
          kids (inner-children node)
          acc' (if skip-self? acc (p/recognize-form recognizer node ctx owner acc))
          skip (skip-vectors tag kids)]
      (reduce (fn [a c] (walk recognizer c ctx owner a (boolean (and skip (skip c)))))
              acc' (n/children node)))))

;; ------------------------------------------------------------- entry

(defn- owner-name [form-kids]
  (some (fn [x] (when (symbol? x) (str x))) (map node-sexpr (rest form-kids))))

(defn- dispatch-text
  "Raw source text of a defmethod's dispatch literal, or nil. Read as TEXT so an
   auto-resolved `::alias/kw` reaches the address the way the index stores it."
  [form-node]
  (r/rescue nil
    (pmeta/extract-dispatch-val (z/down (z/of-node form-node)) :defmethod)))

(defn- owner-qn
  "Address of the form `form-node` defines under `ns-name`, synthesised by the
   same fn the scan index uses — so a defmethod owns `ns/name::dispatch` rather
   than collapsing onto its multifn. nil when the form names nothing."
  [ns-name head form-node form-kids]
  (when-let [nm (owner-name form-kids)]
    (digest/form->qn ns-name
                     (cond-> {:type (keyword (name head)) :name nm}
                       (= 'defmethod head)
                       (assoc :dispatch (dispatch-text form-node))))))

(defn recognize-source
  "Walk `source` under `dialect` and return a RenderTree {:ns-name :refs
   :element-usages}, attributing each ref/element to its enclosing component
   definition. Never throws."
  [source dialect]
  (let [{:keys [ns-name] :as nsctx} (ns-context source)
        ctx   (assoc nsctx :dialect dialect)
        recog (recognizer-for-family (p/family dialect))
        root  (try (z/root (z/of-string source)) (catch Exception _ nil))
        tops  (when root (filter #(and (n/inner? %) (= :list (n/tag %)))
                                 (n/children root)))
        base  {:ns-name ns-name :refs [] :element-usages []}]
    (if (and ns-name recog)
      (reduce
       (fn [acc form]
         (let [kids (inner-children form)
               head (some-> (first kids) node-sexpr)]
           (if (and (symbol? head) (contains? def-forms head))
             (if-let [qn (owner-qn ns-name head form kids)]
               (walk recog form ctx qn acc false)
               acc)
             acc)))
       base tops)
      base)))

;; ------------------------------------------------------------- resolver

(defn collect-render-edges
  "Resolve a seq of RenderTree into CollectedRenderEdge maps against `name->id`
   ({qn -> entry-id}). :renders / :hiccup-render; drops unresolved + self-loops.
   Pure — mirrors scan.edge/collect-edn-edges."
  [render-trees name->id]
  (reduce
   (fn [edges {:keys [refs]}]
     (reduce
      (fn [acc {:keys [owner-qn target-qn dynamic?]}]
        (let [fid (get name->id owner-qn)
              tid (get name->id target-qn)]
          (if (and fid tid (not= fid tid))
            (conj acc {:from fid :to tid :relation :renders
                       :source-type :hiccup-render
                       :confidence (if dynamic? 0.6 0.9)})
            acc)))
      edges refs))
   []
   render-trees))

(m/=> parse-tag [:=> [:cat :keyword]
                 [:map [:tag :string]
                  [:id {:optional true} :string]
                  [:classes {:optional true} [:vector :string]]]])
(m/=> recognize-source [:=> [:cat :string :any] rs/RenderTree])
(m/=> collect-render-edges
      [:=> [:cat [:sequential rs/RenderTree] rs/NameToId]
       [:sequential rs/CollectedRenderEdge]])
