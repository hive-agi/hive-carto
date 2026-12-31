(ns hive-carto.cartography.scan.render.schema
  "Malli value objects for the hiccup render-parser adapter (ICartoParser #1).

   The bottom (types) layer of the render subsystem. These schemas are the single
   source: they drive the `m/=>` contracts on the pure fns AND the synthesized
   hive-schemas.test coverage.

   Contract only; rationale + design in hive memory.")

(def Dialect
  "Recognised hiccup dialects. :reagent is the dominant runtime consumer; the
   other four are the compile-time libraries studied to derive the grammars."
  [:enum :reagent :sablono :hicada :helix :uix])

(def Family
  "Syntactic family a dialect belongs to. `:vector-hiccup` = [:tag attrs? & kids]
   /[comp attrs? & kids]; `:dollar-macro` = ($ head props? & kids)."
  [:enum :vector-hiccup :dollar-macro])

(def DialectDescriptor
  "One data row of the dialect registry (the DIP profile). A dialect is DATA:
   adding one = conj a row, zero logic change (OCP)."
  [:map {:closed true}
   [:dialect Dialect]
   [:family Family]
   [:ns-markers [:set :string]]
   [:symbol-head-is-component? :boolean]
   [:dollar-syms {:optional true} [:set :string]]])

(def RenderRef
  "Pre-resolution render reference: owner component renders target component,
   both as qualified-name strings (resolved to entry-ids downstream). `:dynamic?`
   marks a computed/unresolvable head (lower confidence)."
  [:map {:closed true}
   [:owner-qn :string]
   [:target-qn :string]
   [:dynamic? {:optional true} :boolean]
   [:head-form {:optional true} :string]])

(def ElementUsage
  "A keyword-element usage inside a component body: the HTML-ish tag plus its
   id/class sugar and the keyword prop keys it was given."
  [:map {:closed true}
   [:owner-qn :string]
   [:tag :string]
   [:id {:optional true} [:maybe :string]]
   [:classes {:optional true} [:vector :string]]
   [:prop-keys {:optional true} [:vector :string]]])

(def RenderTree
  "Per-file recognizer output (pre-resolution)."
  [:map {:closed true}
   [:ns-name [:maybe :string]]
   [:refs [:sequential RenderRef]]
   [:element-usages [:sequential ElementUsage]]])

(def NameToId
  "Scan resolution index: qualified-name -> KG entry-id (mirrors scan.edge/NameToId)."
  [:map-of :string :string])

(def CollectedRenderEdge
  "Post-resolution render edge emitted by collect-render-edges — a SIBLING of
   scan.edge/CollectedEdge (leaves that frozen enum untouched). :from/:to are
   KG entry-ids; feeds ->kg-edge-tx unchanged (relation is pass-through)."
  [:map {:closed true}
   [:from :string]
   [:to :string]
   [:relation [:enum :renders]]
   [:source-type [:enum :hiccup-render]]
   [:confidence number?]])
