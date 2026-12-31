(ns hive-carto.cartography.scan.render.dialect
  "Hiccup dialect records (IHiccupDialect) + selection. Each dialect is a record
   carrying its policy as behaviour (SOLID/OCP: a new dialect = a new record +
   a registry entry). :reagent is the dominant runtime idiom; sablono marks
   symbol-headed vectors NON-components (its compiler treats them as child seqs).
   Rationale: an earlier design decision."
  (:require [clojure.string :as str]
            [hive-carto.cartography.scan.render.protocol :as p]))

(defrecord ReagentDialect []
  p/IHiccupDialect
  (dialect-key [_] :reagent)
  (family [_] :vector-hiccup)
  (ns-markers [_] #{"reagent.core"})
  (macro-heads [_] nil)
  (interop-tag [_] :>)
  (component-symbol? [_ _] true))

(defrecord SablonoDialect []
  p/IHiccupDialect
  (dialect-key [_] :sablono)
  (family [_] :vector-hiccup)
  (ns-markers [_] #{"sablono.core"})
  (macro-heads [_] nil)
  (interop-tag [_] nil)
  (component-symbol? [_ _] false))

(defrecord HicadaDialect []
  p/IHiccupDialect
  (dialect-key [_] :hicada)
  (family [_] :vector-hiccup)
  (ns-markers [_] #{"hicada.compiler" "hicada.core"})
  (macro-heads [_] nil)
  (interop-tag [_] :>)
  (component-symbol? [_ _] true))

(defrecord HelixDialect []
  p/IHiccupDialect
  (dialect-key [_] :helix)
  (family [_] :dollar-macro)
  (ns-markers [_] #{"helix.core" "helix.dom"})
  (macro-heads [_] #{"$"})
  (interop-tag [_] nil)
  (component-symbol? [_ _] true))

(defrecord UixDialect []
  p/IHiccupDialect
  (dialect-key [_] :uix)
  (family [_] :dollar-macro)
  (ns-markers [_] #{"uix.core"})
  (macro-heads [_] #{"$"})
  (interop-tag [_] nil)
  (component-symbol? [_ _] true))

(def default-dialects
  "Ordered dialect instances; first whose :ns-markers appear in a file wins."
  [(->ReagentDialect) (->SablonoDialect) (->HicadaDialect) (->HelixDialect) (->UixDialect)])

(defn select-dialect
  "Return the first dialect in `dialects` whose ns-markers appear literally in
   `source`, else nil. Cheap substring gate. 1-arity uses default-dialects."
  ([source] (select-dialect default-dialects source))
  ([dialects source]
   (when (string? source)
     (some (fn [d] (when (some #(str/includes? source %) (p/ns-markers d)) d))
           dialects))))
