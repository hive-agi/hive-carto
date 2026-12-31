;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.ns-context
  "ONE builder for {:ns-name :aliases :refers} from a namespace's SOURCE.

   hive-shape.parse.forms is the parse authority, but its `ns-alias-map`
   returns aliases only — every consumer that also needs :refers re-derived
   the whole thing, and three copies existed. A divergence here produces
   WRONG EDGES rather than missing ones, which is the expensive direction.

   Leaf by construction: hive-shape + hive-dsl.result and nothing else, so
   both the scan path and the mallify path can depend on it without either
   depending on the other."
  (:require [hive-shape.parse.forms :as shape-forms]
            [hive-dsl.result :as r]))

(defn ns-context
  "Extract {:ns-name str|nil :aliases {alias-str ns-str} :refers {refer-str ns-str}}
   from `source` by parsing its ns declaration.

   Both maps are keyed by STRING, not symbol — hive-shape's declared shape is
   `:requires [{:ns str :as str|nil :refer [str]|nil}]` and this carries those
   through unchanged. Measured:

     {:ns-name \"acme.core\"
      :aliases {\"str\" \"clojure.string\"}
      :refers  {\"f\" \"acme.dep\" \"g\" \"acme.dep\"}}

   Total: :ns-name nil + empty maps when there is no ns form, the source does
   not parse, or the parse throws. A prefix-list require contributes no
   alias/refer entry — a miss, never a false edge. A blank `:as` is rejected
   rather than recorded as an empty-string alias."
  [source]
  (or (r/rescue nil
        (when-let [decl (shape-forms/extract-ns-declaration source)]
          (let [reqs (:requires decl)]
            {:ns-name (:ns-name decl)
             :aliases (into {} (keep (fn [{:keys [ns as]}]
                                       (when (seq as) [as ns])))
                            reqs)
             :refers  (into {} (mapcat (fn [{:keys [ns refer]}]
                                         (map (fn [s] [s ns]) refer)))
                            reqs)})))
      {:ns-name nil :aliases {} :refers {}}))
