;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.status-schema
  "Malli value-objects for the scan-status view layer. Pure data; no requires.")

(def ChildView
  "One child project's rendered status row. Open map — renderers attach
   phase/progress/ETA keys freely; only identity + status are contractual.
   File counters are bounded to the real scan domain (a scope is ~1e3
   files; 1e6 is generous) so aggregate folds stay in long range."
  [:map
   [:scope :string]
   [:status :string]
   [:files-seen {:optional true} [:int {:min 0 :max 1000000}]]
   [:files-total {:optional true} [:int {:min 0 :max 1000000}]]])

(def FannedOutInput
  "Input to render-fanned-out. Internal plan shape — closed.
   :children are the child project-ids; :child-views their rendered rows
   (positionally independent — the fold is total on unaligned inputs).
   Clock fields are epoch millis, bounded to [1970, 2100]."
  (let [epoch-ms [:int {:min 0 :max 4102444800000}]]
    [:map {:closed true}
     [:project-id :string]
     [:children [:vector :string]]
     [:child-views [:vector ChildView]]
     [:now-ms epoch-ms]
     [:scheduled-at {:optional true} [:maybe epoch-ms]]]))

(def FannedOutView
  "Output of render-fanned-out. Closed — every key accounted for.
   :progress-pct is intentionally NOT bounded to [0,100]: child rows may
   report seen > total mid-scan and the fold does not clamp."
  [:map {:closed true}
   [:scope :string]
   [:status [:= "fanned-out"]]
   [:children-total [:int {:min 0}]]
   [:children-summary [:map-of :keyword [:int {:min 0}]]]
   [:children [:vector ChildView]]
   [:message :string]
   [:elapsed-ms {:optional true} :int]
   [:files-seen {:optional true} [:int {:min 0}]]
   [:files-total {:optional true} [:int {:min 1}]]
   [:progress-pct {:optional true} [:int {:min 0}]]])
