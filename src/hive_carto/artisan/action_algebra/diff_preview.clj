;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.diff-preview
  "Derived before/after SOURCE diff of an action plan.

   `action_plan` used to return counts and CartoPatch ops but never the
   rewritten code, so the agent paid a read_form round-trip to see what the
   plan would do. The lowered CartoPatch already carries the replacement text
   and the plan-time ctx :source carries the current text; this namespace
   derives the unified diff from the two (consequence-as-data before commit).

   Pure over a CartoPatch, a ctx map and a verbosity string: no IO. The diff
   text is bounded by the `:verbosity` knob and says what it cut."
  (:require [clojure.string :as str]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.carto-editing.file-diff :as fdiff]
            [malli.core :as m]
            [hive-carto.artisan.carto.algebra.schema :as ps]))

(def diff-char-bounds
  "Character bound of the derived diff text per `:verbosity` knob. `summary`
   carries no diff (counts only); `diff` is the token-cheap default; `full`
   rides the file-diff ceiling."
  {"summary" 0
   "diff"    4000
   "full"    fdiff/max-diff-chars})

(defn op-form-change
  "Before/after SOURCE of the one form an atomic op rewrites, derived from the
   plan-time ctx :source and the op's own text. nil for ops that carry no form
   body (requires, aliases, EDN edits): those stay in :operations. The absent
   side of an insert or delete is the empty string so the diff reads as pure
   additions or removals."
  [ctx op]
  (let [qn   (patch/op-qn op)
        cur  (get-in ctx [:source qn])
        file (or (patch/op-file op) (get-in ctx [:file-of qn]) qn)]
    (case (:adt/variant op)
      :patch/replace-form (when (and cur (string? (:new-body op)))
                            {:path file :before cur :after (:new-body op)})
      :patch/delete-form  (when cur {:path file :before cur :after ""})
      :patch/insert-form  (when (string? (:body op))
                            {:path (:file op) :before "" :after (:body op)})
      nil)))

(defn derived-diff
  "Derived before/after SOURCE diff of a plan: unified diff text of every form
   the lowered CartoPatch rewrites (consequence-as-data before commit, no
   read_form round-trip). Bounded by the `:verbosity` knob (summary | diff |
   full; anything else reads as diff); what is cut is stated. nil when the knob
   is `summary` or no op carries a form body."
  [p ctx verbosity]
  (let [limit (get diff-char-bounds verbosity (get diff-char-bounds "diff"))
        rows  (when (pos? limit)
                (->> (patch/flatten-patch p)
                     (keep #(op-form-change ctx %))
                     (keep (fn [{:keys [path before after]}]
                             (fdiff/unified-diff path before after)))))]
    (when (seq rows)
      (let [text (str/join "\n" rows)
            cut? (> (count text) limit)]
        {:diff       (if cut?
                       (str (subs text 0 limit) "\n... diff truncated, "
                            (- (count text) limit) " more chars")
                       text)
         :truncated? cut?
         :forms      (count rows)}))))

(def ^:private PreviewCtx
  "The plan-time ctx keys the diff reads. Generates over the same qn pool
   `FormOp` draws from, so the current text is usually found."
  [:map
   [:source {:optional true} [:map-of [:string {:gen/elements ["a/x" "a/y"]}]
                              [:string {:gen/elements ["(defn x [] 0)" "(defn x []\n  0)"]}]]]
   [:file-of {:optional true} [:map-of [:string {:gen/elements ["a/x"]}] :string]]])

(def ^:private FormOp
  "An atomic op, generated with the payloads `op-form-change` reads, so the
   replace, delete and insert branches all occur."
  [:and {:gen/schema [:tuple [:enum :patch/replace-form :patch/delete-form :patch/insert-form :patch/add-require]
                      [:enum "a/x" "a/y"] [:enum "(defn x [] 1)" "(defn x [] 2)"]]
         :gen/fmap (fn [[v qn body]]
                     (patch/carto-patch v (case v
                                            :patch/replace-form {:qn qn :new-body body}
                                            :patch/delete-form {:qn qn}
                                            :patch/insert-form {:file "/t/a.clj" :body body :after nil}
                                            :patch/add-require {:file "/t/a.clj" :ns "b"})))}
   ps/Patch])

(m/=> op-form-change [:=> [:cat PreviewCtx FormOp]
                      [:maybe [:map [:path [:maybe :string]] [:before :string] [:after :string]]]])
(m/=> derived-diff [:=> [:cat [:and {:gen/schema [:vector {:max 4} FormOp]
                                     :gen/fmap #(apply patch/concat-patch %)}
                               ps/Patch]
                         PreviewCtx [:maybe [:string {:gen/elements ["summary" "diff" "full" "other"]}]]]
                    [:maybe [:map [:diff :string] [:truncated? :boolean] [:forms [:int {:min 1}]]]]])
