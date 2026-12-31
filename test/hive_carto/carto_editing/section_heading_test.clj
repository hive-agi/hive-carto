;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.carto-editing.section-heading-test
  "The second delete-form comment opt-in: a ;;; heading goes with the form
   only when the form is the section's sole content."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-carto.carto-editing.leading-comments :as comments]
            [hive-carto.carto-editing.patch-apply :as apply]
            [hive-carto.cartography.handlers.refactor-tx :as tx]
            [hive-dsl.result :as r]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private target "(defn target [] 1)\n")

(defn- prune
  "Prune `source` as a delete of its single `target` form would, with the
   form's line already removed from the preview."
  [{:keys [source section-heading?]}]
  (let [lines   (str/split-lines source)
        line    (inc (.indexOf ^java.util.List lines (str/trim-newline target)))
        preview (str/replace-first source target "")]
    (:new-content
     (comments/prune-attached source
                              {:deleted-lines [line line] :new-content preview}
                              {:section-heading? section-heading?}))))

(def ^:private examples
  {:sole-adjacent
   {:section-heading? true
    :source (str "(ns demo)\n\n;;; Section\n" target "\n;;; Next\n(defn kept [] 2)\n")}
   :sole-banner-gap-and-doc
   {:section-heading? true
    :source (str "(ns demo)\n\n;;; ====\n;;; Section\n;;; ====\n\n;; doc\n" target)}
   :flag-off
   {:section-heading? false
    :source (str "(ns demo)\n\n;;; Section\n" target "\n;;; Next\n(defn kept [] 2)\n")}
   :shared-heading
   {:section-heading? true
    :source (str "(ns demo)\n\n;;; Section\n" target "(defn other [] 2)\n")}
   :shared-heading-own-doc
   {:section-heading? true
    :source (str "(ns demo)\n\n;;; Section\n;; doc\n" target "\n(defn other [] 2)\n")}
   :followed-by-prose
   {:section-heading? true
    :source (str "(ns demo)\n\n;;; Section\n" target "\n;; a note about the section\n")}
   :prose-between
   {:section-heading? true
    :source (str "(ns demo)\n\n;;; Section\n;; section prose\n\n" target)}
   :file-leading
   {:section-heading? true
    :source (str ";;; licence\n" target "\n;;; Next\n(ns demo)\n")}})

(deftrifecta sole-section-heading-pruning prune
  {:golden-path "test/golden/hive-carto/section-heading.edn"
   :cases examples
   :gen (gen/elements (vec (vals examples)))
   :num-tests 20
   :pred (fn [out]
           (and (string? out)
                (not (str/includes? out "target"))
                ;; No other form and no other section is ever lost.
                (or (not (str/includes? out "defn"))
                    (str/includes? out "(defn kept [] 2)")
                    (str/includes? out "(defn other [] 2)"))))
   :mutations [["never-takes-the-heading"
                (fn [example] (prune (assoc example :section-heading? false)))]
               ["takes-every-heading-above"
                (fn [{:keys [source]}]
                  (->> (str/split-lines (str/replace-first source target ""))
                       (remove (fn [line] (str/starts-with? line ";;;")))
                       (map (fn [line] (str line "\n")))
                       (apply str)))]]})

(deftest a-heading-with-another-form-under-it-is-never-removed
  (doseq [k [:shared-heading :shared-heading-own-doc :followed-by-prose
             :prose-between :file-leading :flag-off]]
    (is (str/includes? (prune (examples k))
                       (if (= k :file-leading) ";;; licence" ";;; Section"))
        (str k))))

(deftest a-sole-heading-goes-with-its-form
  (is (= "(ns demo)\n\n\n;;; Next\n(defn kept [] 2)\n"
         (prune (:sole-adjacent examples))))
  (is (= "(ns demo)\n\n"
         (prune (:sole-banner-gap-and-doc examples))))
  (is (= "(ns demo)\n\n;;; Section\n\n(defn other [] 2)\n"
         (prune (:shared-heading-own-doc examples)))))

(deftest delete-flags-carry-only-literal-true
  (is (= {} (comments/delete-flags {:with-section-heading? "true"})))
  (is (= {:with-section-heading? true}
         (comments/delete-flags {:with-section-heading? true
                                 :with-leading-comments? false})))
  (is (= {:with-leading-comments? true :with-section-heading? true}
         (comments/delete-flags {:with-leading-comments? true
                                 :with-section-heading? true}))))

(def ^:private patch-sources
  {:sole   "(ns comment.example)\n\n;;; Lonely section\n;; owned by target\n(defn target [] 1)\n\n;;; Next section\n(defn retained [] 2)\n"
   :shared "(ns comment.example)\n\n;;; Shared section\n;; owned by target\n(defn target [] 1)\n(defn retained [] 2)\n"})

(defn- delete-through-patch
  [{:keys [layout with-section-heading?]}]
  (let [file (doto (java.io.File/createTempFile "section-heading-" ".clj")
               .deleteOnExit)
        _    (spit file (patch-sources layout))
        p    ((deref #'tx/spec->patch)
              {:op :delete-form :qn "comment.example/target"
               :file (.getAbsolutePath file)
               :with-leading-comments? true
               :with-section-heading? with-section-heading?} 0)
        result  (apply/execute-op! p)
        content (slurp file)]
    {:ok?      (r/ok? result)
     :flag     (:with-section-heading? p)
     :heading? (str/includes? content ";;; Lonely section")
     :shared?  (str/includes? content ";;; Shared section")
     :doc?     (str/includes? content ";; owned by target")
     :kept?    (str/includes? content "(defn retained [] 2)")
     :next?    (or (= layout :shared) (str/includes? content ";;; Next section"))}))

(def ^:private patch-cases
  {:sole-on    {:layout :sole :with-section-heading? true}
   :sole-off   {:layout :sole :with-section-heading? false}
   :shared-on  {:layout :shared :with-section-heading? true}})

(defn- delete-target!
  "Content of a temp file holding `source` after a delete-form of
   comment.example/target carrying exactly `flags`, through the patch path."
  [source flags]
  (let [file (doto (java.io.File/createTempFile "section-heading-" ".clj")
               .deleteOnExit)
        _    (spit file source)
        p    ((deref #'tx/spec->patch)
              (merge {:op :delete-form :qn "comment.example/target"
                      :file (.getAbsolutePath file)}
                     flags)
              0)]
    (is (r/ok? (apply/execute-op! p)))
    (slurp file)))

(def ^:private both-flags
  {:with-leading-comments? true :with-section-heading? true})

(deftest the-heading-flag-alone-leaves-the-forms-own-comments
  (is (= "(ns comment.example)\n\n;;; Shared section\n;; owned by target\n(defn retained [] 2)\n"
         (delete-target! (:shared patch-sources) {:with-section-heading? true}))
      "a shared heading is kept, and so is the ;; block nobody asked to remove")
  (is (= "(ns comment.example)\n\n;;; Lonely section\n;; owned by target\n;;; Next section\n(defn retained [] 2)\n"
         (delete-target! (:sole patch-sources) {:with-section-heading? true}))
      "the form's ;; block stays, and the heading it sits under stays with it")
  (is (= "(ns comment.example)\n\n;;; Next section\n(defn retained [] 2)\n"
         (delete-target! "(ns comment.example)\n\n;;; Lonely section\n\n(defn target [] 1)\n\n;;; Next section\n(defn retained [] 2)\n"
                         {:with-section-heading? true}))
      "with no ;; block in between, the heading flag alone takes a sole heading"))

(deftest a-sibling-on-the-forms-last-line-keeps-the-heading
  (is (= "(ns comment.example)\n\n;;; Section\n(def other 2)\n"
         (delete-target! "(ns comment.example)\n\n;;; Section\n(defn target [] 1) (def other 2)\n"
                         both-flags))))

(deftest a-deeper-sub-heading-is-still-the-same-section
  (is (= "(ns comment.example)\n\n;;; Section\n;;;; deeper sub heading of Section\n(def sub 1)\n"
         (delete-target! "(ns comment.example)\n\n;;; Section\n(defn target [] 1)\n\n;;;; deeper sub heading of Section\n(def sub 1)\n"
                         both-flags))
      "a ;;;; sub-section with a form keeps the ;;; heading above it")
  (is (= "(ns comment.example)\n\n;;; Section\n(def a 1)\n\n;;; Next\n(def k 1)\n"
         (delete-target! "(ns comment.example)\n\n;;; Section\n(def a 1)\n\n;;;; Sub\n(defn target [] 1)\n\n;;; Next\n(def k 1)\n"
                         both-flags))
      "a sole ;;;; sub-heading goes when a shallower heading follows")
  (is (= "(ns comment.example)\n\n;;;;;;;;\n;;; Next\n;;;;;;;;\n(def k 1)\n"
         (delete-target! "(ns comment.example)\n\n;;; Lonely\n(defn target [] 1)\n\n;;;;;;;;\n;;; Next\n;;;;;;;;\n(def k 1)\n"
                         both-flags))
      "a banner rule above the next heading does not read as a deeper level"))

(deftest a-heading-with-no-form-above-it-is-the-files
  (doseq [[source kept] [["\n;;; File heading\n(defn target [] 1)\n" ";;; File heading"]
                         ["#!/usr/bin/env bb\n;;; Script heading\n\n(defn target [] 1)\n" ";;; Script heading"]
                         [";; Copyright\n\n;;; File heading\n\n(defn target [] 1)\n" ";;; File heading"]]]
    (let [after (delete-target! source both-flags)]
      (is (str/includes? after kept) (pr-str source))
      (is (not (str/includes? after "target")) (pr-str source)))))

(deftrifecta opt-in-section-heading-delete delete-through-patch
  {:golden-path "test/golden/hive-carto/section-heading-patch.edn"
   :cases patch-cases
   :gen (gen/elements (vec (vals patch-cases)))
   :num-tests 9
   :pred (fn [{:keys [ok? doc? kept? next?]}]
           (and ok? (not doc?) kept? next?))
   :mutations [["ignores-the-flag"
                (fn [example]
                  (delete-through-patch (assoc example :with-section-heading? false)))]
               ["takes-a-shared-heading"
                (fn [example]
                  (assoc (delete-through-patch example) :shared? false))]]})
