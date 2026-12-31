;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.form-insert-trifecta-test
  "Golden, property and mutation facets for the pure core of insert-form,
   `hive-carto.cartography.form-insert`. Every subject is a production var;
   every input is a value, so no case touches the filesystem."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.form-insert :as form-insert]))

;; =============================================================================
;; splice-at-form: line fidelity (review round 3, item 4)
;; =============================================================================

(def ^:private crlf-source
  "(ns f)\r\n(defn alpha [] 1)\r\n(defn beta [] 2)\r\n")

(def ^:private trailing-source
  "(ns f)\n(defn alpha [] 1)\n(defn beta [] 2)\n\n\n")

(defn- char-count [s ch] (count (filter #(= ch %) s)))

(defn- mark-counts
  "The [\\r-count \\n-count] a generated splice's marker block names, read back
   from the spliced output; nil when the marker is absent."
  [out]
  (when-let [at (str/index-of out "(def mark ")]
    (edn/read-string (subs out (+ at (count "(def mark "))))))

(def ^:private gen-splice-args
  "Arg vectors [source content form before?]: 1-4 one-line forms, LF or CRLF
   line ends, 0-3 trailing blank lines, an unterminated last line sometimes.
   The content block is a marker naming the SOURCE's own \\r and \\n counts,
   so the property can check them from the spliced output alone."
  (gen/let [n       (gen/choose 1 4)
            at      (gen/choose 1 n)
            crlf?   gen/boolean
            blank   (gen/choose 0 3)
            closed? gen/boolean
            before? gen/boolean]
    (let [eol    (if crlf? "\r\n" "\n")
          body   (str/join eol (map #(str "(def v" % " " % ")") (range n)))
          source (str body (when closed? eol) (apply str (repeat blank eol)))
          marker (str "(def mark " [(char-count source \return)
                                    (char-count source \newline)] ")")]
      [source marker {:line at :end-line at} before?])))

(defn- lossless-splice?
  "The splice adds exactly the block and ONE separating blank line (two \\n),
   and neither adds nor drops a single \\r, except that a CRLF source gets
   exactly one \\r per added \\n, so its endings never mix."
  [{:keys [new-content insert-line]}]
  (let [[returns newlines] (mark-counts new-content)]
    (and (pos-int? insert-line)
         (= (+ returns (if (pos? returns) 2 0)) (char-count new-content \return))
         (= (+ 2 newlines) (char-count new-content \newline))
         (= 1 (count (filter #(str/includes? % "(def mark ")
                             (str/split-lines new-content)))))))

(defn- split-lines-splice
  "The pre-fix splice (fdab7fd): str/split-lines drops each \\r and every
   trailing blank line. Kept as a mutant so the goldens prove they catch it."
  [source content {:keys [line end-line]} before?]
  (let [lines (vec (str/split-lines source))
        row   (if before? (dec line) end-line)]
    {:new-content (str (str/join "\n" (concat (subvec lines 0 row)
                                              (if before? [content ""] ["" content])
                                              (subvec lines row)))
                       (when (str/ends-with? source "\n") "\n"))
     :insert-line (if before? line (inc end-line))}))

(deftrifecta splice-at-form-fidelity
  hive-carto.cartography.form-insert/splice-at-form
  {:golden-path "test/golden/cartography/form-insert-splice.edn"
   :apply? true
   :cases {:crlf-after      [crlf-source "(def added 1)" {:line 2 :end-line 2} false]
           :crlf-before     [crlf-source "(def added 1)" {:line 2 :end-line 2} true]
           :trailing-after  [trailing-source "(def added 1)" {:line 3 :end-line 3} false]
           :trailing-before [trailing-source "(def added 1)" {:line 1 :end-line 1} true]
           :unterminated    ["(ns f)\n(defn alpha [] 1)" "(def added 1)"
                             {:line 2 :end-line 2} false]
           :multi-line-form ["(ns f)\n(defn alpha\n  []\n  1)\n(def z 0)\n" "(def added 1)"
                             {:line 2 :end-line 4} false]}
   :gen gen-splice-args
   :pred lossless-splice?
   :num-tests 100
   :mutations [["split-lines" split-lines-splice]
               ["no-separator" (fn [source content form before?]
                                 (update (split-lines-splice source content form before?)
                                         :new-content str/replace "\n\n" "\n"))]
               ["always-after" (fn [source content form _]
                                 (split-lines-splice source content form false))]]})

;; =============================================================================
;; plan: validate, resolve once, splice (review round 3, item 6)
;; =============================================================================

(def ^:private plan-source
  "(ns scene)\n(defn alpha [] 1)\n(defn beta [] 2)\n")

(def ^:private broken-source
  "(ns scene)\n(defn alpha [] 1)\n(defn beta [] 2\n")

(def ^:private plan-original
  "The production `plan`, held before any mutant replaces the var root, so a
   mutant can delegate to the real thing for everything it does not break."
  form-insert/plan)

(defn- plan-shape
  "What the golden pins: where the block landed and the whole new text, or
   every typed key of the refusal."
  [result]
  (if (r/ok? result)
    (select-keys (:ok result) [:insert-line :new-content])
    (select-keys (:error result) [:type :reason :field :message :candidates
                                  :duplicates :enclosing :suggestions])))

(def ^:private plan-palette
  "One-line forms and, for each, a spelling that names it uniquely in any
   file built from this palette."
  [["(defn alpha [x] x)"             "gen.scene/alpha"]
   ["(defn beta [x] x)"              "gen.scene/beta"]
   ["(def gamma 1)"                  "gen.scene/gamma"]
   ["(defmulti draw identity)"       "gen.scene/defmulti:draw"]
   ["(defmethod draw :circle [x] x)" "gen.scene/draw::circle"]
   ["(defmacro delta [] nil)"        "gen.scene/delta"]])

(def ^:private gen-plan-args
  "Arg vectors [file source new-body request] over files of 1-6 palette forms
   in any order, anchored on one of them by its unique spelling, in either
   direction. The new body names its own direction and the anchor's text, so
   the property can check from the output alone that the block landed right
   next to that exact form."
  (gen/let [shuffled (gen/shuffle plan-palette)
            n        (gen/choose 1 (count plan-palette))
            pick     (gen/choose 0 (dec n))
            before?  gen/boolean]
    (let [picked          (vec (take n shuffled))
          [target anchor] (picked pick)
          dir             (if before? 'inserted-before 'inserted-after)]
      ["/x/gen/scene.clj"
       (str "(ns gen.scene)\n" (str/join "\n" (map first picked)) "\n")
       (pr-str (list 'def dir target))
       {:direction (if before? :before :after) :anchor anchor :field :after}])))

(defn- lands-next-to-anchor?
  "The block sits immediately before or after the very form its body names,
   one blank line between them, and :insert-line points at it (before: the
   block; after: the separating blank line)."
  [result]
  (and (r/ok? result)
       (let [{:keys [new-content insert-line new-form-str]} (:ok result)
             lines           (vec (str/split-lines new-content))
             at              (dec insert-line)
             [_ dir target]  (edn/read-string new-form-str)]
         (case dir
           inserted-before (and (= new-form-str (get lines at))
                                (= "" (get lines (inc at)))
                                (= target (get lines (+ at 2))))
           inserted-after  (and (= "" (get lines at))
                                (= new-form-str (get lines (inc at)))
                                (= target (get lines (dec at))))
           false))))

(deftrifecta plan-insertion
  hive-carto.cartography.form-insert/plan
  {:golden-path "test/golden/cartography/form-insert-plan.edn"
   :apply? true
   :cases {:after                ["/x/scene.clj" plan-source "(def added 1)"
                                  {:direction :after :anchor "scene/alpha" :field :after}]
           :before               ["/x/scene.clj" plan-source "(def added 1)"
                                  {:direction :before :anchor "scene/beta" :field :before}]
           :eof                  ["/x/scene.clj" plan-source "(def added 1)"
                                  {:direction :after :anchor nil :field nil}]
           :unparseable-anchored ["/x/scene.clj" broken-source "(def added 1)"
                                  {:direction :after :anchor "scene/alpha" :field :after}]
           :unparseable-eof      ["/x/scene.clj" broken-source "(def added 1)"
                                  {:direction :after :anchor nil :field nil}]
           :unbalanced-body      ["/x/scene.clj" plan-source "(def added"
                                  {:direction :after :anchor "scene/alpha" :field :after}]
           :missing              ["/x/scene.clj" plan-source "(def added 1)"
                                  {:direction :after :anchor "scene/missing" :field :qn}]
           :form-text            ["/x/scene.clj" plan-source "(def added 1)"
                                  {:direction :before :anchor "(defn beta [] 2)" :field :before}]
           :nested               ["/x/rc/core.cljc"
                                  "(ns rc.core)\n\n#?(:clj (defn bar [] 1))\n\n(defn baz [] 2)\n"
                                  "(def added 1)"
                                  {:direction :before :anchor "rc.core/bar" :field :qn}]}
   :xf plan-shape
   :gen gen-plan-args
   :pred lands-next-to-anchor?
   :num-tests 100
   :mutations [["resolve-before-validate"
                ;; fdab7fd resolved the anchor first, so an unparseable file
                ;; answered "anchor not found".
                (fn [file source new-body request]
                  (let [out (plan-original file source new-body request)]
                    (if (and (:anchor request)
                             (= :carto/source-unparseable (get-in out [:error :type])))
                      (r/err {:type :carto/anchor-not-found :field (:field request)})
                      out)))]
               ["always-eof"
                (fn [file source new-body request]
                  (plan-original file source new-body (assoc request :anchor nil)))]
               ["ignore-direction"
                (fn [file source new-body request]
                  (plan-original file source new-body (assoc request :direction :after)))]]})

;; =============================================================================
;; insert-request: one direction, one anchor, or a typed refusal
;; (review round 3, items 2 and 7)
;; =============================================================================

(def ^:private request-original
  "The production `insert-request`, held before a mutant replaces the root."
  form-insert/insert-request)

(def ^:private gen-request-params
  "Insert param maps whose anchor values name their own key (k/after,
   k/qn, ...), so two present keys always name different forms, and an ok
   request says by its anchor alone which key it was read from."
  (gen/let [ks   (gen/vector (gen/elements form-insert/anchor-keys) 0 3)
            pos  (gen/elements [nil "before" "after" :before "replace" "sideways" 5])
            line (gen/elements [nil 5])]
    (cond-> (into {} (map (fn [k] [k (str "k/" (name k))])) ks)
      (some? pos)  (assoc :position pos)
      (some? line) (assoc :target-line line))))

(defn- coherent-request?
  "An ok request names its anchor's own key and a real direction, and a
   :before / :after key is never read against its own direction; anything
   else is one of the five typed refusals. An ok request never carries a
   :target-line, which no anchored insert reads."
  [result]
  (if (r/ok? result)
    (let [{:keys [direction anchor field]} (:ok result)]
      (if (nil? field)
        (and (nil? anchor) (nil? direction))
        (and (= anchor (str "k/" (name field)))
             (contains? #{:before :after} direction)
             (or (not (#{:before :after} field)) (= field direction)))))
    (contains? #{:carto/invalid-position :carto/contradictory-direction
                 :carto/conflicting-anchors :carto/anchor-required
                 :carto/target-line-with-anchor}
               (get-in result [:error :type]))))

(deftrifecta insert-request-direction
  hive-carto.cartography.form-insert/insert-request
  {:golden-path "test/golden/cartography/form-insert-request.edn"
   :cases {:after                 {:after "a/x"}
           :before                {:before "a/x"}
           :qn-before             {:qn "a/x" :position "before"}
           :qn-default-after      {:qn "a/x"}
           :anchor-keyword        {:anchor "a/x" :position :after}
           :function-before       {:function "a/x" :position "before"}
           :eof                   {}
           :same-anchor-twice     {:after "a/x" :qn " a/x "}
           :contradictory         {:after "a/x" :position "before"}
           :both-directions       {:before "a/x" :after "a/x"}
           :conflicting-anchors   {:after "a/x" :qn "a/y"}
           :bad-position          {:qn "a/x" :position "sideways"}
           :numeric-position      {:qn "a/x" :position 5}
           :replace               {:qn "a/x" :position "replace"}
           :position-no-anchor    {:position "before"}
           :target-line-no-anchor {:target-line 5}
           :target-line-with-anchor {:after "a/x" :target-line 5}}
   :xf #(if (r/ok? %) (:ok %) (get-in % [:error :type]))
   :gen gen-request-params
   :pred coherent-request?
   :num-tests 200
   :mutations [["ignore-position" (fn [params] (request-original (dissoc params :position)))]
               ["first-key-wins" (fn [params]
                                   (let [k (first (filter #(some? (get params %))
                                                          form-insert/anchor-keys))]
                                     (request-original
                                      (apply dissoc params (remove #{k} form-insert/anchor-keys)))))]
               ["eof-on-position" (fn [params]
                                    (if (some #(some? (get params %)) form-insert/anchor-keys)
                                      (request-original params)
                                      (r/ok {:direction nil :anchor nil :field nil})))]]})
