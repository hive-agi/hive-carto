;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.read-back-gate-test
  "The one read-back rule on both write paths: `read-back/gate-rewrite` (the
   rule), `read-back/gate-splice` (the rule applied to one recipe patch) and
   `handlers.recipes/handle-recipe` with :apply? true, which writes through
   `ReadBackApplicator`. Each trifecta's property is a LAW over generated input
   (`law-property`), and every mutant changes production logic and is judged by
   that same law, not only by the golden."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.carto-editing.read-back :as read-back]
            [hive-carto.cartography.handlers.recipes :as recipes]
            [hive-carto.test-support.law-property :as law]
            [hive-dsl.result :as r]
            [hive-shape.edit :as shape-edit]
            [hive-shape.recipe.apply :as rapply]
            [hive-test.mutation :as mut]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.handlers.rewrite :as rewrite-handler]))

;; =============================================================================
;; read-back/gate-rewrite
;; =============================================================================

(def ^:private gen-key
  "A generated map key whose printed text reads back equal to itself."
  (gen/one-of [gen/keyword gen/large-integer (gen/fmap str gen/string-alphanumeric)]))

(def ^:private gen-text
  "A generated source text: a readable vector, or a map holding one generated
   key twice, which the reader refuses."
  (gen/one-of
   [(gen/fmap pr-str (gen/vector (gen/one-of [gen-key gen/boolean gen/symbol]) 0 4))
    (gen/fmap (fn [k] (str "{" (pr-str k) " 1 " (pr-str k) " 2}")) gen-key)]))

(defn- reads? [text] (r/ok? (read-back/read-source text)))

(def ^:private gate-rewrite-gen (gen/tuple gen-text gen-text))

(defn- gate-rewrite-law
  "A rewrite is refused (:rewrite/unreadable) exactly when it turns text that
   reads into text that does not; a pass answers the rewritten text."
  [[original rewritten] gated]
  (if (and (reads? original) (not (reads? rewritten)))
    (= :rewrite/unreadable (:error gated))
    (= rewritten (:ok gated))))

(deftrifecta gate-rewrite read-back/gate-rewrite
  {:golden-path "test/golden/hive-carto/read-back-gate-rewrite.edn"
   :apply? true
   :cases {:still-reads ["(f {:a 1})" "(g {:a 1})"]
           :breaks      ["{:a 1 :b 2}" "{:a 1 :a 2}"]
           :was-broken  ["[#=(+ 1 2) (old x)]" "[#=(+ 1 2) (new x)]"]
           :record      ["[#rec1.R{:a 1} (old x)]" "[#rec1.R{:a 1} (new x)]"]
           :nested-fn   ["#(f %)" "#(f #(g %))"]}
   :property-type :law
   :gen gate-rewrite-gen
   :pred gate-rewrite-law
   :mutations [["ignores-original"
                (fn [_original rewritten]
                  (let [after (read-back/read-source rewritten)]
                    (if (r/ok? after)
                      (r/ok rewritten)
                      (r/err :rewrite/unreadable {:message (:message after)}))))]
               ["no-read-back" (fn [_original rewritten] (r/ok rewritten))]]
   :assert (fn [] (is (law/law-holds? 100 gate-rewrite-gen
                                      #(read-back/gate-rewrite %1 %2) gate-rewrite-law)))})

;; =============================================================================
;; read-back/gate-splice
;; =============================================================================

(def ^:private gen-patch
  "[source patch]: a set `#{A K}` whose first element is spliced to K or to a
   fresh key (a duplicate element only for K), or a `#(f % K)` whose K is
   spliced to a `#()` (a nested fn literal)."
  (let [fresh (gen/fmap #(keyword "k" (name %)) gen/keyword)
        k     (gen/elements [:p :q])]
    (gen/one-of
     [(gen/fmap (fn [[a b c]]
                  [(str "(ns g)\n(def v #{" (pr-str a) " " (pr-str b) "})\n")
                   {:line 2 :col 10 :new-body (pr-str c)}])
                (gen/tuple fresh k (gen/one-of [k fresh])))
      (gen/fmap (fn [b]
                  [(str "(ns g)\n(def v #(f % " (pr-str b) "))\n")
                   {:line 2 :col 14 :new-body "#(g %)"}])
                k)])))

(defn- gate-splice-law
  "A splice nesting a #() is refused :rewrite/nested-reader-fn, one making a
   duplicate set element :rewrite/unreadable; any other answers the spliced
   text, which reads and holds the new body."
  [[source {:keys [new-body]}] gated]
  (cond
    (str/includes? new-body "#(")  (= :rewrite/nested-reader-fn (:error gated))
    (str/includes? source (str " " new-body "}")) (= :rewrite/unreadable (:error gated))
    :else (and (r/ok? gated) (reads? (:ok gated)) (str/includes? (:ok gated) new-body))))

(defn- splice-only
  "The production splice, with no gate."
  [source {:keys [line col new-body]}]
  (r/ok (:new-content (shape-edit/splice-sexp-at {:source source :target-line line
                                                  :target-col col :new-body new-body}))))

(deftrifecta gate-splice read-back/gate-splice
  {:golden-path "test/golden/hive-carto/read-back-gate-splice.edn"
   :apply? true
   :xf #(if (r/ok? %) % (dissoc % :message))
   :cases {:reads   ["(ns g)\n(def v #{:a :b})\n" {:line 2 :col 10 :new-body ":c"}]
           :dup     ["(ns g)\n(def v #{:a :b})\n" {:line 2 :col 10 :new-body ":b"}]
           :nested  ["(ns g)\n(def v #(f % 1))\n" {:line 2 :col 14 :new-body "#(g %)"}]
           :no-sexp ["(ns g)\n" {:line 9 :col 1 :new-body ":c"}]}
   :property-type :law
   :gen gen-patch
   :pred gate-splice-law
   :mutations [["no-gate" splice-only]
               ["read-back-only"
                (fn [source patch]
                  (read-back/gate-rewrite source (:ok (splice-only source patch))))]]
   :assert (fn [] (is (law/law-holds? 60 gen-patch
                                      #(read-back/gate-splice %1 %2) gate-splice-law)))})

;; =============================================================================
;; handlers.recipes/handle-recipe, :apply? true
;; =============================================================================

(def ^:private fixture-dir
  (str (io/file (System/getProperty "java.io.tmpdir") "carto-read-back-gate")))

(defn- fixture!
  "Write `source` to a fresh file named after `label`; return its path."
  [label source]
  (let [f (io/file fixture-dir (str label ".clj"))]
    (io/make-parents f)
    (spit f source)
    (.getPath f)))

(def ^:private gen-recipe-params
  "[params]: eq-nil-to-nil-pred applied (not previewed) to a fresh file whose
   set holds (= nil A) and (nil? B); the recipe rewrites the first to (nil? A),
   a duplicate element exactly when A = B."
  (gen/fmap (fn [[a b n]]
              (let [source (str "(ns g)\n(defn f [p q] #{(= nil " a ") (nil? " b ")})\n")]
                [{:recipe "eq-nil-to-nil-pred" :apply? true :review-threshold 0.0
                  :file (fixture! (str "law-" n) source) ::source source}]))
            (gen/tuple (gen/elements ["p" "q" "1"]) (gen/elements ["p" "q" "1"])
                       (gen/choose 0 1000000))))

(defn- recipe-apply-law
  "After an apply the file still reads; a file the gate refused is byte-
   identical, listed under :refused and not counted under :applied."
  [[{:keys [file] ::keys [source]}] {:keys [text]}]
  (let [reply (json/read-str text :key-fn keyword)
        after (slurp file)]
    (and (reads? after)
         (if (seq (:refused reply))
           (and (= source after) (zero? (:applied reply)))
           (and (not= source after) (= 1 (:applied reply)))))))

(def ^:private production-handle-recipe
  "The production handler's VALUE, captured at load, so the mutant below runs
   the production body while the mutation facet holds the var."
  @#'recipes/handle-recipe)

(defn- ungated-handle-recipe
  "LOGIC mutant: the production handler with its applicator stripped of the
   read-back gate (the decorator removed, the inner applicator kept)."
  [params]
  (mut/with-mutation [recipes/recipe-applicator
                      (fn [preview?] (if preview?
                                       (rapply/->DryRunApplicator)
                                       (rapply/->CartoApplicator)))]
    (production-handle-recipe params)))

(deftrifecta recipe-apply-gate recipes/handle-recipe
  {:golden-path "test/golden/hive-carto/recipe-apply-gate.edn"
   :xf (fn [{:keys [text]}]
         (-> (json/read-str text :key-fn keyword)
             (select-keys [:applied :approved :refused])
             (update :refused (partial mapv #(dissoc % :file :message)))))
   :cases {:duplicate {:recipe "eq-nil-to-nil-pred" :apply? true :review-threshold 0.0
                       :file (fixture! "golden-dup" "(ns r1)\n(defn f [p] #{(= nil p) (nil? p)})\n")}
           :preview   {:recipe "eq-nil-to-nil-pred" :apply? true :preview? true
                       :review-threshold 0.0
                       :file (fixture! "golden-preview" "(ns r1p)\n(defn f [p] #{(= nil p) (nil? p)})\n")}}
   :property-type :law
   :gen gen-recipe-params
   :pred recipe-apply-law
   :num-tests 20
   :mutations [["ungated-applicator" ungated-handle-recipe]]
   :assert (fn [] (is (law/law-holds? 20 gen-recipe-params
                                      #(recipes/handle-recipe %) recipe-apply-law)))})

(deftest recipe-apply-refuses-unreadable-witness
  (testing "D1: the r1 repro through handle-recipe :apply? true is refused, file byte-identical"
    (let [source "(ns r1)\n(defn f [p] #{(= nil p) (nil? p)})\n"
          file   (fixture! "witness" source)
          reply  (json/read-str (:text (recipes/handle-recipe
                                        {:recipe "eq-nil-to-nil-pred" :file file
                                         :apply? true :review-threshold 0.0}))
                                :key-fn keyword)]
      (is (= source (slurp file)))
      (is (zero? (:applied reply)))
      (is (= ["rewrite/unreadable"] (mapv :reason (:refused reply))))
      (is (str/includes? (str (:message (first (:refused reply)))) "Duplicate key")))))

(deftest rewrite-proceeds-when-the-reader-declined-before-witness
  (testing "D4: a form the gate's reader already declined (record literal, #=) is not refused by the rewrite"
    (doseq [[label source] [[:record "(ns r4)\n(defn f [x] [#rec1.R{:a 1} (old x)])\n"]
                            [:read-eval "(ns r4e)\n(defn f [x] [#=(+ 1 2) (old x)])\n"]]]
      (let [file  (fixture! (str "d4-" (name label)) source)
            reply (json/read-str (:text (rewrite-handler/handle-rewrite
                                         {:pattern "(old ?x)" :to "(new ?x)" :paths [file] :preview? true}))
                                 :key-fn keyword)]
        (is (nil? (:error reply)) (str label " " (:error reply)))
        (is (= 1 (:total-replacements reply)) (str label)))))
  (testing "#= in an untouched sibling form does not block the rewrite of another form"
    (let [file  (fixture! "d4-sibling" "(ns r4s)\n(def k #=(+ 1 2))\n(defn f [x] (old x))\n")
          reply (json/read-str (:text (rewrite-handler/handle-rewrite
                                       {:pattern "(old ?x)" :to "(new ?x)" :paths [file] :preview? true}))
                               :key-fn keyword)]
      (is (= 1 (:total-replacements reply)) (pr-str reply))))
  (testing "a rewrite that breaks a readable form is still refused"
    (is (= :rewrite/unreadable (:error (read-back/gate-rewrite "{:a 1 :b 2}" "{:a 1 :a 2}"))))))

(deftest string-to-is-a-refused-strategy-witness
  (testing "D6: a string :to yields a RefusedReplacement whose refusal is data, no exception"
    (let [strategy-refusal (requiring-resolve 'hive-carto.carto-editing.rewrite/strategy-refusal)
          strategy         (#'hive-carto.carto-editing.rewrite/replacement-strategy
                            {:where {:pattern '(g ?x)} :to "(h ?x)"})]
      (is (= :rewrite/string-template (:reason (strategy-refusal strategy))))
      (is (nil? (hive-carto.carto-editing.rewrite/replacement-text strategy {:bindings {:x "1"}})))
      (is (= [:rewrite/string-template]
             (mapv :reason (:refused (hive-carto.carto-editing.rewrite/rewrite-source
                                      "(g 1)" {:where {:pattern '(g ?x)} :to "(h ?x)"}))))))))
