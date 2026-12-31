(ns hive-carto.cartography.scan.render.render-test
  "Coverage for the hiccup render parser-adapter (ICartoParser #1):
   malli-generated property tests over the value objects + the resolver, plus
   example-based tables for what a schema cannot state — the dialect head
   classification, the arglist/binding FP-skips, qn resolution, and the
   IHiccupDialect / IAddon contracts."
  (:require [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [malli.generator :as mg]
            [hive-addon.protocol :as ap]
            [hive-carto.cartography.scan.render.addon :as addon]
            [hive-carto.cartography.scan.render.dialect :as dialect]
            [hive-carto.cartography.scan.render.protocol :as p]
            [hive-carto.cartography.scan.render.recognize :as recognize]
            [hive-carto.cartography.scan.render.schema :as rs]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-shape.parse.forms :as shape-forms]))

;; --------------------------------------------------------------- fixtures

(defn- recognize [src] (recognize/recognize-source src (dialect/select-dialect src)))
(defn- refs [src] (set (map (juxt :owner-qn :target-qn) (:refs (recognize src)))))
(defn- elems [src] (:element-usages (recognize src)))

(def reagent-src
  "(ns app.views (:require [reagent.core :as r] [app.widgets :as w]))
(defn panel [x] [:div.card#main {:on-click f} [:span \"hi\"] [w/button {:label \"go\"}] [child-comp x] [:> Modal {:open? true}]])
(defn child-comp [x] [:p x])
(defn helper [] (let [items [1 2 3]] (reduce + items)))
(def header [:header [w/logo]])")

(def helix-src
  "(ns app.h (:require [helix.core :refer [$ defnc]]))
(defnc widget [props] ($ :div {:class \"x\"} ($ button {:y 1}) ($ :span \"t\")))")

(def sablono-src
  "(ns app.s (:require [sablono.core :as html]))
(defn view [] [:ul [item {:k 1}]])")

(def prefix-list-src
  "(ns app.p (:require [clojure [string :as str]] [reagent.core :as rg] [app.w :as w]))
(defn view [] [:section [w/badge]])")

;; --------------------------------------------------------------- type layer

(deftest schemas-generate-valid
  (testing "every VO's generator yields schema-valid values"
    (doseq [S [rs/CollectedRenderEdge rs/RenderRef rs/ElementUsage rs/RenderTree rs/DialectDescriptor]]
      (is (every? #(m/validate S %) (mg/sample S {:size 12 :seed 7}))
          (str "generator honours " S)))))

;; --------------------------------------------------------------- resolver property

(deftest collect-render-edges-property
  (testing "resolved edges are schema-valid :renders edges; unresolved + self-loops drop"
    (doseq [tree (mg/sample rs/RenderTree {:size 25 :seed 11})]
      (let [qns     (distinct (mapcat (juxt :owner-qn :target-qn) (:refs tree)))
            name->id (zipmap qns (map #(str "id-" %) (range)))
            edges   (recognize/collect-render-edges [tree] name->id)
            expected (count (filter (fn [{:keys [owner-qn target-qn]}] (not= owner-qn target-qn))
                                    (:refs tree)))]
        (is (every? #(m/validate rs/CollectedRenderEdge %) edges) "all outputs valid")
        (is (every? #(= :renders (:relation %)) edges))
        (is (every? #(= :hiccup-render (:source-type %)) edges))
        (is (every? #(not= (:from %) (:to %)) edges) "no self-loops")
        (is (= expected (count edges)) "one edge per non-self resolvable ref")))))

(deftest collect-render-edges-drops-unresolved
  (testing "refs whose endpoint is absent from name->id are dropped, not errored"
    (let [tree {:ns-name "a" :element-usages []
                :refs [{:owner-qn "a/x" :target-qn "a/y"}       ; resolvable
                       {:owner-qn "a/x" :target-qn "a/gone"}    ; target absent
                       {:owner-qn "a/x" :target-qn "a/x"}]}     ; self-loop
          edges (recognize/collect-render-edges [tree] {"a/x" "1" "a/y" "2"})]
      (is (= [{:from "1" :to "2" :relation :renders :source-type :hiccup-render :confidence 0.9}]
             edges)))))

;; --------------------------------------------------------------- tag sugar

(deftest parse-tag-table
  (is (= {:tag "div" :id "main" :classes ["card"]} (recognize/parse-tag :div.card#main)))
  (is (= {:tag "div" :classes ["a" "b"]} (recognize/parse-tag :.a.b)))
  (is (= {:tag "div" :id "x"} (recognize/parse-tag :#x)))
  (is (= {:tag "span"} (recognize/parse-tag :span)))
  (testing "parse-tag honours its m/=> output schema for generated element kws"
    (doseq [kw (mg/sample [:enum :div :ul.list :a#home.link :.only :section] {:size 6})]
      (is (string? (:tag (recognize/parse-tag kw)))))))

;; --------------------------------------------------------------- dialect selection

(deftest dialect-selection-table
  (doseq [[src expected] [["(ns x (:require [reagent.core :as r]))" :reagent]
                          ["(ns x (:require [sablono.core :as h]))" :sablono]
                          ["(ns x (:require [hicada.compiler :as c]))" :hicada]
                          ["(ns x (:require [helix.core :refer [$]]))" :helix]
                          ["(ns x (:require [uix.core :refer [$ defui]]))" :uix]
                          ["(ns x (:require [clojure.string :as str]))" nil]]]
    (is (= expected (some-> (dialect/select-dialect src) p/dialect-key))
        (str "select " expected))))

;; --------------------------------------------------------------- recognition

(deftest reagent-recognition
  (testing "keyword heads => elements, symbol/interop heads => :renders refs"
    (is (contains? (refs reagent-src) ["app.views/panel" "app.widgets/button"]) "aliased component")
    (is (contains? (refs reagent-src) ["app.views/panel" "app.views/child-comp"]) "bare same-ns component")
    (is (contains? (refs reagent-src) ["app.views/panel" "app.views/Modal"]) "[:> C] interop -> component")
    (is (contains? (refs reagent-src) ["app.views/header" "app.widgets/logo"]) "def form-1 component"))
  (testing "params + let-bindings are NOT mistaken for components (FP guard)"
    (is (not (contains? (set (map second (:refs (recognize reagent-src)))) "app.views/x")) "arglist [x]")
    (is (not (contains? (set (map second (:refs (recognize reagent-src)))) "app.views/items")) "let binding"))
  (testing "element usages carry tag sugar + prop keys"
    (is (some #(= {:owner-qn "app.views/panel" :tag "div" :id "main"
                   :classes ["card"] :prop-keys [":on-click"]} %) (elems reagent-src)))))

(deftest dollar-macro-recognition
  (testing "helix ($ head ..): keyword => element, symbol => :renders"
    (is (= #{["app.h/widget" "app.h/button"]} (refs helix-src)))
    (is (some #(= {:owner-qn "app.h/widget" :tag "div" :prop-keys [":class"]} %) (elems helix-src)))
    (is (some #(= "span" (:tag %)) (elems helix-src)))))

(deftest sablono-symbol-vectors-are-not-components
  (testing "sablono's component-symbol? is false => symbol-headed vectors emit no ref"
    (is (empty? (refs sablono-src)))
    (is (some #(= "ul" (:tag %)) (elems sablono-src)))))

;; --------------------------------------------------------------- protocol contracts

(deftest dialect-record-contracts
  (doseq [d dialect/default-dialects]
    (is (keyword? (p/dialect-key d)))
    (is (#{:vector-hiccup :dollar-macro} (p/family d)))
    (is (set? (p/ns-markers d)))
    (is (contains? #{true false} (p/component-symbol? d 'foo))))
  (testing "dollar-macro dialects declare macro-heads; vector-hiccup do not"
    (is (= #{"$"} (p/macro-heads (dialect/->HelixDialect))))
    (is (nil? (p/macro-heads (dialect/->ReagentDialect))))))

(deftest iaddon-contract
  (let [a (addon/make-addon)]
    (is (ap/addon? a))
    (is (= "hive.knowledge.render" (ap/addon-id a)))
    (is (= :native (ap/addon-type a)))
    (is (contains? (ap/capabilities a) :cartography))
    (is (= :down (:status (ap/health a))) "uninitialised => down")
    (is (:success? (ap/initialize! a {})))
    (is (= :ok (:status (ap/health a))) "initialised => ok")
    (is (vector? (ap/tools a)))
    (is (map? (ap/schema-extensions a)))))

(deftest ns-context-prefix-list-require
  (testing "a prefix-list require expands to its member aliases"
    (let [ctx (recognize/ns-context prefix-list-src)]
      (is (= "app.p" (:ns-name ctx)))
      (is (= {"str" "clojure.string" "rg" "reagent.core" "w" "app.w"}
             (:aliases ctx)))
      (is (= "clojure.string" (get (:aliases ctx) "str"))
          "[clojure [string :as str]] resolves str to the fully-qualified member,
           not to the bare prefix and no longer to nothing at all")
      (is (= {} (:refers ctx)))))
  (testing "the recognizer still resolves heads against the sibling aliases"
    (is (contains? (refs prefix-list-src) ["app.p/view" "app.w/badge"])))
  (testing "no ns form => the empty context"
    (is (= {:ns-name nil :aliases {} :refers {}}
           (recognize/ns-context "(defn f [] 1)"))))
  (testing "unreadable source degrades to a map, never throws"
    (is (map? (recognize/ns-context "(ns broken (:require [a :as")))))

;; --------------------------------------------------------------- owner addressing

(def defmethod-src
  "(ns app.views (:require [reagent.core :as rg] [app.widgets :as w] [app.cmd :as cmd]))
(defmulti render (fn [x] (:kind x)))
(defmethod render ::cmd/create [x] [:div [w/badge]])
(defmethod render :card [x] [:div [w/logo]])
(defn plain [x] [:div [w/icon]])")

(deftest defmethod-owner-qn-carries-its-dispatch
  (testing "each method owns its refs at the address the index gave it"
    (is (contains? (refs defmethod-src)
                   ["app.views/render::cmd/create" "app.widgets/badge"]))
    (is (contains? (refs defmethod-src)
                   ["app.views/render::card" "app.widgets/logo"]))
    (is (contains? (refs defmethod-src) ["app.views/plain" "app.widgets/icon"])))
  (testing "and nothing collapses onto the bare multifn"
    (is (empty? (filter #(= "app.views/render" (first %)) (refs defmethod-src)))))
  (testing "the auto-resolved dispatch keeps its SOURCE text, as the index stores it"
    (is (= #{"app.views/render::cmd/create" "app.views/render::card"
             "app.views/plain"}
           (set (map :owner-qn (:refs (recognize defmethod-src))))))))

(deftest owner-qn-agrees-with-the-index-qn-synthesiser
  (testing "every owner-qn the recognizer emits is one scan.digest would synthesise"
    (let [addressed (into #{}
                          (keep (fn [form]
                                  (when (:name form)
                                    (digest/form->qn "app.views" form))))
                          (:forms (shape-forms/file-outline defmethod-src)))]
      (is (every? addressed (map :owner-qn (:refs (recognize defmethod-src))))))))
