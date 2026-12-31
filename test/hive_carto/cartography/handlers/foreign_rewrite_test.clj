;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.foreign-rewrite-test
  "The structural rewrite on a foreign tier, through a tier double that
   parses, renders, reads patterns, indexes and checks, and a recording
   workspace.

   What must hold: a request naming no tier falls through; a pattern the
   tier cannot read is refused by name; a template with a hole the pattern
   does not bind is refused; every selected declaration is read, the ones
   the rule changes are re-rendered and landed as one transaction, and the
   ones it does not are left alone; preview writes nothing."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.handlers.foreign-ops :as fo]
            [hive-carto.cartography.handlers.foreign-rewrite :as frw]
            [hive-carto.cartography.handlers.foreign-tx :as ftx]
            [hive-carto.cartography.lang.ports :as ports]
            [hive-carto.cartography.lang.stub-tier :as stub]))

;; =============================================================================
;; The double: the toy tier plus index, check and a pattern reader whose
;; snippet grammar is `decl <name> end` with `__x` placeholders.
;; =============================================================================

(defn- toy-pattern
  [snippet]
  (if-let [[_ nm] (re-matches #"decl (\S+) end" (str/trim (str snippet)))]
    (let [node {:toy/kind :toy/decl
                :name (if (str/starts-with? nm "__") (symbol (str "?" (subs nm 2))) nm)}]
      {:node node :role :decl
       :holes (if (symbol? (:name node)) #{(keyword (subs (name (:name node)) 1))} #{})})
    {:error (str "not a toy declaration: " (pr-str snippet)) :reason :unreadable-pattern}))

(defrecord RewriteTier [inner index]
  ports/ILangDialect
  (language [_] (ports/language inner))
  (claims-extension? [_ e] (ports/claims-extension? inner e))
  ports/ILangRender
  (form-data? [_ v] (ports/form-data? inner v))
  (render-node [_ n] (ports/render-node inner n))
  ports/ILangParse
  (parse-source [_ s] (ports/parse-source inner s))
  ports/ILangEdit
  (declaration-extent [_ s l o] (ports/declaration-extent inner s l o))
  (edit-declaration [_ op s l t o] (ports/edit-declaration inner op s l t o))
  (verify-source [_ s] (ports/verify-source inner s))
  ports/ILangIndex
  (index-module [_ _ opts] (if (:probe? opts) {:available? true} index))
  ports/ILangCheck
  (check-module [_ _ _ _] {:ok true :runs [{:gate "toy vet" :ok true}]})
  ports/ILangPattern
  (pattern-of [_ snippet _] (toy-pattern snippet)))

(def ^:private f-source "decl one end\n\ndecl two end\n")
(def ^:private g-source "decl one end\n")

(def ^:private index
  {:nodes [{:id "f/one" :label "Function" :name "one" :module "f" :file "f.toy" :line 1 :end-line 1 :exported true :test false}
           {:id "f/two" :label "Function" :name "two" :module "f" :file "f.toy" :line 3 :end-line 3 :exported true :test false}
           {:id "g/one" :label "Function" :name "one" :module "g" :file "g.toy" :line 1 :end-line 1 :exported true :test false}]
   :edges []})

(defn- tier [] (->RewriteTier (stub/toy-tier) index))

(defn- body [r] (json/read-str (:text r) :key-fn keyword))

(defmacro with-rw
  [[t ws] & forms]
  `(binding [fo/*workspace* ~ws
             fo/*locate*    (fn [qn# _#] (when (= qn# "f/two")
                                           {:qn qn# :file "/repo/f.toy" :line 3 :end-line 3 :tier ~t}))
             frw/*tiers*    (constantly [~t])
             ftx/*root-of*  (constantly "/repo")]
     ~@forms))

;; =============================================================================
;; Tests
;; =============================================================================

(deftest a-request-naming-no-tier-falls-through
  (binding [fo/*locate* (fn [_ _] nil) ftx/*root-of* (constantly "/repo")]
    (is (nil? (frw/rewrite {:pattern "(a ?x)" :to "(b ?x)" :paths ["src/x.clj"] :scope "s"})))
    (is (nil? (frw/rewrite {:pattern "decl one end" :to "decl uno end" :qn "clj.ns/x" :scope "s"})))))

(deftest an-unreadable-pattern-and-an-unbound-template-hole-are-refused
  (let [t (tier) ws (stub/workspace {"/repo/f.toy" f-source})]
    (with-rw [t ws]
      (is (= "unreadable-pattern"
             (:reason (body (frw/rewrite {:pattern "wat" :to "decl x end" :lang "toy" :scope "s"})))))
      (is (re-find #"holes the pattern does not bind"
                   (:error (body (frw/rewrite {:pattern "decl one end" :to "decl __y end" :lang "toy" :scope "s"}))))))))

(deftest every-selected-declaration-is-read-and-only-the-changed-ones-land
  (let [t  (tier)
        ws (stub/workspace {"/repo/f.toy" f-source "/repo/g.toy" g-source})]
    (with-rw [t ws]
      (let [out (body (frw/rewrite {:pattern "decl one end" :to "decl uno end" :lang "toy" :scope "s" :reindex? false}))]
        (is (true? (:ok? out)) (pr-str out))
        (is (= 3 (:declarations out)))
        (is (= 2 (:files-scanned out)))
        (is (= 2 (:hits out)))
        (is (= #{"f/one" "g/one"} (set (map :qn (:matched out)))))
        (is (= "decl uno end\n\ndecl two end\n" (get @(:files ws) "/repo/f.toy")))
        (is (= "decl uno end\n" (get @(:files ws) "/repo/g.toy")))
        (is (= "rewrite" (:command out)))
        (is (= 1 (count (:runs (:check out)))) "the transaction's module gate ran")))))

(deftest a-hole-carries-what-it-matched-into-the-template
  (let [t  (tier)
        ws (stub/workspace {"/repo/f.toy" f-source "/repo/g.toy" g-source})]
    (with-rw [t ws]
      (let [out (body (frw/rewrite {:pattern "decl __n end" :to "decl __n end" :lang "toy" :scope "s"
                                    :preview? true}))]
        ;; Every declaration matches, and the template reproduces it: three
        ;; hits, and nothing to write since the plan is byte-identical.
        (is (= 3 (:hits out)))
        (is (true? (:preview? out)))
        (is (empty? @(:writes ws)))))))

(deftest selection-narrows-by-path-and-by-glob-and-by-qn
  (let [t  (tier)
        ws (stub/workspace {"/repo/f.toy" f-source "/repo/g.toy" g-source})]
    (with-rw [t ws]
      (testing "a path keeps one file's declarations"
        (let [out (body (frw/rewrite {:pattern "decl one end" :to "decl uno end" :lang "toy"
                                      :paths ["g.toy"] :scope "s" :preview? true}))]
          (is (= 1 (:declarations out)))
          (is (= ["g/one"] (map :qn (:matched out))))))
      (testing "a glob that matches nothing keeps nothing"
        (let [out (body (frw/rewrite {:pattern "decl one end" :to "decl uno end" :lang "toy"
                                      :in-file "*.go" :scope "s" :preview? true}))]
          (is (= 0 (:declarations out)))
          (is (= 0 (:hits out)))))
      (testing "a qn keeps exactly that declaration, resolved through the index"
        (let [out (body (frw/rewrite {:pattern "decl two end" :to "decl dos end" :qn "f/two"
                                      :scope "s" :preview? true}))]
          (is (= 1 (:declarations out)))
          (is (= 1 (:hits out)))
          (is (empty? @(:writes ws)) "preview writes nothing"))))))
