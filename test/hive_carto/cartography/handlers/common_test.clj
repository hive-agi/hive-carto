;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.common-test
  "to-json must not strip the namespace from identity-bearing keyword/symbol
   VALUES on the MCP wire. data.json renders
   keyword values via `name`, dropping the namespace; faithful-json-value
   restores it for qualified values while leaving unqualified ones unchanged."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.data.json :as json]
            [hive-carto.cartography.handlers.common :as common]
            [hive-shape.parse.anchor :as anchor]
            [hive-dsl.result :as r]))

(def ^:private faithful
  (deref (requiring-resolve 'hive-carto.cartography.handlers.common/faithful-json-value)))
(def ^:private to-json
  (deref (requiring-resolve 'hive-carto.cartography.handlers.common/to-json)))

(deftest faithful-json-value-preserves-namespaced-values
  (testing "namespaced keyword/symbol VALUES keep their namespace; unqualified untouched"
    (is (= "kg-edge/depends-on" (faithful :kg-edge/depends-on)))
    (is (= "kg.tx/replace-form" (faithful :kg.tx/replace-form)))
    (is (= :done (faithful :done)) "unqualified keyword left as-is")
    (is (= "ns/sym" (faithful 'ns/sym)))
    (is (= 'bare (faithful 'bare)) "unqualified symbol left as-is")
    (is (= 42 (faithful 42)))
    (is (nil? (faithful nil)))))

(deftest faithful-json-value-recurses-and-preserves-keys
  (testing "recurses maps/vectors on VALUES; map KEYS untouched"
    (is (= {:relation "kg-edge/depends-on"} (faithful {:relation :kg-edge/depends-on})))
    (is (= {:rels [:a "b/c"]} (faithful {:rels [:a :b/c]}))
        "unqualified :a stays a keyword (write-str names it); only :b/c is projected")
    (is (= {:m {:op "kg.tx/replace-form" :n 1}} (faithful {:m {:op :kg.tx/replace-form :n 1}})))
    (is (= {:kg-edge/from "x"} (faithful {:kg-edge/from "x"}))
        "namespaced KEY is left untouched (write-str names it)")))

(deftest to-json-round-trips-namespace-faithful-values
  (testing "to-json output, parsed back, carries the namespace for identity values"
    (is (= "kg-edge/depends-on"
           (get (json/read-str (to-json {:relation :kg-edge/depends-on})) "relation")))
    (is (= "done"
           (get (json/read-str (to-json {:status :done})) "status"))
        "unqualified unchanged")))

;; =============================================================================
;; normalize-params — JSON-safe key aliases fold onto the canonical names
;;
;; kanban [carto-editing] write-form: honor explicit preview? false
;;. The tool schema advertises `preview_` beside
;; :preview?, but handlers destructure only :preview? — so form-ops IGNORED
;; the advertised alias and `preview_ true` wrote the file.
;; =============================================================================

(def ^:private normalize #'hive-carto.cartography.handlers.common/normalize-params)

(deftest trailing-underscore-folds-onto-the-question-mark-name
  (testing "preview_ reaches a handler that destructures :preview?"
    (is (= true  (:preview? (normalize {"preview_" true}))))
    (is (= false (:preview? (normalize {"preview_" false})))
        "explicit false must survive as false, not vanish into nil")
    (is (= true  (:apply? (normalize {"apply_" true})))))
  (testing "the alias is kept too, so (or preview? preview_) call sites still read"
    (is (= true (:preview_ (normalize {"preview_" true}))))))

(deftest a-canonical-key-the-caller-set-is-never-overwritten
  (testing "an explicit :preview? wins over the alias, in both directions"
    (is (= false (:preview? (normalize {:preview? false "preview_" true}))))
    (is (= true  (:preview? (normalize {:preview? true  "preview_" false}))))))

(deftest inner-underscores-fold-onto-the-kebab-name
  (is (= "malli" (:required-tier (normalize {"required_tier" "malli"}))))
  (is (= ["a"]   (:skip-qns (normalize {"skip_qns" ["a"]}))))
  (is (= {:a 1}  (:samples-by-qn (normalize {"samples_by_qn" {:a 1}})))))

(deftest a-trailing-underscore-mints-no-kebab-junk
  (testing "preview_ is the ? alias only — it must not also produce :preview-"
    (let [m (normalize {"preview_" true})]
      (is (= #{:preview_ :preview?} (set (keys m))))))
  (testing "a key already carrying a dash keeps it"
    (is (= true (:verify-load? (normalize {"verify-load_" true}))))
    (is (not (contains? (normalize {"verify-load_" true}) :verify-load-)))))

(deftest ordinary-keys-are-untouched
  (is (= {:scope "x"} (normalize {"scope" "x"})))
  (is (= {:scope "x"} (normalize {:scope "x"}))))

;; =============================================================================
;; coerce-qn — one-pass HTML decode + strict qualified-name boundary
;; =============================================================================

(deftest qn-coercer-decodes-named-and-numeric-html-entities
  (testing "named entities and surrounding encoded whitespace"
    (is (= "alpha.ns/matches->patches"
           (:ok (common/coerce-qn "  alpha.ns/matches-&gt;patches  "))))
    (is (= "alpha.ns/<join&split>"
           (:ok (common/coerce-qn "alpha.ns/&lt;join&amp;split&gt;"))))
    (is (= "alpha.ns/foo"
           (:ok (common/coerce-qn "&#32;alpha.ns/foo&#32;")))))
  (testing "decimal and hexadecimal numeric entities"
    (is (= "alpha.ns/matches->patches"
           (:ok (common/coerce-qn "alpha.ns/matches&#45;&#62;patches"))))
    (is (= "alpha.ns/matches->patches"
           (:ok (common/coerce-qn "alpha.ns/matches&#x2d;&#X3E;patches"))))))

(deftest qn-coercer-decodes-exactly-once
  (is (= "alpha.ns/matches-&gt;patches"
         (:ok (common/coerce-qn "alpha.ns/matches-&amp;gt;patches")))
      "decoded &amp; must not make the resulting &gt; eligible in the same pass"))

(deftest qn-coercer-preserves-anchor-dispatch-suffixes
  (testing "a namespaced dispatch key may contain a second slash"
    (is (= "alpha.ns/calc::cmd/create"
           (:ok (common/coerce-qn " alpha.ns/calc::cmd/create ")))))
  (testing "entities inside the opaque dispatch suffix are decoded too"
    (is (= "alpha.ns/calc::cmd/create"
           (:ok (common/coerce-qn "alpha.ns/calc::cmd&#47;create"))))))

(deftest malformed-qns-return-typed-errors
  (doseq [[input reason]
          [[nil :not-string]
           [42 :not-string]
           ["  " :blank]
           ["unqualified" :shape]
           ["/name" :shape]
           ["ns/" :shape]
           ["too/many/slashes" :shape]
           ["ns/name::" :blank-dispatch]
           ["ns/has space" :whitespace]
           ["ns/name&#999999999999999999999;" :invalid-numeric-entity]]]
    (let [result (common/coerce-qn input)]
      (is (r/err? result) (str "expected typed error for " (pr-str input)))
      (is (= :carto/invalid-qn (get-in result [:error :type])))
      (is (= reason (get-in result [:error :reason])))
      (is (re-find #"^Invalid qn:" (get-in result [:error :message])))))
  (is (= "ns/calc::cmd/create"
         (:ok (common/coerce-qn "ns/calc::cmd/create")))
      "slash inside dispatch suffix is not part of base ns/name validation"))

(deftest qn-error-messages-are-byte-identical
  (doseq [[input opts reason message]
          [[nil {} :not-string
            "Invalid qn: expected a string in ns/name shape, got nil"]
           [42 {} :not-string
            "Invalid qn: expected a string in ns/name shape, got java.lang.Long"]
           ["  " {} :blank
            "Invalid qn: expected a non-blank ns/name"]
           ["ns/has space" {} :whitespace
            "Invalid qn: whitespace is allowed only around, not inside, an ns/name"]
           ["unqualified" {} :shape
            "Invalid qn: expected ns/name with exactly one '/' before an optional ::dispatch suffix; got \"unqualified\""]
           ["too/many/slashes" {} :shape
            "Invalid qn: expected ns/name with exactly one '/' before an optional ::dispatch suffix; got \"too/many/slashes\""]
           ["a//b" {} :shape
            "Invalid qn: expected ns/name with exactly one '/' before an optional ::dispatch suffix; got \"a//b\""]
           ["/name" {:allow-short? true} :shape
            "Invalid qn: expected ns/name with exactly one '/' before an optional ::dispatch suffix, or a slash-free short anchor; got \"/name\""]
           ["ns/" {:allow-short? true} :shape
            "Invalid qn: expected ns/name with exactly one '/' before an optional ::dispatch suffix, or a slash-free short anchor; got \"ns/\""]
           ["ns/name::" {} :blank-dispatch
            "Invalid qn: ::dispatch suffix must not be blank; got \"ns/name::\""]
           ["short::" {:allow-short? true} :blank-dispatch
            "Invalid qn: ::dispatch suffix must not be blank; got \"short::\""]]]
    (let [result (common/coerce-qn input opts)]
      (is (r/err? result) (str "expected typed error for " (pr-str input)))
      (is (= :carto/invalid-qn (get-in result [:error :type])))
      (is (= reason (get-in result [:error :reason]))
          (str "reason for " (pr-str input)))
      (is (= message (get-in result [:error :message]))
          (str "message for " (pr-str input)))))
  (testing "allow-short? is a carto-side gate, not part of the anchor grammar"
    (is (r/err? (common/coerce-qn "unqualified" {})))
    (is (= "unqualified"
           (:ok (common/coerce-qn "unqualified" {:allow-short? true}))))
    (is (= "short::disp"
           (:ok (common/coerce-qn "short::disp" {:allow-short? true}))))))

(def ^:private gen-anchor-token
  (gen/fmap str/join
            (gen/vector (gen/elements [\a \b \c \m \x \y \z \0 \1 \9 \- \* \?]) 1 8)))

(def ^:private gen-slashed-dispatch-anchor
  (gen/let [ns-segments (gen/vector gen-anchor-token 1 3)
            form-name   gen-anchor-token
            dispatch-ns gen-anchor-token
            dispatch-nm gen-anchor-token]
    {:anchor-ns (str/join "." ns-segments)
     :form-name form-name
     :dispatch  (str dispatch-ns "/" dispatch-nm)}))

(deftest slashed-dispatch-suffix-agrees-with-anchor-projections
  (let [input "a.b/c::x/y"
        ok    (:ok (common/coerce-qn input))
        a     (anchor/parse-anchor ok)]
    (is (= input ok)
        "the ::dispatch suffix survives coercion verbatim")
    (is (= "a.b" (anchor/anchor->ns a))
        "the slash inside the dispatch never leaks into the base namespace")
    (is (= "c" (anchor/->short-name ok)))
    (is (= "x/y" (anchor/anchor->discriminator a)))
    (is (= ok (anchor/anchor->string a))
        "coerce-qn's output round-trips through hive-shape's anchor grammar")))

(defspec dispatch-suffix-agrees-with-anchor-projections 200
  (prop/for-all [parts gen-slashed-dispatch-anchor]
    (let [{:keys [anchor-ns form-name dispatch]} parts
          input (str anchor-ns "/" form-name "::" dispatch)
          ok    (:ok (common/coerce-qn input))
          a     (anchor/parse-anchor ok)]
      (and (= input ok)
           (= anchor-ns (anchor/anchor->ns a))
           (= form-name (anchor/->short-name ok))
           (= dispatch (anchor/anchor->discriminator a))
           (= ok (anchor/anchor->string a))))))

(deftest error-result-forwards-the-detail-a-recipe-already-built
  (testing "the 1-arity is unchanged"
    (is (= {:error "missing-cluster-deps"}
           (json/read-str (:text (common/error-result "missing-cluster-deps"))
                          :key-fn keyword))))

  (testing "the 2-arity merges the detail alongside :error"
    (let [body (json/read-str
                (:text (common/error-result :missing-cluster-deps
                                            {:missing ["acme.util/total-weight"]
                                             :hint "add it to source-qns"}))
                :key-fn keyword)]
      (is (= "missing-cluster-deps" (:error body)))
      (is (= ["acme.util/total-weight"] (:missing body)))
      (is (= "add it to source-qns" (:hint body)))))

  (testing ":error always wins over a detail key of the same name"
    (is (= "real" (:error (json/read-str
                           (:text (common/error-result "real" {:error "shadow"}))
                           :key-fn keyword)))))

  (testing "a non-map detail degrades to the bare error, never throws"
    (doseq [d [nil "str" 42 [:a]]]
      (is (= {:error "boom"}
             (json/read-str (:text (common/error-result "boom" d))
                            :key-fn keyword))
          (str "detail: " (pr-str d))))))
