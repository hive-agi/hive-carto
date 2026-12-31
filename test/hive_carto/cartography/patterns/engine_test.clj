(ns hive-carto.cartography.patterns.engine-test
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.cartography.patterns.builtin :as builtin]
            [hive-carto.cartography.patterns.engine :as engine]
            [hive-carto.cartography.patterns.system :as system]
            [hive-system.pattern.core :as pattern]
            [hive-system.pattern.protocols :as proto]
            [hive-system.pattern.registry :as registry]
            [hive-system.pattern.schema :as ps]
            [malli.core :as m]))

(def ^:private eng (engine/make-engine))

(defn- p [expr] #:pattern{:engine :structural :expr expr})

(defn- faithful?
  "The IPatternEngine match contract against SUBJECT."
  [subject matches]
  (and (m/validate ps/Matches matches)
       (every? #(= (:match/text %) (subs subject (:match/start %) (:match/end %))) matches)
       (every? (fn [[a b]] (<= (:match/end a) (:match/start b)))
               (partition 2 1 matches))))

;;; unit

(deftest engine-id-is-structural
  (is (= :structural (proto/engine-id eng))))

(deftest scan-reports-offsets-and-ordered-groups
  (let [src "(ns x)\n(defn f [] (try (g)\n   (catch Exception e nil)))"
        {:keys [ok]} (proto/scan eng (p "(try ?&body (catch ?class ?e nil))") src)]
    (is (= [#:match{:text   "(try (g)\n   (catch Exception e nil))"
                    :start  18 :end 54
                    :groups ["(g)" "Exception" "e"]}]
           ok))
    (is (faithful? src ok))))

(deftest offsets-survive-tabs-and-crlf
  (let [src "(a)\r\n\t(println 1)\r\n  (b (println 2))"
        {:keys [ok]} (proto/scan eng (p "(println ?&args)") src)]
    (is (= ["(println 1)" "(println 2)"] (mapv :match/text ok)))
    (is (faithful? src ok))))

(deftest nested-matches-collapse-to-outermost
  (let [src "(println (println 1))"
        {:keys [ok]} (proto/scan eng (p "(println ?&args)") src)]
    (is (= [src] (mapv :match/text ok)))))

(deftest several-templates-are-alternatives
  (let [src "(foo 1) (bar 2) (baz 3)"]
    (is (= ["(foo 1)" "(baz 3)"]
           (mapv :match/text (:ok (proto/scan eng (p "(foo ?x)\n(baz ?y)") src)))))))

(deftest match?-agrees-with-scan
  (is (= {:ok true} (proto/match? eng (p "(foo ?x)") "(foo 1)")))
  (is (= {:ok false} (proto/match? eng (p "(foo ?x)") "(bar 1)")))
  (is (= {:ok false} (proto/match? eng (p "(foo ?x)") ""))))

(deftest failures-are-results-never-throws
  (testing "unparseable subject is an error, not an empty answer"
    (is (= :pattern/unparseable-subject (:error (proto/scan eng (p "x") "(ns x")))))
  (testing "bad and empty expressions"
    (is (= :pattern/bad-expression (:error (proto/scan eng (p "(a") "x"))))
    (is (= :pattern/bad-expression (:error (proto/scan eng (p "  ") "x")))))
  (testing "a flag is refused, never dropped"
    (is (= :pattern/unsupported-flag
           (:error (proto/match? eng (assoc (p "x") :pattern/flags #{:case-insensitive}) "x"))))))

(deftest template-captures-skip-matcher-heads-and-blanks
  (is (= [:before :host :opts :after]
         (engine/template-captures
          '(:require ?&before [(?re "^h" ?host) ?&opts] _& _ ?&after ?host)))))

;;; projection

(def ^:private structural-entries
  (filter (comp #{:structural} :kind) builtin/builtins))

(deftest every-structural-builtin-projects-and-roundtrips
  (is (seq structural-entries))
  (is (= (count structural-entries) (count (system/structural-patterns builtin/builtins))))
  (doseq [{:keys [key patterns] :as entry} structural-entries
          :let [pat (system/->pattern entry)]]
    (testing key
      (is (m/validate ps/Pattern pat))
      (is (= (keyword "carto" (name key)) (:pattern/id pat)))
      (is (= patterns (:ok (engine/read-templates (:pattern/expr pat))))))))

(deftest roundtrip-is-printer-independent
  (doseq [len [nil 1] lvl [nil 1]]
    (binding [*print-length* len *print-level* lvl]
      (is (= (:patterns (first structural-entries))
             (:ok (engine/read-templates
                   (:pattern/expr (system/->pattern (first structural-entries))))))))))

(deftest detector-entries-are-not-projected
  (is (not-any? #(= "closed-dispatch" (name (:pattern/id %)))
                (system/structural-patterns builtin/builtins))))

;;; wiring + registry walk

(deftest loading-registers-engine-and-library
  (is (= eng (get (registry/registered-engines) :structural)))
  (is (= {:ok true}
         (pattern/match? :carto/silent-catch "(try (x) (catch Throwable t nil))"))))

(deftest every-registered-structural-pattern-honours-the-contract
  (let [src     (slurp "src/hive_carto/cartography/patterns/builtin.clj")
        carto   (->> (registry/registered-patterns)
                     vals
                     (filter (comp #{:structural} :pattern/engine)))]
    (is (= (count structural-entries) (count carto)))
    (doseq [{:pattern/keys [id]} carto
            :let [{:keys [ok] :as res} (pattern/scan id src)]]
      (testing id
        (is (vector? ok) (pr-str res))
        (is (faithful? src ok))))))

;;; property

(def ^:private gen-form
  (gen/recursive-gen
   (fn [inner]
     (gen/one-of [(gen/fmap #(apply list %) (gen/vector inner 0 4))
                  (gen/fmap #(apply list 'println %) (gen/vector inner 0 3))
                  (gen/vector inner 0 3)]))
   (gen/elements '[a b println 1 :k "s"])))

(def ^:private gen-source
  (gen/let [forms (gen/vector gen-form 0 6)
            seps  (gen/vector (gen/elements [" " "\n" "\t" "\r\n" "\n  "]) (count forms))]
    (str/join (interleave seps (map pr-str forms)))))

(defspec scan-honours-the-engine-contract 100
  (prop/for-all [src gen-source]
    (let [{:keys [ok]} (proto/scan eng (p "(println ?&args)") src)]
      (and (faithful? src ok)
           (= (boolean (seq ok)) (:ok (proto/match? eng (p "(println ?&args)") src)))))))

(defspec every-match-reads-as-the-template-head 50
  (prop/for-all [src gen-source]
    (every? #(= 'println (first (edn/read-string (:match/text %))))
            (:ok (proto/scan eng (p "(println ?&args)") src)))))
