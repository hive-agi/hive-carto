(ns hive-carto.cartography.handlers.write-form-nameless-inline-test
  "Nameless write-form (:file + :target-line + :target-col, no :qn) addresses
   the sexp that STARTS at that coordinate: an inner sexp of a multi-line
   top-level form, a string literal included, or a top-level form start.

   Regression for an earlier bug report."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-carto.carto-editing.coordinate-patch :as cp]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-shape.core :as shape]))

;; =============================================================================
;; Fixture
;; =============================================================================

(def ^:private src
  "Line map: ns 1, `(def tool-def` 3, `{:name` 4, `:params` 5 (outer params
   map at col 12, `{:type` map at col 22), `:description` 6 (key col 23,
   string col 36), `:count` 7, `:handler` 8."
  (str "(ns my.app.tools)\n"
       "\n"
       "(def tool-def\n"
       "  {:name \"agent\"\n"
       "   :params {:command {:type \"string\"\n"
       "                      :description \"old description\"}\n"
       "            :count {:type \"integer\"}}\n"
       "   :handler identity})\n"))

(def ^:private same-line-src
  "Two top-level forms on line 3: `(def a 1)` at col 1, `(def b 2)` at col 11."
  (str "(ns my.app.pair)\n\n"
       "(def a 1) (def b 2)\n"))

(defn- temp-clj-file
  [content]
  (let [f (doto (java.io.File/createTempFile "write-form-nameless-" ".clj") .deleteOnExit)]
    (spit f content)
    (.getAbsolutePath f)))

(defn- decode
  [result]
  (let [text (or (:text result) (pr-str result))]
    (try (let [p (json/read-str text :key-fn keyword)]
           (if (map? p) p {:text text}))
         (catch Exception _ {:text text}))))

(defn- write!
  [path line col body & {:as extra}]
  (decode (form-ops/handle-write-form
           (merge {:file path :new-body body :target-line line :target-col col}
                  extra))))

;; =============================================================================
;; The friction: inner sexps of a multi-line top-level form
;; =============================================================================

(deftest inner-string-literal-is-patched-in-place
  (let [path (temp-clj-file src)
        d    (write! path 6 36 "\"new description\"")]
    (is (true? (:ok d)) (pr-str d))
    (is (true? (:sub-form? d)) (pr-str d))
    (is (= (str/replace src "\"old description\"" "\"new description\"")
           (slurp path))
        "only the string changed")
    (is (= "\"old description\"" (:replaced d)))))

(deftest enclosing-inner-map-is-patched-in-place
  (let [path (temp-clj-file src)
        d    (write! path 5 22 "{:type \"keyword\"}")
        out  (slurp path)]
    (is (true? (:ok d)) (pr-str d))
    (is (str/includes? out ":params {:command {:type \"keyword\"}\n            :count") out)
    (is (str/includes? out "(def tool-def\n  {:name \"agent\"") "the rest of the def survives")))

(deftest inner-patch-preview-writes-nothing
  (let [path (temp-clj-file src)
        d    (write! path 6 36 "\"new description\"" :preview? true)]
    (is (true? (:ok d)) (pr-str d))
    (is (= src (slurp path)))))

(deftest inner-key-position-is-still-refused
  (let [path (temp-clj-file src)
        d    (write! path 6 23 ":doc")]
    (is (str/includes? (str (:error d) (:text d)) "KEY") (pr-str d))
    (is (= src (slurp path)))))

;; =============================================================================
;; Top-level coordinates keep the positional whole-form contract
;; =============================================================================

(deftest top-level-start-coordinate-replaces-the-whole-form
  (let [path (temp-clj-file src)
        d    (write! path 3 1 "(def tool-def {:name \"agent\"})")]
    (is (true? (:ok d)) (pr-str d))
    (is (= "(ns my.app.tools)\n\n(def tool-def {:name \"agent\"})\n" (slurp path)))))

(deftest same-line-top-level-forms-are-disambiguated-by-col
  (let [path (temp-clj-file same-line-src)
        d    (write! path 3 11 "(def b 3)")]
    (is (true? (:ok d)) (pr-str d))
    (is (= "(ns my.app.pair)\n\n(def a 1) (def b 3)\n" (slurp path)))))

;; =============================================================================
;; The pure classifier and the port-driven applier
;; =============================================================================

(deftest coordinate-kind-classifies-the-coordinate
  (testing "inner sexps, a string literal included"
    (is (= :inner (cp/coordinate-kind src 6 36)))
    (is (= :inner (cp/coordinate-kind src 5 22)))
    (is (= :inner (cp/coordinate-kind src 4 3))))
  (testing "top-level starts"
    (is (= :top-level (cp/coordinate-kind src 3 1)))
    (is (= :top-level (cp/coordinate-kind same-line-src 3 11))))
  (testing "no sexp starts there: the positional path owns the answer"
    (is (= :top-level (cp/coordinate-kind src 6 40)))
    (is (= :top-level (cp/coordinate-kind "(def broken" 1 1)))))

(defn- memory-ports
  "In-memory ports over an atom {path content}."
  [files]
  {:read-file   (fn [path] (get @files path))
   :write-file! (fn [path content] (swap! files assoc path content) nil)
   :splice-sexp (fn [{:keys [file] :as params}]
                  (hive-shape.core/splice-sexp-at
                   (-> params (dissoc :file) (assoc :source (get @files file)))))})

(deftest patch-inner-runs-through-its-ports
  (let [files (atom {"mem.clj" src})
        ports (memory-ports files)]
    (testing "apply writes through :write-file!"
      (let [r (cp/patch-inner! ports {:file "mem.clj" :target-line 6 :target-col 36
                                      :new-body "\"x\""})]
        (is (true? (:ok r)) (pr-str r))
        (is (str/includes? (get @files "mem.clj") ":description \"x\"}"))))
    (testing "a byte-identical splice is reported, not written"
      (let [before (get @files "mem.clj")
            r      (cp/patch-inner! (assoc ports :write-file!
                                           (fn [_ _] (throw (ex-info "no write" {}))))
                                    {:file "mem.clj" :target-line 6 :target-col 36
                                     :new-body "\"x\""})]
        (is (true? (:unchanged? r)) (pr-str r))
        (is (= before (get @files "mem.clj")))))
    (testing "a splice error is passed through and nothing is written"
      (let [r (cp/patch-inner! ports {:file "mem.clj" :target-line 6 :target-col 40
                                      :new-body "\"y\""})]
        (is (string? (:error r)) (pr-str r))))))

(deftest write-nameless-routes-by-coordinate-kind
  (let [files     (atom {"mem.clj" src})
        positional (atom [])
        ports     (assoc (memory-ports files)
                         :write-positional (fn [params] (swap! positional conj params)
                                             {:ok true :mode :single-file}))]
    (testing "an inner coordinate never reaches the positional port"
      (is (true? (:sub-form? (cp/write-nameless! ports {:file "mem.clj" :target-line 6
                                                       :target-col 36 :new-body "\"z\""}))))
      (is (empty? @positional)))
    (testing "a top-level start, and a line-only write, go positional with :qn nil"
      (cp/write-nameless! ports {:file "mem.clj" :target-line 3 :target-col 1
                                 :new-body "(def tool-def 1)"})
      (cp/write-nameless! ports {:file "mem.clj" :target-line 3 :new-body "(def tool-def 1)"})
      (is (= 2 (count @positional)))
      (is (every? #(and (contains? % :qn) (nil? (:qn %))) @positional)))))
