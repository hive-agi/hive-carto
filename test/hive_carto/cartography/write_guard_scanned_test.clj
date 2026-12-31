;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.write-guard-scanned-test
  "The write guard over a real repository and a real scan (an earlier bug report, round 2): a correct write lands, and no write or
   delete takes out another form."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.composites :as composites]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-carto.cartography.handlers.refactor-tx :as refactor-tx]
            [hive-carto.cartography.test-support.scanned-repo :refer [call-on without]]
            [hive-shape.parse.semantics :as semantics]))

(def ^:private qn "acme.a/target")

(defn- write [new-body & [more]]
  (fn [{:keys [pid]}] (form-ops/handle-write-form (merge {:qn qn :scope pid :new-body new-body} more))))

(defn- write-file [new-body]
  (fn [{:keys [pid file]}] (form-ops/handle-write-form {:qn qn :scope pid :file file :new-body new-body})))

(defn- tx [op]
  (fn [{:keys [pid]}] (refactor-tx/handle-refactor-tx {:scope pid :preview? false :ops [(merge {:qn qn} op)]})))

(defn- delete [& [more]]
  (fn [{:keys [pid]}] (form-ops/handle-delete-form (merge {:qn qn :scope pid} more))))

(defn- delete-file []
  (fn [{:keys [pid file]}] (form-ops/handle-delete-form {:qn qn :scope pid :file file})))

(defn- writes [new-body]
  {"by scope" (write new-body) "by :file" (write-file new-body)
   "refactor-tx" (tx {:op :write-form :new-body new-body})})

(defn- deletes []
  {"by scope" (delete) "by :file" (delete-file) "refactor-tx" (tx {:op :delete-form})})

(defn- shifted
  "`source` after a definition was added above its forms: every row a scan made
   of `source` now names a line three too low."
  [source]
  (let [i (inc (str/index-of source "\n"))]
    (str (subs source 0 i) "\n(def moved-in 1)\n" (subs source i))))

(defn- lands
  "`old` in the scanned `m` becomes `new`, and nothing else changes."
  [{:keys [source] :as m} old new call!]
  (let [[res after] (call-on m call!)]
    (is (nil? (:error res)) (pr-str res))
    (is (= (without source old new) after))))

(defn- refused
  "Nothing changes; answers the refusal text."
  [{:keys [source] :as m} call!]
  (let [[res after] (call-on m call!)]
    (is (some? (:error res)) (pr-str res))
    (is (= source after))
    (str (:error res) " " (:detail res))))

;; ---------------------------------------------------------------------------
;; R1: a dialect file is judged as its reader sees it
;; ---------------------------------------------------------------------------

(def ^:private cljel
  "(ns acme.a)\n\n(def slash ?/)\n\n(defn kept [x] (1+ x))\n\n(defn target [x] (1- x))\n")

(deftest a-cljel-file-with-elisp-tokens-is-written-by-name
  (doseq [[way call!] (writes "(defn target [x] (1+ (1- x)))")]
    (testing way
      (lands {:source cljel :path "src/acme/a.cljel"} "(defn target [x] (1- x))" "(defn target [x] (1+ (1- x)))" call!))))

(deftest a-cljel-file-with-elisp-tokens-is-deleted-by-name
  (doseq [[way call!] (deletes)]
    (testing way
      (let [[res after] (call-on {:source cljel :path "src/acme/a.cljel"} call!)]
        (is (nil? (:error res)) (pr-str res))
        (is (= "(ns acme.a)\n\n(def slash ?/)\n\n(defn kept [x] (1+ x))" (str/trimr after)))))))

(deftest a-stale-cljel-row-replaces-nothing-and-quotes-the-file
  (let [source "(ns acme.a)\n\n(defn kept [target] (1+ target))\n"]
    (is (str/includes? (refused {:source source :indexed "(ns acme.a)\n\n(defn target [x] (1+ x))\n"
                                 :path "src/acme/a.cljel"}
                                (write "(defn target [x] 2)"))
                       "`(defn kept [target] (1+ target))`"))))

;; ---------------------------------------------------------------------------
;; R2: a namespaced def head defines the plain symbol after it
;; ---------------------------------------------------------------------------

(def ^:private aliased-test
  "(ns acme.a (:require [clojure.test :as t]))\n\n(def kept 1)\n\n(t/deftest target (t/is true))\n\n(t/deftest other (t/is (= target 1)))\n")

(deftest an-aliased-deftest-is-written-by-name
  (doseq [[index m]   {"fresh"   {:source aliased-test}
                       "shifted" {:source (shifted aliased-test) :indexed aliased-test}}
          [way call!] (writes "(t/deftest target (t/is false))")]
    (testing (str index " index, " way)
      (lands m "(t/deftest target (t/is true))" "(t/deftest target (t/is false))" call!))))

(deftest an-aliased-deftest-in-a-wrapper-is-written-without-the-wrapper
  (lands {:source "(ns acme.a (:require [clojure.test :as t]))\n\n(do (t/deftest target (t/is true))\n  (t/deftest kept (t/is true)))\n"}
         "(t/deftest target (t/is true))" "(t/deftest target 1)" (write "(t/deftest target 1)")))

(defn- with-deftest-grammar [grammar f]
  ;; An earlier dependency scan can teach hive-shape this head for the JVM.
  ;; Exercise both vocabularies and put back just the head we changed.
  (let [head 'clojure.test/deftest
        prior (semantics/unregister! head)]
    (try
      (when grammar (semantics/register! head grammar))
      (f)
      (finally
        (semantics/unregister! head)
        (when prior (semantics/register! head prior))))))

(deftest a-delete-of-an-aliased-deftest-says-where-it-stands
  (let [target "(t/deftest target (t/is true))"
        expected (without aliased-test (str target "\n\n") "")
        grammar (semantics/positional {:type :deftest :name-index 1
                                       :name-style :symbol :address-style :qualified})]
    (doseq [[vocabulary entry] [["without grammar" nil] ["with grammar" grammar]]
            [way call!] (deletes)]
      (testing (str vocabulary ", " way)
        (let [[res after] (with-deftest-grammar entry #(call-on {:source aliased-test} call!))]
          (if (:error res)
            (let [text (str (:error res) " " (:detail res))]
              (is (= aliased-test after))
              (is (str/includes? text (str "line 5 holds `" target "`")) text)
              (is (not (str/includes? text "No form named")) text))
            (do
              (is (true? (or (:ok res) (:ok? res))) (pr-str res))
              (is (= expected after)))))))))

(deftest a-plain-definition-wins-over-a-namespaced-head
  (let [source "(ns acme.a (:require [clojure.spec.alpha :as s]))\n\n(s/def target int?)\n\n(def target 1)\n"]
    (doseq [[index m] {"fresh" {:source source} "shifted" {:source (shifted source) :indexed source}}]
      (testing index
        (lands m "(def target 1)" "(def target 2)" (write "(def target 2)"))))))

(deftest a-namespaced-call-that-starts-with-def-is-not-a-definition
  (doseq [call ["(cfg/default-setup target)" "(cfg/defer target)"]]
    (testing call
      (refused {:source  (str "(ns acme.a (:require [acme.cfg :as cfg]))\n\n" call "\n")
                :indexed "(ns acme.a (:require [acme.cfg :as cfg]))\n\n(defn target [] 1)\n"}
               (write "(defn target [] 1)")))))

;; ---------------------------------------------------------------------------
;; R3: a delete leaves every other form
;; ---------------------------------------------------------------------------

(deftest a-delete-never-takes-the-neighbour-on-its-line
  (doseq [[way call!] (assoc (deletes) "by line" (delete {:target-line 3}))]
    (testing way
      (let [text (refused {:source "(ns acme.a)\n\n(defn kept [] 1) (defn target [x] x)\n"} call!)]
        (when-not (= "refactor-tx" way)
          (is (str/includes? text "`(defn kept [] 1)`") text)
          (is (not (str/includes? text "inside another form")) text))))))

(deftest a-delete-of-the-first-form-of-a-line-lands
  (doseq [[way call!] (deletes)]
    (testing way
      (let [[res after] (call-on {:source "(ns acme.a)\n\n(defn target [x] x) (defn kept [] 1)\n"} call!)]
        (is (nil? (:error res)) (pr-str res))
        (is (not (str/includes? after "target")))
        (is (str/includes? after "(defn kept [] 1)"))))))

;; ---------------------------------------------------------------------------
;; R4: a lone declare gives way to its definition
;; ---------------------------------------------------------------------------

(deftest a-lone-declare-is-replaced-by-its-definition
  (doseq [declared ["(declare target)" "(declare ^:private target)"]
          call!    [(write "(defn target [] 1)") (write-file "(defn target [] 1)")]]
    (testing declared
      (lands {:source (str "(ns acme.a)\n\n" declared "\n\n(defn kept [] (target))\n")}
             declared "(defn target [] 1)" call!))))

(deftest a-declare-is-left-alone
  (testing "when its name is defined below"
    (let [source "(ns acme.a)\n\n(declare target)\n\n(defn kept [] (target))\n\n(defn target [] 1)\n"]
      (doseq [[index m] {"fresh" {:source source} "shifted" {:source (shifted source) :indexed source}}]
        (testing index
          (lands m "(defn target [] 1)" "(defn target [] 2)" (write "(defn target [] 2)"))))))
  (testing "when it declares another name too"
    (refused {:source "(ns acme.a)\n\n(declare target kept)\n\n(def later 1)\n"} (write "(defn target [] 1)"))))

;; ---------------------------------------------------------------------------
;; R6: the reason a refusal names is true
;; ---------------------------------------------------------------------------

(deftest a-refusal-names-the-cause-it-knows
  (let [indexed "(ns acme.a)\n\n(defn target [x] x)\n"
        stale   "(ns acme.a)\n\n(defn kept [target] target)\n"]
    (testing "the file changed after the scan"
      (let [text (refused {:source stale :indexed indexed} (write "(defn target [x] 1)"))]
        (is (str/includes? text "other bytes") text)))
    (testing "no hash was stored, so the cause is not known"
      (let [text (refused {:source (str stale "\n(println 1)\n") :indexed (str indexed "\n(println 1)\n")}
                          (write "(defn target [x] 1)"))]
        (is (str/includes? text "not known") text)
        (is (not (str/includes? text "another checkout")) text)))))

(deftest a-worktree-refusal-does-not-claim-the-form-is-gone
  (let [source "(ns acme.a)\n\n(defn target [x] x)\n"]
    (call-on {:source source}
             (fn [{:keys [wt wt-scope]}]
               (let [copy (str wt "/src/acme/a.clj")]
                 (spit copy (shifted source))
                 (let [res  (form-ops/handle-write-form {:qn qn :scope wt-scope :new-body "(defn target [x] 1)"})
                       text (:text res)]
                   (when (not= (slurp copy) (without (shifted source) "(defn target [x] x)" "(defn target [x] 1)"))
                     (is (= (shifted source) (slurp copy)))
                     (is (not (str/includes? text "form is gone")) text))
                   res))))))

;; ---------------------------------------------------------------------------
;; R7: rename-symbol on a stale file
;; ---------------------------------------------------------------------------

(defn- rename [& [file?]]
  (fn [{:keys [pid file]}]
    (composites/handle-rename-symbol (cond-> {:qn qn :new-name "renamed" :scope pid :preview? false}
                                       file? (assoc :file file)))))

(deftest a-rename-on-a-stale-file-changes-nothing
  (doseq [source ["(ns acme.a)\n\n(defn kept [target] (inc target))\n"
                  "(ns acme.a)\n\n(defn other [] 1)\n\n(defn kept [target] (inc target))\n"]
          file?  [false true]]
    (testing (str source (when file? "with :file"))
      (let [text (refused {:source source :indexed "(ns acme.a)\n\n(defn target [x] (inc x))\n"} (rename file?))]
        (is (not (str/includes? text "not indexed")) text)))))

(deftest a-rename-follows-a-form-that-only-moved
  (doseq [[source old new] [["(ns acme.a)\n\n(defn target [] 1)\n" "(defn target [] 1)" "(defn renamed [] 1)"]
                            ["(ns acme.a (:require [clojure.test :as t]))\n\n(t/deftest target 1)\n"
                             "(t/deftest target 1)" "(t/deftest renamed 1)"]]]
    (testing source
      (lands {:source (shifted source) :indexed source} old new (rename true)))))
