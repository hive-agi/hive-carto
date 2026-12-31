(ns hive-carto.cartography.handlers.foreign-header-edit-test
  "ensure-require and ns-edit on a file a language tier claims never reach the
   Clojure reader and never write unless asked. Measured before the fix:
   ensure-require on an .elm file whose text held `(ns 1)` WROTE
   `(:require [Dict])` into it with :preview? true.

   Every refused or previewed call leaves the file byte-identical, for .elm
   and .rs, including a source containing `(ns 1)`."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.foreign-ops :as fops]
            [hive-carto.cartography.handlers.structural :as structural]
            [hive-carto.cartography.lang.ports :as ports]))

(def elm-source
  "module Probe exposing (f, ns)\n\n\nns x =\n    x\n\n\nf =\n    (ns 1)\n")

(def rs-source
  "//! crate doc\nuse std::fmt;\n\nfn ns(x: i32) -> i32 { (ns 1) }\n")

(defn- tier
  "A tier claiming `ext`. With `imports-fn`, it satisfies ILangImports."
  [lang ext imports-fn]
  (if imports-fn
    (reify
      ports/ILangDialect
      (language [_] lang)
      (claims-extension? [_ e] (= ext e))
      ports/ILangImports
      (-edit-imports [_ source ops] (imports-fn source ops)))
    (reify
      ports/ILangDialect
      (language [_] lang)
      (claims-extension? [_ e] (= ext e)))))

(defn- adds-a-line
  "An :imports entry that puts each added path on a line after the first."
  [source {:keys [add]}]
  (let [[h & t] (str/split source #"\n" -1)]
    {:ok (str/join "\n" (concat [h] (map #(str "import " %) add) t))}))

(defn- temp-file [ext content]
  (let [f (java.io.File/createTempFile "header" (str "." ext))]
    (.deleteOnExit f)
    (spit f content)
    (.getAbsolutePath f)))

(defn- payload [r] (some-> (:text r) (json/read-str :key-fn keyword)))

(defn- refused? [r] (some? (:error (payload r))))

(defn- run [tier-for handler params]
  (binding [fops/*tier-for* tier-for]
    (handler params)))

(def calls
  "Every header call shape, each with preview? true and with preview? omitted."
  [[structural/handle-ensure-require {:ns "Dict"}]
   [structural/handle-ensure-require {:ns "Dict" :preview? true}]
   [structural/handle-ns-edit {:op "add-require" :ns "Dict"}]
   [structural/handle-ns-edit {:op "add-require" :ns "Dict" :preview? true}]
   [structural/handle-ns-edit {:op "remove-require" :ns "Dict" :preview? true}]
   [structural/handle-ns-edit {:op "add-import" :class "java.util.List"}]
   [structural/handle-ns-edit {:op "add-require" :ns "Dict" :as "D"}]
   [structural/handle-ensure-require {:ns "Dict" :refer ["empty"]}]])

(deftest a-tier-without-imports-refuses-every-call-and-writes-nothing
  (doseq [[ext src lang] [["elm" elm-source :elm] ["rs" rs-source :rust]]
          [handler params] calls]
    (let [file (temp-file ext src)
          t    (tier lang ext nil)
          r    (run (fn [f] (when (str/ends-with? f (str "." ext)) t)) handler (assoc params :file file))]
      (testing (str ext " " (pr-str params))
        (is (refused? r) (str "refused, not answered ok: " (:text r)))
        (is (= src (slurp file)) "byte-identical after a refused call")
        (is (not (str/includes? (str (:text r)) "colon")) "the Clojure reader never ran")))))

(deftest a-tier-with-imports-previews-without-writing-and-refuses-clojure-only-params
  (doseq [[ext src lang] [["elm" elm-source :elm] ["rs" rs-source :rust]]]
    (let [t (tier lang ext adds-a-line)
          tier-for (fn [f] (when (str/ends-with? f (str "." ext)) t))]
      (testing (str ext ": preview answers the planned content and writes nothing")
        (doseq [[handler params] [[structural/handle-ensure-require {:ns "Dict" :preview? true}]
                                  [structural/handle-ns-edit {:op "add-require" :ns "Dict" :preview? true}]]]
          (let [file (temp-file ext src)
                r    (run tier-for handler (assoc params :file file))
                p    (payload r)]
            (is (not (refused? r)) (:text r))
            (is (true? (:preview? p)))
            (is (str/includes? (:new-content p) "import Dict"))
            (is (not (str/includes? (:new-content p) ":require")) "never a Clojure require")
            (is (= src (slurp file)) "byte-identical after a preview"))))
      (testing (str ext ": Clojure-only params and ops are refused by name")
        (doseq [[handler params reason] [[structural/handle-ns-edit {:op "add-import" :class "java.util.List"} "op-not-supported-by-tier"]
                                         [structural/handle-ns-edit {:op "add-require" :ns "Dict" :as "D"} "clojure-only-params"]
                                         [structural/handle-ensure-require {:ns "Dict" :refer ["empty"]} "clojure-only-params"]]]
          (let [file (temp-file ext src)
                r    (run tier-for handler (assoc params :file file))]
            (is (refused? r))
            (is (= reason (some-> (payload r) :reason name)) (:text r))
            (is (= src (slurp file)) "byte-identical after a refusal"))))
      (testing (str ext ": without preview? the tier's edit lands, and only it")
        (let [file (temp-file ext src)
              r    (run tier-for structural/handle-ensure-require {:file file :ns "Dict"})]
          (is (not (refused? r)) (:text r))
          (is (= (:ok (adds-a-line src {:add ["Dict"]})) (slurp file))))))))

(deftest an-extension-no-tier-claims-is-refused-by-name
  (let [file (temp-file "zzz" "(ns 1)\n")]
    (doseq [[handler params] calls]
      (let [r (run (constantly nil) handler (assoc params :file file))]
        (is (refused? r))
        (is (str/includes? (str (:text r)) "no tier for .zzz"))
        (is (= "(ns 1)\n" (slurp file)))))))

(deftest a-clojure-file-keeps-the-clojure-path-and-ensure-require-honours-preview
  (let [src  "(ns a.b)\n"
        file (temp-file "clj" src)
        r    (run (constantly nil) structural/handle-ensure-require
                  {:file file :ns "clojure.string" :preview? true})
        p    (payload r)]
    (is (not (refused? r)) (:text r))
    (is (true? (:preview? p)))
    (is (str/includes? (:new-content p) "(:require [clojure.string])"))
    (is (= src (slurp file)) "a Clojure preview writes nothing either")))
