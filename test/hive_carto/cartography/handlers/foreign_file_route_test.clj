(ns hive-carto.cartography.handlers.foreign-file-route-test
  "CARTO-RUST-TIER-UNREACHABLE, single-file slice: a read-form / write-form
   that names a `:file` routes by that file's extension. A file a mounted tier
   owns reaches the tier even when the index does not resolve the qn; a file
   with an extension nobody owns is refused by name. Neither ever reaches the
   Clojure reader, which reads `//!` as an invalid symbol.

   Seams are bound (`*tier-for*`, `*locate*`, `*workspace*`); no var is
   redefined."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.foreign-ops :as fops]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-carto.cartography.lang.ports :as ports]
            [hive-carto.cartography.lang.stub-tier :as stub]))

(def ^:private qn
  "The qn the field report used, as `scan-polyglot` minted it."
  "crates.cljrs-runtime.src.interp.eval/jvm_static_member")

(def ^:private rs-source
  (str/join "\n" ["//! Interpreter evaluation: the `//!` inner doc the Clojure reader chokes on."
                  ""
                  "/// Static member access."
                  "fn jvm_static_member() {}"
                  ""
                  "fn other() {}"
                  ""]))

(defn- rs-tier
  "A tier shaped like Rust's: claims .rs, parses `fn <name>` declarations
   (a `///` doc above one begins it), and edits through the toy tier."
  []
  (let [toy   (stub/toy-tier)
        decl? #(str/starts-with? % "fn ")]
    (reify
      ports/ILangDialect
      (language [_] :rs)
      (claims-extension? [_ ext] (= "rs" ext))

      ports/ILangRender
      (form-data? [_ _v] false)
      (render-node [_ _node] {:error "no rs form data here" :reason :render-failed})

      ports/ILangParse
      (parse-source [_ text]
        (let [ls (vec (str/split-lines text))]
          {:decls (vec (for [i (range (count ls)) :when (decl? (ls i))]
                         (let [start (loop [j i]
                                       (if (and (pos? j) (str/starts-with? (ls (dec j)) "///"))
                                         (recur (dec j))
                                         j))]
                           {:name      (second (re-find #"^fn (\w+)" (ls i)))
                            :container ""
                            :line      (inc start)})))}))

      ports/ILangEdit
      (declaration-extent [_ source line opts] (ports/declaration-extent toy source line opts))
      (edit-declaration [_ op source line new-text opts]
        (ports/edit-declaration toy op source line new-text opts))
      (verify-source [_ source] (ports/verify-source toy source)))))

(defn- rs-only
  "The file seam: the rs tier for a .rs path, no tier for anything else."
  [file]
  (when (str/ends-with? (str file) ".rs") (rs-tier)))

(defn- payload
  "The map a handler answered, decoded from the MCP text envelope (JSON, or
   EDN when clojure.data.json is absent)."
  [result]
  (when-let [text (:text result)]
    (or (when-let [read-str (try (requiring-resolve 'clojure.data.json/read-str)
                                 (catch Throwable _json-absent nil))]
          (read-str text :key-fn keyword))
        (edn/read-string text))))

(defn- kw [v] (when v (if (keyword? v) v (keyword v))))

(defn- temp-rs-file []
  (let [f (java.io.File/createTempFile "eval" ".rs")]
    (.deleteOnExit f)
    (spit f rs-source)
    (.getAbsolutePath f)))

(deftest read-form-on-an-rs-file-reaches-the-mounted-tier
  (testing "through the read-form handler, on a real file holding `//!`"
    (let [file (temp-rs-file)
          r    (binding [fops/*tier-for* rs-only
                         fops/*locate*   (constantly nil)]
                 (payload (form-ops/handle-read-form {:qn qn :file file :scope "clojurust"})))]
      (is (nil? (:error r)) (str "no reader error: " (:error r)))
      (is (= :foreign-tier (kw (:mode r))))
      (is (= :rs (kw (:language r))))
      (is (= 3 (:line r)) "the declaration starts at its own `///` doc")
      (is (str/includes? (:content r) "fn jvm_static_member()"))
      (is (not (str/includes? (:content r) "//!")) "the module doc is not part of it"))))

(deftest write-form-on-an-rs-file-reaches-the-mounted-tier
  (let [file "/x/crates/cljrs-runtime/src/interp/eval.rs"
        ws   (stub/workspace {file rs-source})
        r    (binding [fops/*workspace* ws
                       fops/*tier-for*  rs-only
                       fops/*locate*    (constantly nil)]
               (payload (fops/write-form {:qn       qn
                                          :file     file
                                          :new-body "/// Static member access.\nfn jvm_static_member() { todo!() }"
                                          :scope    "clojurust"})))]
    (is (true? (:ok r)) (str "written by the tier: " (:error r)))
    (is (= :foreign-tier (kw (:mode r))))
    (is (= [file] @(:writes ws)))
    (is (= (str/join "\n" ["//! Interpreter evaluation: the `//!` inner doc the Clojure reader chokes on."
                           ""
                           "/// Static member access."
                           "fn jvm_static_member() { todo!() }"
                           ""
                           "fn other() {}"
                           ""])
           (get @(:files ws) file))
        "exactly that declaration changed")))

(deftest a-qn-the-file-does-not-declare-is-refused-by-the-tier
  (let [file "/x/eval.rs"
        ws   (stub/workspace {file rs-source})
        r    (binding [fops/*workspace* ws
                       fops/*tier-for*  rs-only
                       fops/*locate*    (constantly nil)]
               (payload (fops/read-form {:qn "crates.x/nope" :file file :scope "s"})))]
    (is (str/includes? (:error r) "no declaration named `nope`"))
    (is (not (str/includes? (:error r) "Invalid symbol")))))

(deftest an-extension-no-tier-owns-is-refused-by-name
  (binding [fops/*tier-for* (constantly nil)
            fops/*locate*   (constantly nil)]
    (testing "read-form"
      (let [r (payload (form-ops/handle-read-form {:qn "a.b/c" :file "/x/thing.zzz" :scope "s"}))]
        (is (str/includes? (:error r) "no tier for .zzz"))))
    (testing "write-form"
      (let [r (payload (fops/write-form {:qn "a.b/c" :file "/x/thing.zzz" :new-body "c" :scope "s"}))]
        (is (str/includes? (:error r) "no tier for .zzz"))))
    (testing "a Clojure file still falls through to the Clojure reader"
      (is (nil? (fops/read-form {:qn "a.b/c" :file "/x/a.clj" :scope "s"})))
      (is (nil? (fops/write-form {:qn "a.b/c" :file "/x/a.cljc" :new-body "(def c 1)" :scope "s"}))))
    (testing "a request with no :file is untouched"
      (is (nil? (fops/read-form {:qn "a.b/c" :scope "s"}))))))

(deftest the-fixture-is-what-the-clojure-reader-refuses
  (is (thrown? Exception (read-string rs-source))
      "guard on the fixture: handed to the Clojure reader, its `//!` line is a reader error"))
