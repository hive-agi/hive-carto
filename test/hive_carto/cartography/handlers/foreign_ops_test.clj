(ns hive-carto.cartography.handlers.foreign-ops-test
  "The BOUNDARY: what lands on disk, what is re-indexed, and what falls through.

   Every effect goes through `IWorkspace`, so these tests drive the real
   handlers with a recording double — no temp directory, no `with-redefs`,
   and the assertions are about what the port RECEIVED."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-carto.carto-editing.foreign-form :as ff]
            [hive-carto.cartography.handlers.foreign-ops :as fops]
            [hive-carto.cartography.lang.stub-tier :as stub]
            [clojure.edn :as edn]
            [hive-carto.cartography.lang.ports :as ports]))

(def ^:private file "/x/a.toy")

(def ^:private source
  (str/join "\n" ["decl alpha end" "" "decl beta end" "" "decl gamma end" ""]))

(defn- target-fn
  "The locate seam, pinned to the toy tier and one in-memory file."
  [& {:keys [end-line] :or {end-line 3}}]
  (fn [_qn _scope]
    {:qn "toy/beta" :file file :line 3 :end-line end-line
     :tier (stub/toy-tier) :scope "toy-scope"}))

(defn- payload
  "The map a handler answered, decoded from the MCP text envelope.

   `to-json` degrades to `pr-str` when clojure.data.json is absent, so this
   reads both encodings rather than asserting on a JSON substring — a
   substring assertion passes on output that merely CONTAINS the word."
  [result]
  (when-let [text (:text result)]
    (or (when-let [read-str (try (requiring-resolve 'clojure.data.json/read-str)
                                 (catch Throwable _ nil))]
          (read-str text :key-fn keyword))
        (clojure.edn/read-string text))))

(defn- kw
  "Keyword values survive JSON as strings; compare in one vocabulary."
  [v]
  (when v (if (keyword? v) v (keyword v))))

(defn- run
  [handler params ws]
  (binding [fops/*workspace* ws
            fops/*locate*    (target-fn)]
    (payload (handler params))))

;; =============================================================================
;; Fall-through
;; =============================================================================

(deftest a-request-with-no-foreign-target-answers-nil
  (let [ws (stub/workspace {file source})]
    (binding [fops/*workspace* ws
              fops/*locate*    (constantly nil)]
      (is (nil? (fops/read-form {:qn "clj.ns/fn" :scope "s"})))
      (is (nil? (fops/write-form {:qn "clj.ns/fn" :new-body "x" :scope "s"})))
      (is (nil? (fops/insert-form {:after "clj.ns/fn" :new-body "x" :scope "s"})))
      (is (empty? @(:writes ws)) "nothing was written on a fall-through"))))

(deftest a-request-with-no-qn-answers-nil
  (binding [fops/*locate* (target-fn)]
    (is (nil? (fops/read-form {:scope "s"})))
    (is (nil? (fops/insert-form {:new-body "x" :scope "s"})))))

;; =============================================================================
;; read-form
;; =============================================================================

(deftest read-form-answers-the-declaration-and-its-extent
  (let [ws (stub/workspace {file source})
        r  (run fops/read-form {:qn "toy/beta" :scope "s"} ws)]
    (is (= "decl beta end" (:content r)))
    (is (= [3 3] [(:line r) (:end-line r)]))
    (is (= :toy (kw (:language r))))
    (is (= :index (kw (:extent-source r))))
    (is (= :foreign-tier (kw (:mode r))))
    (is (empty? @(:writes ws)) "a read writes nothing")))

(deftest form-data-crosses-the-boundary-as-edn-text
  (let [ws (stub/workspace {file source})
        r  (run fops/read-form {:qn "toy/beta" :scope "s"} ws)]
    (is (string? (:form-data r))
        "JSON has no namespaced keys, so a map here would arrive as
         {\"kind\" ...} and no longer be what write-form accepts")
    (is (= {:toy/kind :toy/decl :name "beta"}
           (edn/read-string (:form-data r)))
        "and what it does carry reads back as the node itself")))

;; =============================================================================
;; write-form
;; =============================================================================

(deftest write-form-lands-the-plan-and-reindexes-the-scope
  (let [ws (stub/workspace {file source})
        r  (run fops/write-form
                {:qn "toy/beta" :new-body "decl beta2 end" :scope "s"} ws)]
    (is (true? (:ok r)))
    (is (= [file] @(:writes ws)))
    (is (= ["toy-scope"] @(:reindexes ws))
        "the index is made to agree with what was written")
    (is (str/includes? (get @(:files ws) file) "decl beta2 end"))
    (is (false? (:rendered? r)))
    (is (true? (:verified? r)))))

(deftest write-form-generates-a-declaration-from-form-data
  (let [ws (stub/workspace {file source})
        r  (run fops/write-form
                {:qn "toy/beta"
                 :new-body (pr-str {:toy/kind :toy/decl :name "generated"})
                 :scope "s"}
                ws)]
    (is (true? (:ok r)))
    (is (true? (:rendered? r)) "form data was RENDERED, not spliced as text")
    (is (str/includes? (get @(:files ws) file) "decl generated end"))))

(deftest preview-computes-everything-and-writes-nothing
  (let [ws (stub/workspace {file source})
        r  (run fops/write-form
                {:qn "toy/beta" :new-body "decl beta2 end" :preview? true :scope "s"} ws)]
    (is (true? (:preview? r)))
    (is (str/includes? (:new-content r) "decl beta2 end"))
    (is (empty? @(:writes ws)))
    (is (empty? @(:reindexes ws)))
    (is (= source (get @(:files ws) file)) "the file on disk is untouched")))

(deftest a-refused-edit-writes-nothing
  (let [ws (stub/workspace {file source})
        r  (run fops/write-form
                {:qn "toy/beta" :new-body "decl BAD end" :scope "s"} ws)]
    (is (some? (:error r)))
    (is (empty? @(:writes ws)) "the gate refused, so no byte landed")
    (is (= source (get @(:files ws) file)))))

(deftest a-blank-body-is-refused-before-anything-is-read
  (let [ws (stub/workspace {file source})
        r  (run fops/write-form {:qn "toy/beta" :new-body "  " :scope "s"} ws)]
    (is (str/includes? (:error r) "new-body"))
    (is (empty? @(:writes ws)))))

(deftest a-pinned-file-that-disagrees-with-the-index-is-refused
  (let [ws (stub/workspace {file source})
        r  (run fops/write-form
                {:qn "toy/beta" :new-body "decl beta2 end"
                 :file "/somewhere/else.toy" :scope "s"} ws)]
    (is (str/includes? (:error r) "data-safety"))
    (is (empty? @(:writes ws)))))

(deftest reindex-can-be-declined-and-the-answer-says-so
  (let [ws (stub/workspace {file source})
        r  (run fops/write-form
                {:qn "toy/beta" :new-body "decl beta2 end"
                 :reindex? false :scope "s"} ws)]
    (is (true? (:ok r)))
    (is (= [file] @(:writes ws)))
    (is (empty? @(:reindexes ws)))
    (is (false? (:reindexed? r)))))

;; =============================================================================
;; insert-form
;; =============================================================================

(deftest insert-form-adds-a-declaration-and-keeps-the-anchor
  (let [ws (stub/workspace {file source})
        r  (run fops/insert-form
                {:after "toy/beta"
                 :new-body (pr-str {:toy/kind :toy/decl :name "delta"})
                 :scope "s"}
                ws)
        out (get @(:files ws) file)]
    (is (true? (:ok r)))
    (is (str/includes? out "decl beta end"))
    (is (str/includes? out "decl delta end"))
    (is (< (str/index-of out "decl beta end") (str/index-of out "decl delta end"))
        "the new declaration follows its anchor")))

(deftest insert-form-refuses-both-anchors-rather-than-picking-one
  (let [ws (stub/workspace {file source})
        r  (run fops/insert-form
                {:before "toy/beta" :after "toy/beta" :new-body "decl delta end"
                 :scope "s"} ws)]
    (is (str/includes? (:error r) ":before"))
    (is (empty? @(:writes ws)))))

(deftest insert-form-before-puts-the-declaration-ahead-of-its-anchor
  (let [ws  (stub/workspace {file source})
        r   (run fops/insert-form
                 {:before "toy/beta" :new-body "decl delta end" :scope "s"} ws)
        out (get @(:files ws) file)]
    (is (true? (:ok r)))
    (is (= (str/join "\n" ["decl alpha end" "" "decl delta end" "" "decl beta end"
                           "" "decl gamma end" ""])
           out)
        "one blank line between the new declaration and its anchor; neighbours untouched")))

(deftest insert-form-before-renders-form-data
  (let [ws (stub/workspace {file source})
        r  (run fops/insert-form
                {:before "toy/beta" :new-body (pr-str {:toy/kind :toy/decl :name "delta"})
                 :scope "s"} ws)]
    (is (true? (:rendered? r)))
    (is (< (str/index-of (get @(:files ws) file) "decl delta end")
           (str/index-of (get @(:files ws) file) "decl beta end")))))

(deftest insert-form-before-is-gated-by-the-tier
  (let [ws (stub/workspace {file source})
        r  (run fops/insert-form
                {:before "toy/beta" :new-body "decl BAD end" :scope "s"} ws)]
    (is (some? (:error r)))
    (is (empty? @(:writes ws)))))

;; =============================================================================
;; The pure layer stays pure
;; =============================================================================

(deftest planning-never-touches-the-workspace
  (let [ws (stub/workspace {file source})]
    (binding [fops/*workspace* ws]
      (ff/plan (stub/toy-tier) :replace source 3 3 "decl beta2 end"))
    (is (empty? @(:writes ws)))
    (is (empty? @(:reindexes ws)))))

;; =============================================================================
;; Positional addressing: :file + :target-line, no qn
;; =============================================================================

(def ^:private noted-source
  (str/join "\n" ["decl alpha end" "" "note: not a declaration" "" "decl gamma end" ""]))

(defn- run-positional
  "Drive a handler with NO qn: the file seam answers the toy tier, and the
   locate seam throws, so a green run proves no index lookup happened."
  ([handler params ws] (run-positional handler params ws (stub/toy-tier)))
  ([handler params ws tier]
   (binding [fops/*workspace* ws
             fops/*tier-for*  (fn [_file] tier)
             fops/*locate*    (fn [& _] (throw (ex-info "locate must not be called" {})))]
     (payload (handler params)))))

(deftest a-positional-write-reaches-the-tier-not-the-clojure-reader
  (let [ws (stub/workspace {file source})
        r  (run-positional fops/write-form
                           {:file file :target-line 3 :new-body "decl beta2 end" :scope "s"} ws)]
    (is (true? (:ok r)))
    (is (= :foreign-tier (kw (:mode r))))
    (is (= [3 3] (:replaced-lines r)))
    (is (= [file] @(:writes ws)))
    (is (= (str/join "\n" ["decl alpha end" "" "decl beta2 end" "" "decl gamma end" ""])
           (get @(:files ws) file))
        "exactly one declaration changed; its neighbours are byte-identical")))

(deftest a-positional-line-number-may-arrive-as-a-string
  (let [ws (stub/workspace {file source})
        r  (run-positional fops/write-form
                           {:file file :target-line "3" :new-body "decl beta2 end"
                            :preview? true :scope "s"} ws)]
    (is (true? (:preview? r)))
    (is (str/includes? (:new-content r) "decl beta2 end"))
    (is (empty? @(:writes ws)))))

(deftest a-positional-line-that-starts-no-declaration-is-refused
  (doseq [[line why] [[2 "a blank line"]
                      [3 "a line the tier parses as no declaration"]
                      [99 "a line past the end"]]]
    (let [ws (stub/workspace {file noted-source})
          r  (run-positional fops/write-form
                             {:file file :target-line line :new-body "decl x end" :scope "s"} ws)]
      (is (some? (:error r)) (str why " is refused"))
      (is (nil? (:ok r)) (str why " never answers ok"))
      (is (empty? @(:writes ws)) (str why " writes nothing"))
      (is (= noted-source (get @(:files ws) file))))))

(deftest a-positional-address-on-a-tier-that-cannot-parse-is-refused
  (let [ws (stub/workspace {file source})
        r  (run-positional fops/write-form
                           {:file file :target-line 3 :new-body "decl beta2 end" :scope "s"}
                           ws (stub/edit-only-tier))]
    (is (str/includes? (:error r) "address it by qn"))
    (is (empty? @(:writes ws)))))

(deftest a-positional-delete-removes-exactly-that-declaration
  (let [ws (stub/workspace {file source})
        r  (run-positional fops/delete-form {:file file :target-line 3 :scope "s"} ws)]
    (is (true? (:ok r)))
    (is (not (str/includes? (get @(:files ws) file) "decl beta end")))
    (is (str/includes? (get @(:files ws) file) "decl alpha end"))
    (is (str/includes? (get @(:files ws) file) "decl gamma end"))))

(deftest a-foreign-file-with-no-address-is-refused-not-handed-to-the-clojure-reader
  (let [ws (stub/workspace {file source})]
    (doseq [[handler params] [[fops/write-form  {:file file :new-body "decl x end" :scope "s"}]
                              [fops/delete-form {:file file :scope "s"}]
                              [fops/insert-form {:file file :new-body "decl x end" :scope "s"}]]]
      (let [r (run-positional handler params ws)]
        (is (some? r) "a foreign file never answers the nil that means fall through")
        (is (str/includes? (:error r) ":target-line"))))
    (is (empty? @(:writes ws)))))

(deftest a-file-no-tier-owns-still-falls-through
  (binding [fops/*tier-for* (constantly nil)
            fops/*locate*   (constantly nil)]
    (is (nil? (fops/write-form {:file "/x/a.clj" :target-line 3 :new-body "(def a 1)" :scope "s"})))
    (is (nil? (fops/insert-form {:file "/x/a.clj" :new-body "(def a 1)" :scope "s"})))
    (is (nil? (fops/delete-form {:file "/x/a.clj" :target-line 3 :scope "s"})))))

(defn- leading-comment-tier
  "A toy tier shaped like Rust's: its extent from a comment line runs on to
   the next declaration, and its parse reports every declaration with the
   line it begins on. `///` lines are the declaration's own doc and begin it;
   `//!` and `//` lines do not."
  []
  (let [toy      (stub/toy-tier)
        decl?    #(str/starts-with? % "decl")
        comment? #(or (str/blank? %) (str/starts-with? % "//"))]
    (reify
      ports/ILangDialect
      (language [_] :toy)
      (claims-extension? [_ ext] (= "toy" ext))

      ports/ILangParse
      (parse-source [_ text]
        (let [ls (vec (str/split-lines text))]
          {:decls (vec (for [i (range (count ls)) :when (decl? (ls i))]
                         (let [start (loop [j i]
                                       (if (and (pos? j) (str/starts-with? (ls (dec j)) "///"))
                                         (recur (dec j))
                                         j))]
                           {:name (second (str/split (ls i) #" ")) :container "" :line (inc start)})))}))

      ports/ILangEdit
      (declaration-extent [_ source line opts]
        (let [ls (vec (str/split-lines source))
              l  (get ls (dec line))]
          (if (and l (comment? l))
            (if-let [end (first (keep-indexed (fn [i x] (when (and (>= i line) (decl? x)) (inc i))) ls))]
              {:start-line line :end-line end}
              {:error "no declaration follows" :reason :invalid-address})
            (ports/declaration-extent toy source line opts))))
      (edit-declaration [this op source line new-text opts]
        (let [e (ports/declaration-extent this source line opts)]
          (if (:error e)
            e
            (let [ls (vec (str/split-lines source))]
              {:ok true
               :source (str (str/join "\n" (concat (subvec ls 0 (dec (:start-line e)))
                                                   (str/split-lines new-text)
                                                   (subvec ls (:end-line e))))
                            "\n")}))))
      (verify-source [_ source] {:ok source}))))

(deftest a-positional-line-above-a-declaration-is-refused-with-its-real-start
  (let [src (str/join "\n" ["//! module doc" "" "decl alpha end" "" "/// doc" "decl beta end" ""])
        ws  (stub/workspace {file src})
        r   (run-positional fops/write-form
                            {:file file :target-line 1 :new-body "//! new doc" :scope "s"}
                            ws (leading-comment-tier))]
    (is (some? (:error r)) "a module doc line is not the declaration below it")
    (is (= 3 (:starts-line r)) "the refusal names the line the declaration starts on")
    (is (empty? @(:writes ws)))
    (is (= src (get @(:files ws) file)) "the declaration below is not swallowed"))
  (testing "a doc comment that belongs to its declaration still starts it"
    (let [src (str/join "\n" ["decl alpha end" "" "/// doc" "decl beta end" ""])
          ws  (stub/workspace {file src})
          r   (run-positional fops/write-form
                              {:file file :target-line 3 :new-body "/// doc2\ndecl beta end" :scope "s"}
                              ws (leading-comment-tier))]
      (is (true? (:ok r)))
      (is (= [3 4] (:replaced-lines r)))))
  (testing "the declaration's own line is accepted"
    (let [src (str/join "\n" ["//! module doc" "" "decl alpha end" ""])
          ws  (stub/workspace {file src})
          r   (run-positional fops/write-form
                              {:file file :target-line 3 :new-body "decl alpha2 end" :scope "s"}
                              ws (leading-comment-tier))]
      (is (true? (:ok r)))
      (is (= (str/join "\n" ["//! module doc" "" "decl alpha2 end" ""]) (get @(:files ws) file))))))

(defn- run-by-name
  "Drive a handler whose qn the index does not know: the locate seam answers
   nil, so only the tier's own parse can resolve the name."
  [handler params ws]
  (binding [fops/*workspace* ws
            fops/*tier-for*  (fn [_file] (leading-comment-tier))
            fops/*locate*    (constantly nil)]
    (payload (handler params))))

(deftest a-bare-name-with-a-file-resolves-through-the-tiers-parse
  (let [src (str/join "\n" ["//! module doc" "" "decl alpha end" "" "/// doc" "decl beta end" ""])]
    (testing "one match is written at the line it starts on, doc included"
      (let [ws (stub/workspace {file src})
            r  (run-by-name fops/write-form
                            {:qn "beta" :file file :new-body "/// doc2\ndecl beta end" :scope "s"} ws)]
        (is (true? (:ok r)))
        (is (= [5 6] (:replaced-lines r)))
        (is (= (str/join "\n" ["//! module doc" "" "decl alpha end" "" "/// doc2" "decl beta end" ""])
               (get @(:files ws) file)))))
    (testing "read-form answers the declaration by its bare name"
      (let [r (run-by-name fops/read-form {:qn "alpha" :file file :scope "s"} (stub/workspace {file src}))]
        (is (= "decl alpha end" (:content r)))
        (is (= 3 (:line r)))))
    (testing "an unknown name is refused, not handed to the Clojure reader"
      (let [ws (stub/workspace {file src})
            r  (run-by-name fops/write-form {:qn "nope" :file file :new-body "decl x end" :scope "s"} ws)]
        (is (str/includes? (:error r) "no declaration named `nope`"))
        (is (empty? @(:writes ws))))))
  (testing "a name that matches several declarations is refused and each is listed"
    (let [src (str/join "\n" ["decl alpha end" "" "decl alpha end" ""])
          ws  (stub/workspace {file src})
          r   (run-by-name fops/write-form {:qn "alpha" :file file :new-body "decl x end" :scope "s"} ws)]
      (is (= "ambiguous-name" (name (:reason r))))
      (is (str/includes? (:error r) "alpha (line 1), alpha (line 3)"))
      (is (empty? @(:writes ws))))))

;; =============================================================================
;; The reindex answer: a dead reindex never reads as success
;; =============================================================================

(def ^:private leg-indexed
  "The shape `polyglot-leg!` answered for a one-file reindex, 2026-09-24."
  {:strategy :cold :baseline #{} :stale 0 :deleted 0 :scope "polyprobe" :indexed? true
   :only-files 1
   :report {:status :ok :files 1 :entries 2 :warnings []
            :provider-status [{:provider :zig :status :ok :forms 2 :reason nil}
                              {:provider :cbm :status :absent :forms 0 :reason nil}]}})

(deftest a-leg-that-indexed-reports-what-it-indexed
  (let [a (fops/reindex-answer leg-indexed)]
    (is (true? (:reindexed? a)))
    (is (= :ok (get-in a [:polyglot :status])))
    (is (= 1 (get-in a [:polyglot :files])))
    (is (= [:zig :cbm] (map :provider (get-in a [:polyglot :provider-status])))
        "the answer names which provider indexed the file")
    (is (nil? (:reindex-error a)))))

(deftest a-reindex-that-did-not-happen-never-reads-as-success
  (doseq [[leg why] [[(assoc leg-indexed :indexed? false) "the leg did not index"]
                     [(assoc-in leg-indexed [:report :status] :error) "the report failed"]
                     [nil "the leg answered nothing"]
                     [{} "the leg answered an empty map"]]]
    (let [a (fops/reindex-answer leg)]
      (is (false? (:reindexed? a)) why)
      (is (string? (:reindex-error a)) (str why " says why")))))

(deftest the-file-workspace-projects-the-leg-it-was-given
  (let [ws (fops/->FileWorkspace (fn [_scope] leg-indexed))
        dead (fops/->FileWorkspace (fn [_scope] {:indexed? false}))
        boom (fops/->FileWorkspace (fn [_scope] (throw (ex-info "engine down" {}))))]
    (is (true? (:reindexed? (ports/reindex! ws "s"))))
    (is (false? (:reindexed? (ports/reindex! dead "s"))))
    (is (= "engine down" (:reindex-error (ports/reindex! boom "s"))))))
