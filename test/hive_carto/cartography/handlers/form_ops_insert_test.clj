(ns hive-carto.cartography.handlers.form-ops-insert-test
  "Regression: insert-form must dispatch :file/write so carto-propagate
   re-indexes the affected file in-process.

   Bug (pre-fix):
     1. carto insert-form :after X — succeeds, shifts every line below.
     2. carto write-form on a form below the insertion point then fails
        with 'Could not resolve qn ... run codebase-map scan first?' —
        the KG still reflects pre-insert state and the newly inserted
        form is unindexed.

   Fix:
     handle-insert-form now computes new content via the pure
     structural/insert-form, then dispatches :file/write (same pattern
     as handle-write-form's KG path) so carto-resolve + carto-propagate
     invalidate snippet cache and emit :carto/snippet-stale /
     :carto/re-scan events. Fallback path spits directly when the
     hive-mcp event core is unavailable."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-carto.cartography.form-qn :as form-qn]
            [hive-shape.parse.forms :as forms]
            [hive-dsl.result :as r]
            [hive-test.trifecta :refer [deftrifecta]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.handlers.foreign-ops :as foreign-ops]
            [hive-carto.cartography.lang.stub-tier :as stub]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(def ^:private src-two-defns
  (str "(ns my.app.core)\n\n"
       "(defn alpha [x] (inc x))\n\n"
       "(defn beta  [y] (dec y))\n"))

(defn- temp-clj-file
  "Create a temp .clj file seeded with `content`. Auto-deleted on JVM exit."
  [content]
  (let [f (doto (java.io.File/createTempFile "form-ops-insert-" ".clj") .deleteOnExit)]
    (spit f content)
    (.getAbsolutePath f)))

(defn- temp-source-file
  "Create a temp source file ending in `suffix` (\".cljc\", \".clj\", ...),
   seeded with `content`. Auto-deleted on JVM exit."
  [suffix content]
  (let [f (doto (java.io.File/createTempFile "form-ops-insert-" suffix) .deleteOnExit)]
    (spit f content)
    (.getAbsolutePath f)))

(def ^:private nested-sources
  "Sources whose anchor resolves to a NESTED form (review round 3, item 1)."
  {:reader-conditional "(ns rc.core)\n\n#?(:clj (defn bar [] 1))\n\n(defn baz [] 2)\n"
   :wrapper-close-line "(ns rc.core)\n\n#?(:clj\n   (defn bar [] 1)\n)\n\n(defn baz [] 2)\n"
   :protocol-member    "(ns p.core)\n\n(defprotocol Shape\n  (area [this])\n  (perimeter [this]))\n\n(defn other [] 1)\n"
   :comment-block      "(ns m.core)\n\n(comment\n  (defn inner [] 1)\n  )\n\n(defn outer [] 2)\n"})

(defn- result-text
  "Extract the :text payload from a handler result (MCP text-result shape)."
  [result]
  (or (:text result) (pr-str result)))

;; =============================================================================
;; Regression Tests
;; =============================================================================

(deftest insert-form-dispatches-file-write-event
  (testing "handle-insert-form dispatches :file/write so carto-propagate re-indexes"
    (let [path          (temp-clj-file src-two-defns)
          dispatched    (atom [])
          fake-dispatch (fn [event]
                          (swap! dispatched conj event)
                          {:effects {}})
          fake-resolve  (fn [sym]
                          (when (= sym 'hive.events/dispatch-sync)
                            fake-dispatch))]
      (with-redefs [common/try-resolve fake-resolve]
        (let [result (form-ops/handle-insert-form
                      {:file     path
                       :new-body "(defn gamma [z] z)"
                       :after    "alpha"
                       :scope    "test-scope"})]
          (is (str/includes? (result-text result) "insert-form")
              "result is the insert-form text-result shape")
          ;; Filter by event id rather than assuming this is the only
          ;; dispatch. tx-plan/emit! goes through the same dispatcher, so a
          ;; bare count asserts "nothing else in the handler dispatches",
          ;; which is not what this test is about.
          (let [writes (filterv #(= :file/write (first %)) @dispatched)]
            (is (= 1 (count writes))
                "exactly one :file/write event dispatched")
            (let [[event params] (first writes)]
              (is (= :file/write event))
              (is (= path (:path params)))
              (is (str/includes? (:content params) "gamma")
                  "content carries the inserted form, lets carto-propagate diff")
              (is (= "test-scope" (:scope params))
                  "scope threads to carto-resolve for project-id")
              (is (= :carto-insert-form (:requester params))
                  "requester tag identifies origin for log filtering"))))))))

(deftest insert-form-falls-back-to-spit-when-event-core-absent
  (testing "handle-insert-form spits directly when no dispatcher resolves"
    (let [path         (temp-clj-file src-two-defns)
          fake-resolve (fn [_sym] nil)]
      (with-redefs [common/try-resolve fake-resolve]
        (form-ops/handle-insert-form
         {:file     path
          :new-body "(defn gamma [z] z)"
          :after    "alpha"}))
      (let [disk (slurp path)]
        (is (str/includes? disk "gamma")
            "form was written to disk via fallback spit")
        (is (str/includes? disk "alpha")
            "original forms preserved")))))

(deftest insert-form-preview-skips-dispatch-and-disk
  (testing "preview? true skips both :file/write dispatch and disk write"
    (let [path          (temp-clj-file src-two-defns)
          before        (slurp path)
          dispatched    (atom [])
          fake-dispatch (fn [event]
                          (swap! dispatched conj event)
                          {:effects {}})
          fake-resolve  (fn [sym]
                          (when (= sym 'hive.events/dispatch-sync)
                            fake-dispatch))]
      (with-redefs [common/try-resolve fake-resolve]
        (form-ops/handle-insert-form
         {:file     path
          :new-body "(defn gamma [z] z)"
          :after    "alpha"
          :preview? true}))
      (is (= before (slurp path))
          "preview must not mutate the file on disk")
      (is (zero? (count (filterv #(= :file/write (first %)) @dispatched)))
          "preview must not dispatch :file/write, no KG invalidation"))))

(deftest insert-form-rejects-blank-inputs
  (testing "blank file/new-body short-circuit with error-result"
    (is (str/includes? (result-text (form-ops/handle-insert-form
                                     {:new-body "(defn x [])"}))
                       "file"))
    (is (str/includes? (result-text (form-ops/handle-insert-form
                                     {:file "/tmp/x.clj"}))
                       "new-body"))))

(deftest anchor-and-dispatch-base-witness
  (let [f (doto (java.io.File/createTempFile "anchor-witness-" ".cljs") .deleteOnExit)
        source "(ns sample.scene)\n(defn alpha [] 1)\n(defn beta [] 2)\n"]
    (spit f source)
    (let [out (form-ops/handle-insert-form
               {:file (.getAbsolutePath f) :qn "sample.scene/alpha"
                :position "before" :new-body "(defn inserted [] 0)"
                :preview? true})
          planned (common/result-payload out)]
      (is (= 2 (:insert-line planned)) (pr-str planned)))
    (is (hive-dsl.result/ok?
         (common/coerce-qn "sample.scene/draw::[scene-id :centres]"))
        "dispatch EDN vector with internal whitespace and symbol is a valid qn")))

(deftest anchor-resolution-diagnostic
  (let [source "(ns fx.core)\n(defmulti render identity)\n(defmethod render :ffmpeg [s] s)\n"
        entries (forms/addressable-forms source)
        result (form-qn/resolve-in-forms entries (form-qn/top-level-spans source)
                                         "fx.core/render::ffmpeg")]
    (is (= :defmethod (get-in result [:ok :type])) (pr-str result entries))
    (is (= 3 (get-in result [:ok :line])) (pr-str result))))

(deftest unresolved-anchor-and-invalid-form-text-are-refused
  (let [path (temp-clj-file src-two-defns)
        missing (common/result-payload
                 (form-ops/handle-insert-form
                  {:file path :qn "my.app.core/unknown" :position "before"
                   :new-body "(defn gamma [] 3)"}))
        malformed (common/result-payload
                   (form-ops/handle-insert-form
                    {:file path :before "(defn beta [y] (dec y))"
                     :new-body "(defn gamma [] 3)"}))]
    (is (= :carto/anchor-not-found (keyword (:type missing))) (pr-str missing))
    (is (str/includes? (:error malformed) "before/after take a qualified name")
        (pr-str malformed))
    (is (= src-two-defns (slurp path)))))

(deftest shape-anchor-grammar-and-single-target-witness
  (let [source (str "(ns sample.scene)\n"
                    "(defn alpha [] 1)\n(defn beta [] 2)\n"
                    "(defmulti draw identity)\n(defmethod draw ::square [x] x)\n"
                    "(defmethod draw [::a] [x] x)\n"
                    "(defmethod draw {:k ::v} [x] x)\n"
                    "(defmethod draw \"a\" [x] x)\n"
                    "(defmethod draw :a [x] x)\n")
        file (temp-clj-file source)
        preview (fn [anchor]
                  (common/result-payload
                   (form-ops/handle-insert-form
                    {:file file :new-body "(def marker true)" :after anchor
                     :preview? true})))]
    (doseq [[anchor row] [["sample.scene/ns" 2]
                          ["defn:beta" 4]
                          ["defmulti:draw" 5]
                          ["draw::square" 6]
                          ["draw::::square" 6]
                          ["draw::[::a]" 7]
                          ["draw::{:k ::v}" 8]]]
      (is (= row (:insert-line (preview anchor))) anchor))
    (is (= :carto/anchor-ambiguous
           (keyword (:type (preview "sample.scene/draw"))))
        "bare multimethod family must refuse ambiguity")
    (is (= source (slurp file)))))

(deftest alias-defmethod-and-ambiguous-address-witness
  (let [source (str "(ns sample.scene)\n"
                    "(defmethod ig/init-key ::db [k v] v)\n"
                    "(defmethod ig/init-key :cache [k v] v)\n")
        file (temp-clj-file source)
        insert (fn [anchor]
                 (common/result-payload
                  (form-ops/handle-insert-form
                   {:file file :before anchor :preview? true
                    :new-body "(def added 1)"})))]
    (doseq [anchor ["sample.scene/init-key::db" "sample.scene/init-key::::db"
                    "ig/init-key::db"]]
      (is (= 2 (:insert-line (insert anchor))) anchor))
    (is (= :carto/anchor-ambiguous
           (keyword (:type (insert "sample.scene/init-key")))))
    (is (= source (slurp file)))))

(deftest insert-refuses-unresolved-directions-and-unreadable-files
  (let [path (temp-clj-file src-two-defns)
        call (fn [more] (common/result-payload
                         (form-ops/handle-insert-form
                          (merge {:file path :new-body "(def x 1)" :preview? true}
                                 more))))]
    (doseq [args [{:position "before"}
                  {:target-line 5 :position "before"}
                  {:after "alpha" :position "before"}
                  {:before "alpha" :after "beta"}
                  {:position 5 :qn "my.app.core/alpha"}
                  {:qn "my.app.core/unknown" :position "after"}]]
      (is (string? (:error (call args))) (pr-str args (call args))))
    (is (= src-two-defns (slurp path)))
    (is (str/includes?
         (:error (common/result-payload
                  (form-ops/handle-insert-form
                   {:file "/absent/nonexistent.clj" :after "alpha"
                    :new-body "(def x 1)" :preview? true})))
         "Cannot read source"))))

(deftest insert-refuses-target-line-with-an-anchor
  ;; Review minor: an anchor plus :target-line inserted at the anchor and
  ;; silently ignored :target-line. It is now a refusal naming both params.
  (let [path (temp-clj-file src-two-defns)]
    (doseq [anchor [{:after "my.app.core/alpha"}
                    {:before "my.app.core/beta"}
                    {:qn "my.app.core/alpha" :position "before"}]]
      (let [out (common/result-payload
                 (form-ops/handle-insert-form
                  (merge {:file path :new-body "(def x 1)" :target-line 3 :preview? true}
                         anchor)))]
        (is (= :carto/target-line-with-anchor (keyword (:type out))) (pr-str anchor out))
        (is (str/includes? (:error out) ":target-line") (pr-str out))
        (is (str/includes? (:error out) (str (key (first (select-keys anchor [:after :before :qn])))))
            (pr-str out))
        (is (nil? (:new-content out)))))
    (is (= src-two-defns (slurp path)))))

(deftrifecta insert-handler-preview-line
  hive-carto.cartography.handlers.form-ops/handle-insert-form
  {:golden-path "test/golden/cartography/insert-handler.edn"
   :cases {:namespace {:file (temp-clj-file src-two-defns) :after "my.app.core/ns"
                       :new-body "(def added true)" :preview? true}
           :before {:file (temp-clj-file src-two-defns) :qn "my.app.core/alpha"
                    :position "before" :new-body "(def added true)" :preview? true}
           :after {:file (temp-clj-file src-two-defns) :after "my.app.core/alpha"
                   :new-body "(def added true)" :preview? true}
           :missing {:file (temp-clj-file src-two-defns) :qn "my.app.core/missing"
                     :position "before" :new-body "(def added true)" :preview? true}
           :unparseable {:file (temp-clj-file "(ns my.app.core)\n(defn alpha [x] (inc x)\n")
                         :after "my.app.core/alpha"
                         :new-body "(def added true)" :preview? true}
           :nested-reader-conditional {:file (temp-source-file ".cljc" (:reader-conditional nested-sources))
                                       :qn "rc.core/bar" :position "before"
                                       :new-body "(def added true)" :preview? true}
           :nested-wrapper-close-line {:file (temp-source-file ".cljc" (:wrapper-close-line nested-sources))
                                       :qn "rc.core/bar" :position "after"
                                       :new-body "(def added true)" :preview? true}
           :nested-protocol-member {:file (temp-clj-file (:protocol-member nested-sources))
                                    :qn "p.core/area" :position "after"
                                    :new-body "(def added true)" :preview? true}
           :nested-comment {:file (temp-clj-file (:comment-block nested-sources))
                            :qn "m.core/inner"
                            :new-body "(def added true)" :preview? true}
           :top-level-control {:file (temp-clj-file (:comment-block nested-sources))
                               :qn "m.core/outer" :position "after"
                               :new-body "(def added true)" :preview? true}}
   :xf #(let [payload (common/result-payload %)]
          (or (:insert-line payload) (keyword (:type payload))))
   :gen (gen/let [n (gen/elements ["alpha" "beta" "missing"])
                  pos (gen/elements ["before" "after"])]
          {:file (temp-clj-file src-two-defns)
           :qn (str "my.app.core/" n)
           :position pos :new-body "(def added true)" :preview? true})
   :pred #(let [p (common/result-payload %)]
            (or (integer? (:insert-line p)) (string? (:error p))))
   :num-tests 30
   :mutations [["always-eof" (fn [_] (common/text-result {:insert-line 99}))]
               ["always-refuse" (fn [_] (common/error-result "missing"))]]})

(deftest anchored-insert-preserves-raw-trailing-line-and-duplicate-choice
  (let [source "(ns f)\n(defmethod act \"a\" [x] x)\n(defmethod act :a [x] x)\n"
        file (temp-clj-file source)
        inserted (common/result-payload
                  (form-ops/handle-insert-form
                   {:file file :after "f/act:::a" :new-body "(def added 1)"
                    :preview? true}))]
    (is (= :carto/anchor-ambiguous (keyword (:type inserted)))
        "hive-shape canonically merges string and keyword dispatch; refuse rather than choose")
    (is (= source (slurp file)))))

(deftest insert-preview-does-not-remove-existing-newline
  (let [source "(ns f)\n(defn alpha [] 1)\n(defn beta [] 2)\n"
        file (temp-clj-file source)
        result (common/result-payload
                (form-ops/handle-insert-form
                 {:file file :after "f/alpha" :new-body "(def added 1)"
                  :preview? true}))]
    (is (= "(ns f)\n(defn alpha [] 1)\n\n(def added 1)\n(defn beta [] 2)\n"
           (:new-content result)))
    (is (= source (slurp file)))))

(deftest anchored-insert-keeps-crlf-and-trailing-newlines
  ;; Review round 3, item 4: the anchored splice split the source with
  ;; str/split-lines, which eats every \r and every trailing blank line.
  (testing "a CRLF file keeps each \\r it had; the new block's separators are \\r\\n too"
    (let [source "(ns f)\r\n(defn alpha [] 1)\r\n(defn beta [] 2)\r\n"
          file   (temp-clj-file source)
          out    (common/result-payload
                  (form-ops/handle-insert-form
                   {:file file :after "f/alpha" :new-body "(def added 1)"
                    :preview? true}))]
      (is (= "(ns f)\r\n(defn alpha [] 1)\r\n\r\n(def added 1)\r\n(defn beta [] 2)\r\n"
             (:new-content out))
          (pr-str out))
      (is (= 5 (count (filter #(= \return %) (:new-content out)))))
      (is (= source (slurp file)) "a preview writes nothing")))
  (testing "a file ending in blank lines keeps every one of them, both directions"
    (let [source "(ns f)\n(defn alpha [] 1)\n(defn beta [] 2)\n\n\n"
          file   (temp-clj-file source)
          insert (fn [params]
                   (:new-content
                    (common/result-payload
                     (form-ops/handle-insert-form
                      (merge {:file file :new-body "(def added 1)" :preview? true}
                             params)))))]
      (is (= "(ns f)\n(defn alpha [] 1)\n(defn beta [] 2)\n\n(def added 1)\n\n\n"
             (insert {:after "f/beta"})))
      (is (= "(ns f)\n(def added 1)\n\n(defn alpha [] 1)\n(defn beta [] 2)\n\n\n"
             (insert {:before "f/alpha"}))))))

(deftest anchored-insert-into-crlf-file-has-no-mixed-endings
  ;; Review minor: the block was joined with \n into a CRLF file, leaving
  ;; bare-LF lines beside CRLF ones. Every \n must now follow a \r.
  (let [source "(ns f)\r\n(defn alpha [] 1)\r\n(defn beta [] 2)"
        file   (temp-clj-file source)
        bare-lf? (fn [s] (boolean (re-find #"(?<!\r)\n" s)))
        insert (fn [params]
                 (:new-content
                  (common/result-payload
                   (form-ops/handle-insert-form
                    (merge {:file file :new-body "(defn added\n  []\n  1)" :preview? true}
                           params)))))]
    (doseq [params [{:after "f/alpha"} {:before "f/alpha"} {:after "f/beta"}]]
      (let [out (insert params)]
        (is (string? out) (pr-str params))
        (is (not (bare-lf? out)) (pr-str params out))
        (is (str/includes? out "(defn added\r\n  []\r\n  1)") (pr-str params out))))
    (is (= "(ns f)\r\n(defn alpha [] 1)\r\n\r\n(defn added\r\n  []\r\n  1)\r\n(defn beta [] 2)"
           (insert {:after "f/alpha"})))
    (is (= source (slurp file)) "a preview writes nothing")))

(deftest unparseable-source-is-refused-before-the-anchor-is-resolved
  ;; Review round 3, item 6: the anchor was resolved first, so a file that
  ;; does not parse answered "anchor not found" for an anchor it does define.
  (let [source "(ns f)\n(defn alpha [] 1)\n(defn beta [] 2\n"
        file   (temp-clj-file source)
        out    (common/result-payload
                (form-ops/handle-insert-form
                 {:file file :after "f/alpha" :new-body "(def added 1)"
                  :preview? true}))]
    (is (str/starts-with? (str (:error out)) "Source does not parse; refusing to insert")
        (pr-str out))
    (is (= :carto/source-unparseable (keyword (:type out))) (pr-str out))
    (is (= source (slurp file)))))

(deftest nested-anchors-are-refused-not-spliced-around
  ;; Review round 3, item 1 (decision D1): an anchor that resolves to a form
  ;; nested in a wrapper or a protocol used to be spliced at the nested
  ;; form's lines, landing the new form INSIDE the wrapper (inside a
  ;; #?(:clj ...) the reader then drops it). Every spelling is refused with
  ;; the enclosing top-level form and a re-address that lands outside it.
  (let [insert (fn [suffix source params]
                 (let [file (temp-source-file suffix source)]
                   [file (common/result-payload
                          (form-ops/handle-insert-form
                           (merge {:file file :new-body "(defn added [] 0)" :preview? true}
                                  params)))]))]
    (doseq [[label suffix source params enclosing]
            [[:before-in-reader-conditional ".cljc" (:reader-conditional nested-sources)
              {:qn "rc.core/bar" :position "before"} {:line 3 :end-line 3 :anchor nil}]
             [:after-close-paren-line ".cljc" (:wrapper-close-line nested-sources)
              {:qn "rc.core/bar" :position "after"} {:line 3 :end-line 5 :anchor nil}]
             [:protocol-member ".clj" (:protocol-member nested-sources)
              {:qn "p.core/area" :position "after"} {:line 3 :end-line 5 :anchor "p.core/Shape"}]
             [:inside-comment ".clj" (:comment-block nested-sources)
              {:qn "m.core/inner"} {:line 3 :end-line 5 :anchor nil}]
             [:after-spelling ".cljc" (:reader-conditional nested-sources)
              {:after "rc.core/bar"} {:line 3 :end-line 3 :anchor nil}]]]
      (let [[file out] (insert suffix source params)]
        (is (= :carto/anchor-not-top-level (keyword (:type out))) (str label " " (pr-str out)))
        (is (= enclosing (:enclosing out)) (str label " names the enclosing top-level form"))
        (is (seq (:suggestions out)) (str label " says how to re-address it"))
        (is (nil? (:new-content out)) (str label " plans no content"))
        (is (= source (slurp file)) (str label " writes nothing"))))
    (testing "the suggested re-address lands OUTSIDE the wrapper"
      (let [[_ refused] (insert ".cljc" (:reader-conditional nested-sources)
                                {:qn "rc.core/bar" :position "before"})
            [_ landed]  (insert ".cljc" (:reader-conditional nested-sources)
                                (first (:suggestions refused)))]
        (is (= [{:after "rc.core/ns"} {:before "rc.core/baz"}] (:suggestions refused)))
        (is (= "(ns rc.core)\n\n(defn added [] 0)\n\n#?(:clj (defn bar [] 1))\n\n(defn baz [] 2)\n"
               (:new-content landed))
            (pr-str landed))))
    (testing "a top-level control in the same file still lands"
      (let [[_ out] (insert ".clj" (:comment-block nested-sources)
                            {:qn "m.core/outer" :position "after"})]
        (is (= 8 (:insert-line out)) (pr-str out))))))

(deftest ambiguity-candidates-carry-their-own-discriminator
  ;; Review round 3, item 3 (decision D3): the family `ns/draw` listed
  ;; ["defmulti:draw" "defmethod:draw" x4], and following "defmethod:draw"
  ;; was ambiguous again. Each candidate is now the form's own qualified
  ;; spelling with its line, and following it lands next to that form.
  (let [source (str "(ns sample.scene)\n"
                    "(defmulti draw identity)\n"
                    "(defmethod draw ::square [x] x)\n"
                    "(defmethod draw :circle [x] x)\n"
                    "(defmethod draw \"a\" [x] x)\n"
                    "(defmethod draw :a [x] x)\n")
        file   (temp-clj-file source)
        insert (fn [anchor]
                 (common/result-payload
                  (form-ops/handle-insert-form
                   {:file file :after anchor :new-body "(def added 1)" :preview? true})))
        out    (insert "sample.scene/draw")]
    (is (= :carto/anchor-ambiguous (keyword (:type out))) (pr-str out))
    (is (= [{:anchor "sample.scene/defmulti:draw" :line 2}
            {:anchor "sample.scene/draw::square" :line 3}
            {:anchor "sample.scene/draw::circle" :line 4}]
           (:candidates out))
        (pr-str out))
    (is (= [{:anchor "sample.scene/draw::a" :lines [5 6]}] (:duplicates out))
        "string and keyword dispatch read as one: no spelling can tell them apart")
    (is (str/includes? (:error out) "No unique spelling exists for the forms at lines 5, 6"))
    (doseq [{:keys [anchor line]} (:candidates out)]
      (is (= (inc line) (:insert-line (insert anchor)))
          (str anchor " lands right after line " line)))
    (is (= source (slurp file)))))

(deftest foreign-insert-obeys-direction-and-refuses-conflicts
  ;; D2: the public handler must promote direction BEFORE foreign delegation.
  (let [source "decl alpha end\n\ndecl beta end\n"
        path "/x/direction.toy"
        invoke (fn [params]
                 (let [ws (stub/workspace {path source})]
                   (binding [foreign-ops/*workspace* ws
                             foreign-ops/*locate* (fn [_ _]
                                                    {:qn "toy/beta" :file path :line 3 :end-line 3
                                                     :tier (stub/toy-tier) :scope "toy-scope"})]
                     [(common/result-payload
                       (form-ops/handle-insert-form
                        (merge {:file path :new-body "decl added end" :preview? true} params)))
                      @(:writes ws)])))]
    (doseq [params [{:qn "toy/beta" :position "before"}
                    {:anchor "toy/beta" :position "before"}
                    {:function "toy/beta" :position "before"}]]
      (let [[out writes] (invoke params)]
        (is (true? (:ok out)) (pr-str params out))
        (is (< (str/index-of (:new-content out) "decl added end")
               (str/index-of (:new-content out) "decl beta end")) (pr-str params out))
        (is (empty? writes) "preview never writes")))
    (let [[out _] (invoke {:qn "toy/beta" :position "after"})]
      (is (< (str/index-of (:new-content out) "decl beta end")
             (str/index-of (:new-content out) "decl added end"))))
    (doseq [[params expected] [[{:after "toy/beta" :position "before"} :carto/contradictory-direction]
                               [{:after "toy/beta" :qn "toy/alpha"} :carto/conflicting-anchors]
                               [{:before "toy/beta" :after "toy/beta"} :carto/contradictory-direction]
                               [{:qn "toy/beta" :position "replace"} :carto/invalid-position]
                               [{:position "before"} :carto/anchor-required]]]
      (let [[out writes] (invoke params)]
        (is (= expected (keyword (:type out))) (pr-str params out))
        (is (empty? writes) (pr-str params))))))
