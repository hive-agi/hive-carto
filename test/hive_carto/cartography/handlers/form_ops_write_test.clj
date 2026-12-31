(ns hive-carto.cartography.handlers.form-ops-write-test
  "Regression: handle-write-form must fall back to single-file mode when
   the qn cannot be resolved via KG OR ns→file fallback AND the caller
   provided an explicit :file param.

   Bug (pre-fix):
     write-form {:qn \"foo/bar\" :new-body \"...\" :file \"/tmp/x.clj\"}
     would error with 'Could not resolve qn ... run codebase-map scan first?'
     when foo/bar was not in the carto index, even though :file pointed
     at a file that contained the form.

   Fix:
     The KG :else branch now chains three resolvers:
       resolved (KG) → ns-fallback → file-param single-file → error.
     When the first two miss, the explicit :file param parses the target
     file directly via rewrite-clj (no KG, no event dispatch)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-carto.artisan.carto.apply.interceptors :as carto-interceptors]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-carto.cartography.handlers.resolve-support :as resolve-support]
            [hive-shape.parse.anchor :as anchor]
            [hive-shape.edit :as edit]
            [hive-shape.parse.forms :as forms]
            [hive-carto.cartography.structural-grep :as sg]
            [hive-shape.fs.ops :as file-ops]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-dsl.result :as r]
            [hive-shape.core]
            [hive-carto.cartography.handlers.common :as handler-common]
            [hive-shape.parse.address :as address]))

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
  (let [f (doto (java.io.File/createTempFile "form-ops-write-" ".clj") .deleteOnExit)]
    (spit f content)
    (.getAbsolutePath f)))

(defn- result-text
  [result]
  (or (:text result) (pr-str result)))

;; =============================================================================
;; Regression Tests
;; =============================================================================

(deftest write-form-falls-back-to-single-file-when-kg-empty-and-file-provided
  (testing "handle-write-form routes to single-file mode when KG misses + :file is passed"
    (let [path (temp-clj-file src-two-defns)]
      (with-redefs [carto-interceptors/resolve-form-location* (constantly {:resolved/miss :resolved/qn-not-indexed
                                                                            :resolved/data {:hint "stub miss"}})
                    file-ops/fallback-resolve                  (constantly nil)]
        (let [result (form-ops/handle-write-form
                      {:qn       "my.app.core/beta"
                       :new-body "(defn beta [y] (* y 2))"
                       :file     path})
              text   (result-text result)]
          (is (str/includes? text "write-form")
              "result carries the write-form command tag")
          (is (str/includes? text "\"mode\":\"single-file\"")
              "result names the explicit-file resolution mode")
          (is (not (str/includes? text "Could not resolve qn"))
              "single-file fallback fires — no KG-miss error")
          (is (str/includes? (slurp path) "(* y 2)")
              "new-body was spliced into the file on disk")
          (is (str/includes? (slurp path) "alpha")
              "untouched forms preserved"))))))

(deftest write-form-errors-when-kg-empty-and-no-file-param
  (testing "handle-write-form still errors when both KG and :file are absent"
    (with-redefs [carto-interceptors/resolve-form-location* (constantly {:resolved/miss :resolved/qn-not-indexed
                                                                          :resolved/data {:hint "qn not in :carto KG"}})
                  file-ops/fallback-resolve                  (constantly nil)]
      (let [result (form-ops/handle-write-form
                    {:qn       "my.app.core/beta"
                     :new-body "(defn beta [y] (* y 2))"})]
        (is (str/includes? (result-text result) "Could not resolve qn")
            "no :file → terminal error is preserved")
        (is (str/includes? (result-text result) "qn-not-indexed")
            "terminal error surfaces typed miss tag")
        (is (str/includes? (result-text result) "qn not in :carto KG")
            "terminal error surfaces diagnostic hint")))))

(deftest write-form-nameless-positional-mode
  (testing "no qn + :file + :target-line replaces the whole top-level form at that line"
    (let [path (temp-clj-file (str "(ns t.core)\n"
                                   "(defn named [] :ok)\n"
                                   "(st/deftrifecta-from-schema foo t.core/named {:in :string})\n"))
          res  (form-ops/handle-write-form
                {:file path :target-line 3
                 :new-body "(st/deftrifecta-from-schema foo t.core/named {:in :string :num-tests 50})"})
          txt  (result-text res)]
      (is (str/includes? txt "\"ok\":true"))
      (is (str/includes? txt "positional"))
      (is (str/includes? (slurp path) ":num-tests 50"))
      (is (str/includes? (slurp path) "(defn named [] :ok)"))))
  (testing "preview? renders old/new without writing"
    (let [path (temp-clj-file "(ns t.core)\n(bare-effect! 1)\n")
          res  (form-ops/handle-write-form
                {:file path :target-line 2 :new-body "(bare-effect! 2)" :preview? true})
          txt  (result-text res)]
      (is (str/includes? txt "(bare-effect! 1)"))
      (is (str/includes? txt "(bare-effect! 2)"))
      (is (str/includes? (slurp path) "(bare-effect! 1)"))))
  (testing "no qn + target-line without file still errors with the hint"
    (let [txt (result-text (form-ops/handle-write-form {:target-line 3 :new-body "(x)"}))]
      (is (str/includes? txt "nameless top-level form")))))

(deftest write-form-target-line-without-target-col-is-self-explaining
  (testing "qn + target-line but no target-col explains whole-form vs inline patch
            instead of the cryptic 'requires BOTH' error"
    (let [txt (result-text
               (form-ops/handle-write-form
                {:qn "my.app.core/alpha" :new-body "(defn alpha [x] x)" :target-line 3}))]
      (is (str/includes? txt "WHOLE-FORM replace"))
      (is (str/includes? txt "target-line' alone"))
      (is (str/includes? txt "target-col"))))
  (testing "target-col alone is named specifically"
    (let [txt (result-text
               (form-ops/handle-write-form
                {:qn "my.app.core/alpha" :new-body "(x)" :target-col 5}))]
      (is (str/includes? txt "target-col' alone")))))

(deftest inline-patch-new-body-arity-is-validated-at-handler-boundary
  (doseq [[new-body expected-count] [[";; comment only" 0]
                                     ["(inc x)\n(dec x)" 2]]]
    (let [resolved? (atom false)
          txt (with-redefs [carto-interceptors/resolve-form-location*
                            (fn [& _]
                              (reset! resolved? true)
                              (throw (ex-info "resolution must not run" {})))]
                (result-text
                 (form-ops/handle-write-form
                  {:qn "my.app.core/alpha"
                   :new-body new-body
                   :target-line 3
                   :target-col 5})))]
      (is (str/includes? txt "exactly one Clojure form"))
      (is (str/includes? txt (str "got " expected-count)))
      (is (false? @resolved?) "argument validation must run before resolution"))))

(deftest write-form-kg-hit-refuses-mismatched-file
  (testing "KG resolves qn but :file disagrees → REFUSE (data-safety), never silently retarget the KG file"
    (let [dummy-path "/tmp/should-not-be-touched.clj"
          resolved   {:file "/some/real/file.clj" :line 10 :col 1
                      :form-text "(defn beta [y] (dec y))"
                      :entry-id  "id-1"}
          splice-err {:error "stub-splice-error"}]
      ;; Stub KG resolve to a hit whose :file differs from the caller's :file.
      ;; The guard must refuse BEFORE the splice/write path.
      (with-redefs [carto-interceptors/resolve-form-location* (constantly {:resolved/loc resolved})
                    hive-shape.core/splice-form-at (constantly splice-err)]
        (let [text (-> (result-text
                        (form-ops/handle-write-form
                         {:qn       "my.app.core/beta"
                          :new-body "(defn beta [y] (* y 2))"
                          :file     dummy-path}))
                       ;; result :text is JSON — un-escape \/ so path asserts match
                       (str/replace "\\/" "/"))]
          (is (str/includes? text "refused (data-safety)")
              "mismatched :file is refused, not silently written to the KG target")
          (is (str/includes? text dummy-path) "error names the caller's :file")
          (is (str/includes? text "/some/real/file.clj") "error names the KG-resolved file")
          (is (not (str/includes? text "stub-splice-error"))
              "refusal short-circuits BEFORE the splice/write path"))))))

(deftest write-form-kg-hit-proceeds-when-file-matches
  (testing "KG resolves qn and :file matches the resolved path → KG path proceeds normally"
    (let [resolved   {:file "/some/real/file.clj" :line 10 :col 1
                      :form-text "(defn beta [y] (dec y))"
                      :entry-id  "id-1"}
          splice-err {:error "stub-splice-error"}]
      (with-redefs [carto-interceptors/resolve-form-location* (constantly {:resolved/loc resolved})
                    hive-shape.core/splice-form-at (constantly splice-err)]
        (let [result (form-ops/handle-write-form
                      {:qn       "my.app.core/beta"
                       :new-body "(defn beta [y] (* y 2))"
                       :file     "/some/real/file.clj"})]
          (is (str/includes? (result-text result) "stub-splice-error")
              "matching :file → KG path executes (hits the stubbed splice), no refusal"))))))

(deftest write-form-reports-sig-change-and-impact-from-the-dispatch
  ;; [CARTO-SCALE-T4c]: the dispatch ctx comes back wrapped in a Result, and
  ;; reading :effects off the wrapper left :sig-change and :impact empty on
  ;; every indexed write.
  (let [path     (temp-clj-file src-two-defns)
        resolved {:file path :line 5 :col 1
                  :form-text "(defn beta  [y] (dec y))" :entry-id "id-1"}
        dispatch (fn [_event]
                   {:effects {:dispatch-n
                              [[:carto/edges-dirty {:changed-fns ["beta"]
                                                    :old-sigs {"beta" "[y]"}
                                                    :new-sigs {"beta" "[y z]"}}]
                               [:carto/impact-warning {:caller-count 3}]]}})]
    (with-redefs [carto-interceptors/resolve-form-location* (constantly {:resolved/loc resolved})
                  handler-common/try-resolve (fn [sym]
                                               (when (= sym 'hive.events/dispatch-sync) dispatch))]
      (let [txt (result-text (form-ops/handle-write-form
                              {:qn "my.app.core/beta" :new-body "(defn beta [y z] (+ y z))"
                               :file path}))]
        ;; Format-neutral: the text is JSON with a host and EDN without one.
        (is (re-find #"sig-change\W+old\W+\[y\]\W+new\W+\[y z\]" txt) txt)
        (is (re-find #"caller-count\W+3" txt) txt)
        (is (re-find #"warnings-queued\?\W+true" txt) txt)))))

;; =============================================================================
;; Ambiguous-form guard: defmulti/defmethod must not be silently clobbered
;; (incident 2026-06-14 — write-form qn=defmethod overwrote the defmulti,
;;  reported ok:true, corrupting source).
;; =============================================================================

(def ^:private src-multimethod
  (str "(ns my.app.disc)\n\n"
       "(defmulti calc (fn [t _a] t))\n\n"
       "(defmethod calc :regular [_ a] (* a 0.05))\n"
       "(defmethod calc :premium [_ a] (* a 0.15))\n"
       "(defmethod calc :vip     [_ a] (* a 0.25))\n"))

(deftest ambiguous-form-guard-detects-multimethod-family
  (testing "guard fires when a qn resolves to >1 same-named top-level form"
    (let [path (temp-clj-file src-multimethod)
          g    (file-ops/ambiguous-form-guard
                {:file path :qn "my.app.disc/calc" :op "write-form"})]
      (is (= :ambiguous-form (:reason g)) "guard returns :ambiguous-form")
      (is (= 4 (count (:candidates g))) "lists defmulti + all 3 defmethods")
      (is (= #{:defmulti :defmethod} (set (map :type (:candidates g))))
          "candidates carry their form types")))
  (testing "guard passes (nil) for a unique single form"
    (let [path (temp-clj-file src-two-defns)]
      (is (nil? (file-ops/ambiguous-form-guard
                 {:file path :qn "my.app.core/alpha" :op "write-form"}))))))

(deftest write-form-file-refuses-ambiguous-without-corrupting
  (testing "write-form-file refuses a name-keyed whole-form write to a defmethod family"
    (let [path   (temp-clj-file src-multimethod)
          before (slurp path)
          result (file-ops/write-form-file
                  {:file path :qn "my.app.disc/calc"
                   :new-body "(defmethod calc :premium [_ a] (* a 0.99))"})]
      (is (= :ambiguous-form (:reason result)) "write refused with typed reason")
      (is (= before (slurp path)) "file is byte-unchanged — NO corruption")
      (is (str/includes? (slurp path) "(defmulti calc") "defmulti intact"))))

(deftest delete-form-file-refuses-ambiguous
  (testing "delete-form-file refuses a name-keyed delete on a defmethod family"
    (let [path   (temp-clj-file src-multimethod)
          before (slurp path)
          result (file-ops/delete-form-file {:file path :qn "my.app.disc/calc"})]
      (is (= :ambiguous-form (:reason result)) "delete refused with typed reason")
      (is (= before (slurp path)) "file is byte-unchanged"))))

(deftest handle-write-form-single-file-refuses-ambiguous
  (testing "handler (single-file mode) surfaces the ambiguity refusal to the caller"
    (let [path   (temp-clj-file src-multimethod)
          result (form-ops/handle-write-form
                  {:qn "my.app.disc/calc" :file path
                   :new-body "(defmethod calc :premium [_ a] (* a 0.99))"})
          text   (result-text result)]
      (is (str/includes? text "refused") "caller sees the refusal")
      (is (str/includes? text "Disambiguate with inline-patch")
          "message points to the inline-patch escape hatch"))))

(deftest write-form-file-allows-unique-form
  (testing "guard does not produce false positives — a unique defn still writes"
    (let [path   (temp-clj-file src-two-defns)
          result (file-ops/write-form-file
                  {:file path :qn "my.app.core/beta"
                   :new-body "(defn beta [y] (* y 2))"})]
      (is (:ok result) "unique form write proceeds")
      (is (str/includes? (slurp path) "(* y 2)") "edit persisted"))))

(deftest duplicate-splice-warnings-flags-shadowed-satellite
  (testing "a multi-form splice whose satellite already exists downfile warns"
    (let [warn    #'form-ops/duplicate-splice-warnings
          body    "(defn emit [x] x)\n(m/=> emit [:=> [:cat :any] :any])"
          content (str "(ns demo)\n\n"
                       "(defn emit [x] x)\n"
                       "(m/=> emit [:=> [:cat :any] :any])\n\n"
                       "(defn other [y] y)\n\n"
                       "(m/=> emit [:=> [:cat :any] :any])\n")
          ws      (warn {:new-content    content
                         :new-form-str   body
                         :replaced-lines [3 3]
                         :form-count     2})
          w       (first ws)]
      (is (= 1 (count ws)) "only the duplicated satellite warns, not the defn")
      (is (= :duplicate-spliced-form (:warning w)))
      (is (= "m/=> emit" (:signature w)))
      (is (= 1 (:spliced-count w)))
      (is (= 2 (:result-count w)))
      (is (= [4 8] (:lines w)))
      (is (= [8] (:shadowed-lines w)) "names the copy outside the replaced range")
      (is (str/includes? (:message w) "line 8")))))

(deftest duplicate-splice-warnings-stays-quiet-when-safe
  (let [warn  #'form-ops/duplicate-splice-warnings
        body  "(defn emit [x] x)\n(m/=> emit [:=> [:cat :any] :any])"
        clean (str "(ns demo)\n\n"
                   "(defn emit [x] x)\n"
                   "(m/=> emit [:=> [:cat :any] :any])\n\n"
                   "(defn other [y] y)\n")]
    (testing "no duplicate → no warning"
      (is (nil? (warn {:new-content clean :new-form-str body
                       :replaced-lines [3 3] :form-count 2}))))
    (testing "a single-form splice is never inspected"
      (is (nil? (warn {:new-content clean :new-form-str "(defn emit [x] x)"
                       :replaced-lines [3 3] :form-count 1}))))
    (testing "an inline sub-sexp splice carries no :form-count and is inert"
      (is (nil? (warn {:new-content clean :replaced-lines [3 3]}))))
    (testing "an apply-mode response without :new-content is inert"
      (is (nil? (warn {:new-form-str body :replaced-lines [3 3] :form-count 2}))))
    (testing "a defmethod family is keyed by dispatch, not conflated"
      (let [src (str "(ns demo)\n\n"
                     "(defmulti render :kind)\n\n"
                     "(defmethod render :a [_] 1)\n\n"
                     "(defmethod render :b [_] 2)\n")]
        (is (nil? (warn {:new-content    src
                         :new-form-str   "(defmulti render :kind)\n\n(defmethod render :a [_] 1)"
                         :replaced-lines [3 3]
                         :form-count     2})))))))

;; =============================================================================
;; Dispatch-value addressing (CARTO-DISPATCH-QN): `ns/name::dispatch` targets one
;; defmethod in a multimethod family — the escape hatch the guard points to.
;; =============================================================================

(defn- result-text* [r]
  (or (:text r) (some-> r :content first :text) (pr-str r)))

(deftest anchor-parses-dispatch-suffix
  (testing "parse-anchor strips ::dispatch, keeps base qn dispatch-free"
    (let [a (anchor/parse-anchor "my.app.disc/calc::premium")]
      (is (= "my.app.disc/calc" (anchor/anchor->qn a)) "qn projection is dispatch-free")
      (is (= "calc" (anchor/anchor->short-name a)))
      (is (= "premium" (anchor/anchor->dispatch a)) "dispatch discriminator captured")))
  (testing "namespaced-keyword dispatch (contains /) survives the split"
    (let [a (anchor/parse-anchor "my.app.disc/calc::cmd/create")]
      (is (= "my.app.disc/calc" (anchor/anchor->qn a)))
      (is (= "cmd/create" (anchor/anchor->dispatch a)))))
  (testing "plain qn has nil dispatch"
    (is (nil? (anchor/anchor->dispatch (anchor/parse-anchor "my.app.disc/calc"))))))

(deftest extract-form-by-name-resolves-defmethod-by-dispatch
  (testing "dispatch-qualified qn selects the matching defmethod, not the defmulti"
    (let [hit (forms/extract-form-by-name src-multimethod "my.app.disc/calc::premium")]
      (is (= :defmethod (:type hit)))
      (is (= ":premium" (:dispatch hit)))
      (is (str/includes? (:form-str hit) "(* a 0.15)") "the :premium body, not the defmulti")))
  (testing "plain qn still resolves the first same-named form (the defmulti)"
    (let [hit (forms/extract-form-by-name src-multimethod "my.app.disc/calc")]
      (is (= :defmulti (:type hit))))))

(deftest write-form-file-targets-defmethod-by-dispatch
  (testing "dispatch-qualified write replaces ONLY the addressed defmethod"
    (let [path   (temp-clj-file src-multimethod)
          result (file-ops/write-form-file
                  {:file path :qn "my.app.disc/calc::premium"
                   :new-body "(defmethod calc :premium [_ a] (* a 0.99))"})
          after  (slurp path)]
      (is (:ok result) "write proceeds — dispatch collapses the guard to one match")
      (is (str/includes? after "(* a 0.99)") ":premium body replaced")
      (is (str/includes? after "(defmulti calc") "defmulti intact")
      (is (str/includes? after "(* a 0.05)") ":regular intact")
      (is (str/includes? after "(* a 0.25)") ":vip intact")
      (is (= 3 (count (re-seq #"defmethod calc" after))) "still exactly 3 defmethods"))))

(deftest delete-form-file-targets-defmethod-by-dispatch
  (testing "dispatch-qualified delete removes ONLY the addressed defmethod"
    (let [path   (temp-clj-file src-multimethod)
          result (file-ops/delete-form-file {:file path :qn "my.app.disc/calc::vip"})
          after  (slurp path)]
      (is (:ok result))
      (is (not (str/includes? after ":vip")) ":vip defmethod removed")
      (is (str/includes? after "(defmulti calc") "defmulti intact")
      (is (= 2 (count (re-seq #"defmethod calc" after))) "two defmethods remain"))))

(deftest handle-read-form-resolves-defmethod-by-dispatch
  (testing "single-file read returns the dispatch-addressed defmethod body"
    (let [path (temp-clj-file src-multimethod)
          text (result-text* (form-ops/handle-read-form
                              {:qn "my.app.disc/calc::premium" :file path}))]
      (is (str/includes? text "0.15") "returns the :premium body")
      (is (str/includes? text "defmethod")))))

(deftest plain-qn-without-dispatch-still-refused
  (testing "ambiguity guard still fires when no dispatch discriminator is given"
    (let [path   (temp-clj-file src-multimethod)
          before (slurp path)
          result (file-ops/write-form-file
                  {:file path :qn "my.app.disc/calc"
                   :new-body "(defmethod calc :premium [_ a] (* a 0.99))"})]
      (is (= :ambiguous-form (:reason result)) "still refused without dispatch")
      (is (= before (slurp path)) "file byte-unchanged"))))

;; =============================================================================
;; defprotocol method addressing (CARTO-PROTO-METHODS): nested method signatures
;; become addressable for search/read; whole-form write/delete is REFUSED (would
;; clobber the enclosing defprotocol); edits go through inline-patch.
;; =============================================================================

(def ^:private src-protocol
  (str "(ns my.app.ports)\n\n"
       "(defprotocol PaymentProcessor\n"
       "  (process-payment [this amount currency])\n"
       "  (refund [this amount]))\n\n"
       "(defprotocol Validator\n"
       "  (validate [this input]))\n"))

(deftest protocol-method-forms-enumerates-nested-members
  (testing "each method signature is surfaced with its parent protocol"
    (let [ms (forms/protocol-method-forms src-protocol)]
      (is (= #{"process-payment" "refund" "validate"} (set (map :name ms))))
      (is (= "PaymentProcessor" (:parent (first (filter #(= "refund" (:name %)) ms)))))
      (is (every? #(= :defprotocol-method (:type %)) ms)))))

(deftest extract-resolves-protocol-method-by-bare-and-member-qn
  (testing "bare method name resolves the nested signature"
    (let [hit (forms/extract-form-by-name src-protocol "my.app.ports/validate")]
      (is (= :defprotocol-method (:type hit)))
      (is (str/includes? (:form-str hit) "(validate [this input])"))))
  (testing "Protocol::method form resolves the right method"
    (let [hit (forms/extract-form-by-name src-protocol "my.app.ports/PaymentProcessor::refund")]
      (is (= "refund" (:name hit)))
      (is (= "PaymentProcessor" (:parent hit))))))

(deftest handle-read-form-resolves-protocol-method
  (testing "single-file read returns the method signature"
    (let [path (temp-clj-file src-protocol)
          text (result-text* (form-ops/handle-read-form
                              {:qn "my.app.ports/process-payment" :file path}))]
      (is (str/includes? text "process-payment"))
      (is (str/includes? text "\"mode\":\"single-file\""))
      (is (str/includes? text "defprotocol-method")))))

(deftest whole-form-write-on-protocol-method-refused
  (testing "a name-keyed whole-form write to a nested method is refused, not corrupting"
    (let [path   (temp-clj-file src-protocol)
          before (slurp path)
          result (file-ops/write-form-file
                  {:file path :qn "my.app.ports/refund"
                   :new-body "(refund [this amount reason])"})]
      (is (= :nested-member (:reason result)) "refused with typed reason")
      (is (= before (slurp path)) "enclosing defprotocol byte-unchanged"))))

(deftest whole-form-delete-on-protocol-method-refused
  (testing "a name-keyed whole-form delete of a nested method is refused"
    (let [path   (temp-clj-file src-protocol)
          before (slurp path)
          result (file-ops/delete-form-file {:file path :qn "my.app.ports/validate"})]
      (is (= :nested-member (:reason result)))
      (is (= before (slurp path)) "file byte-unchanged"))))

(deftest inline-patch-edits-protocol-method-surgically
  (testing "inline-patch changes only the targeted method's arg vector"
    (let [path (temp-clj-file src-protocol)
          ;; refund's arg vector [this amount] sits on its line; patch it.
          res  (form-ops/handle-write-form
                {:qn "my.app.ports/refund" :file path
                 :target-line 5 :target-col 11
                 :new-body "[this amount reason]"})
          after (slurp path)]
      (is (str/includes? (result-text* res) "\"ok\":true"))
      (is (str/includes? after "(refund [this amount reason])") "method updated")
      (is (str/includes? after "(process-payment [this amount currency])") "sibling intact")
      (is (str/includes? after "(defprotocol Validator") "other protocol intact"))))

(deftest structural-grep-surfaces-protocol-methods
  (testing "members surface as :defprotocol-method hits; form-type filters them"
    (let [src     src-protocol
          members (filter #(= :defprotocol-method (:form-type %))
                          (sg/search-source src {}))
          only    (sg/search-source src {:form-type :defprotocol-method})
          protos  (sg/search-source src {:form-type :defprotocol})]
      (is (= 3 (count members)) "all three methods surfaced in an unfiltered search")
      (is (= 3 (count only)) ":defprotocol-method returns only members")
      (is (every? #(= :defprotocol (:form-type %)) protos) ":defprotocol excludes members"))))

;; =============================================================================
;; Coordinate-based delete: target-line picks ONE of N same-named top-level
;; forms (non-dispatch duplicate — accidental redef, plain same-named defn),
;; the symmetric escape hatch to write-form's inline-patch. Skips the
;; name-keyed ambiguity guard; a target-line covering no same-named form is a
;; typed :target-line-miss. (Task: carto coordinate delete support.)
;; =============================================================================

(def ^:private src-dup-defn
  (str "(ns my.app.redef)\n\n"        ; 1
       "(defn foo [x] (* x 1))\n\n"   ; 3
       "(defn bar [] :b)\n\n"         ; 5
       "(defn foo [y] (+ y 2))\n"))   ; 7

(deftest edit-delete-form-coordinate-targets-specific-duplicate
  (testing "structural.edit/delete-form :target-line removes the form at that line, not first-by-name"
    (let [res (edit/delete-form {:source src-dup-defn :name "foo" :target-line 7})]
      (is (= [7 7] (:deleted-lines res)) "coordinate resolves the 2nd foo")
      (is (str/includes? (:deleted-source res) "(+ y 2)"))
      (is (str/includes? (:new-content res) "(* x 1)") "1st foo preserved")
      (is (not (str/includes? (:new-content res) "(+ y 2)")) "2nd foo removed"))))

(deftest delete-form-file-coordinate-disambiguates-duplicate
  (testing "delete-form-file target-line picks one same-named form, bypassing the guard"
    (let [path  (temp-clj-file src-dup-defn)
          res   (file-ops/delete-form-file {:file path :qn "foo" :target-line 7})
          after (slurp path)]
      (is (:ok res) "coordinate delete proceeds despite duplicate name")
      (is (str/includes? after "(* x 1)") "first foo kept")
      (is (not (str/includes? after "(+ y 2)")) "second foo deleted")
      (is (= 1 (count (re-seq #"defn foo" after))) "exactly one foo remains")))
  (testing "target-line at the OTHER duplicate removes it instead"
    (let [path  (temp-clj-file src-dup-defn)
          _     (file-ops/delete-form-file {:file path :qn "foo" :target-line 3})
          after (slurp path)]
      (is (str/includes? after "(+ y 2)") "second foo kept")
      (is (not (str/includes? after "(* x 1)")) "first foo deleted"))))

(deftest delete-form-file-coordinate-target-line-miss
  (testing "target-line covering no same-named form → typed miss, no write"
    (let [path   (temp-clj-file src-dup-defn)
          before (slurp path)
          res    (file-ops/delete-form-file {:file path :qn "foo" :target-line 5})]
      (is (= :target-line-miss (:reason res)) "bound-check refuses off-target line")
      (is (= before (slurp path)) "file byte-unchanged"))))

(deftest execute-op-delete-form-threads-target-line
  (testing ":patch/delete-form op threads :target-line into the coordinate delete"
    (let [path  (temp-clj-file src-dup-defn)
          op    (patch/carto-patch :patch/delete-form
                                   {:qn "my.app.redef/foo" :file path :target-line 7})
          res   (patch-apply/execute-op! op nil)
          after (slurp path)]
      (is (r/ok? res) "op executes")
      (is (str/includes? after "(* x 1)") "first foo kept")
      (is (not (str/includes? after "(+ y 2)")) "addressed duplicate removed")))
  (testing "without target-line, an ambiguous duplicate is still refused"
    (let [path   (temp-clj-file src-dup-defn)
          before (slurp path)
          op     (patch/carto-patch :patch/delete-form {:qn "my.app.redef/foo" :file path})
          res    (patch-apply/execute-op! op nil)]
      (is (r/err? res) "ambiguous delete without coordinate is refused")
      (is (= before (slurp path)) "file byte-unchanged"))))

(deftest handle-delete-form-threads-target-line
  (testing "handler forwards :target-line to single-file duplicate deletion"
    (let [path  (temp-clj-file src-dup-defn)
          _     (form-ops/handle-delete-form
                 {:qn "my.app.redef/foo" :file path :target-line 7})
          after (slurp path)]
      (is (str/includes? after "(* x 1)") "first foo kept")
      (is (not (str/includes? after "(+ y 2)")) "addressed duplicate removed"))))

(deftest indexed-delete-form-dispatches-exact-delete-metadata
  (testing "Indexed coordinate deletion preserves the pre-write span for propagation."
    (let [path       (temp-clj-file src-dup-defn)
          dispatched (atom nil)]
      (with-redefs [carto-interceptors/resolve-form-location*
                    (constantly {:resolved/loc {:file path}})
                    handler-common/try-resolve
                    (fn [sym]
                      (when (= sym 'hive.events/dispatch-sync)
                        (fn [event]
                          (reset! dispatched event)
                          {})))]
        (form-ops/handle-delete-form
         {:qn "my.app.redef/foo" :scope "test-proj" :target-line 7})
        (let [[event-type params] @dispatched
              delete-meta (:deleted-forms params)]
          (is (= :file/write event-type))
          (is (= path (:path params)))
          (is (= [{:qn "my.app.redef/foo"
                   :target-line 7
                   :deleted-lines [7 7]}]
                 delete-meta)))))))

;; =============================================================================
;; ns form addressability
;; =============================================================================

(def ^:private src-with-ns-doc
  (str "(ns my.app.docd\n"
       "  \"Old docstring.\"\n"
       "  (:require [clojure.string :as str]))\n\n"
       "(defn alpha [x] (inc x))\n"))

(def ^:private new-ns-form
  (str "(ns my.app.docd\n"
       "  \"New docstring.\"\n"
       "  (:require [clojure.string :as str]))"))

(defn- write-ns-form
  "handle-write-form against a temp file, KG stubbed to miss so the
   single-file path runs. Returns [result-text file-contents]."
  [qn]
  (let [path (temp-clj-file src-with-ns-doc)]
    (with-redefs [carto-interceptors/resolve-form-location* (constantly {:resolved/miss :resolved/qn-not-indexed
                                                                        :resolved/data {:hint "stub miss"}})
                  file-ops/fallback-resolve                 (constantly nil)]
      [(result-text (form-ops/handle-write-form
                     {:qn qn :new-body new-ns-form :file path}))
       (slurp path)])))

(deftest write-form-targets-the-ns-form-by-namespace-name
  (testing "the (ns ...) form used to be the one top-level form no editing
            entry-point could address — ns-docstring edits fell back to raw writes"
    (let [[text after] (write-ns-form "my.app.docd")]
      (is (not (str/includes? text "No form found named"))
          "resolution reaches the ns form")
      (is (str/includes? after "New docstring."))
      (is (not (str/includes? after "Old docstring.")))
      (is (str/includes? after "(defn alpha [x] (inc x))")
          "the rest of the file is untouched"))))

(deftest write-form-targets-the-ns-form-by-explicit-spelling
  (testing "<ns>/ns spelling resolves identically"
    (let [[text after] (write-ns-form "my.app.docd/ns")]
      (is (not (str/includes? text "No form found named")))
      (is (str/includes? after "New docstring."))
      (is (not (str/includes? after "Old docstring."))))))

;; =============================================================================
;; ns-spec loss refusal
;; Reaching the ns form by qn is not enough: retyping it can silently DROP a
;; :require/:import/:refer/alias. Every whole-form resolution path must refuse
;; the shrink before the splice, the :file/write dispatch and the spit;
;; :allow-ns-spec-loss? is the declared-removal escape hatch.
;; =============================================================================

(def ^:private src-ns-two-requires
  (str "(ns my.app.lossy\n"                              ; 1
       "  \"Doc.\"\n"                                    ; 2
       "  (:require [clojure.string :as str]\n"          ; 3
       "            [clojure.set :as set]))\n\n"         ; 4
       "(defn alpha [x] (inc x))\n"))                    ; 6

(def ^:private ns-form-dropping-set
  (str "(ns my.app.lossy\n"
       "  \"Doc.\"\n"
       "  (:require [clojure.string :as str]))"))

(def ^:private ns-form-adding-walk
  (str "(ns my.app.lossy\n"
       "  \"Doc.\"\n"
       "  (:require [clojure.string :as str]\n"
       "            [clojure.set :as set]\n"
       "            [clojure.walk :as walk]))"))

(defn- kg-miss!
  "resolve-form-location* stub: qn is not in the carto index."
  [& _]
  {:resolved/miss :resolved/qn-not-indexed
   :resolved/data {:hint "stub miss"}})

(deftest ns-form-write-refuses-require-loss-single-file
  (testing "single-file path: retyping the ns form without :clojure.set is REFUSED"
    (let [path   (temp-clj-file src-ns-two-requires)
          before (slurp path)]
      (with-redefs [carto-interceptors/resolve-form-location* kg-miss!
                    file-ops/fallback-resolve                 (constantly nil)]
        (let [text (result-text (form-ops/handle-write-form
                                 {:qn       "my.app.lossy"
                                  :new-body ns-form-dropping-set
                                  :file     path}))]
          (is (= before (slurp path))
              "file byte-unchanged — the dropped :require survives on disk")
          (is (str/includes? (slurp path) "[clojure.set :as set]")
              "the spec the rewrite would have lost is still declared")
          (is (str/includes? text "clojure.set") "refusal names the lost require")
          (is (str/includes? text "allow-ns-spec-loss")
              "refusal names the declared-removal escape hatch")
          (is (str/includes? text "ns-edit")
              "refusal points at the tool that edits specs without retyping"))))))

(deftest ns-form-write-allows-declared-require-loss-single-file
  (testing ":allow-ns-spec-loss? true turns the refusal into a performed removal"
    (let [path (temp-clj-file src-ns-two-requires)]
      (with-redefs [carto-interceptors/resolve-form-location* kg-miss!
                    file-ops/fallback-resolve                 (constantly nil)]
        (let [text  (result-text (form-ops/handle-write-form
                                  {:qn                  "my.app.lossy"
                                   :new-body            ns-form-dropping-set
                                   :file                path
                                   :allow-ns-spec-loss? true}))
              after (slurp path)]
          (is (str/includes? text "\"ok\":true") "declared write proceeds")
          (is (not (str/includes? after "clojure.set")) "the declared removal applied")
          (is (str/includes? after "[clojure.string :as str]") "sibling require kept")
          (is (str/includes? after "(defn alpha [x] (inc x))")
              "the rest of the file is untouched"))))))

(deftest ns-form-write-refuses-require-loss-on-ns-file-fallback
  (testing "ns→file fallback path refuses before the spit"
    (let [path   (temp-clj-file src-ns-two-requires)
          before (slurp path)]
      (with-redefs [carto-interceptors/resolve-form-location* kg-miss!
                    file-ops/fallback-resolve                 (constantly {:file path :line 1})]
        (let [text (result-text (form-ops/handle-write-form
                                 {:qn "my.app.lossy" :new-body ns-form-dropping-set}))]
          (is (= before (slurp path)) "no spit happened")
          (is (str/includes? (slurp path) "[clojure.set :as set]") "require intact")
          (is (str/includes? text "clojure.set") "refusal names the lost require")))))
  (testing "the same fallback path performs the removal once it is declared"
    (let [path (temp-clj-file src-ns-two-requires)]
      (with-redefs [carto-interceptors/resolve-form-location* kg-miss!
                    file-ops/fallback-resolve                 (constantly {:file path :line 1})]
        (form-ops/handle-write-form {:qn                  "my.app.lossy"
                                     :new-body            ns-form-dropping-set
                                     :allow-ns-spec-loss? true})
        (is (not (str/includes? (slurp path) "clojure.set"))
            "declared removal reaches disk on the fallback path")))))

(deftest ns-form-write-refuses-require-loss-on-indexed-path
  (testing "KG-backed path refuses BEFORE the :file/write dispatch"
    (let [path       (temp-clj-file src-ns-two-requires)
          before     (slurp path)
          dispatched (atom nil)]
      (with-redefs [carto-interceptors/resolve-form-location*
                    (constantly {:resolved/loc {:file path :line 1 :col 1
                                                :form-text src-ns-two-requires
                                                :entry-id  "id-ns"}})
                    handler-common/try-resolve
                    (fn [sym]
                      (when (= sym 'hive.events/dispatch-sync)
                        (fn [event] (reset! dispatched event) {})))]
        (let [text (result-text (form-ops/handle-write-form
                                 {:qn       "my.app.lossy"
                                  :new-body ns-form-dropping-set
                                  :scope    "test-proj"}))]
          (is (nil? @dispatched)
              "refusal short-circuits before the :file/write event is dispatched")
          (is (= before (slurp path)) "file byte-unchanged")
          (is (str/includes? text "clojure.set") "refusal names the lost require"))))))

(deftest ns-form-write-allows-added-require
  (testing "direction-sensitive: an ns rewrite that only ADDS a require is not refused"
    (let [path (temp-clj-file src-ns-two-requires)]
      (with-redefs [carto-interceptors/resolve-form-location* kg-miss!
                    file-ops/fallback-resolve                 (constantly nil)]
        (let [text  (result-text (form-ops/handle-write-form
                                  {:qn "my.app.lossy" :new-body ns-form-adding-walk :file path}))
              after (slurp path)]
          (is (str/includes? text "\"ok\":true") "additive ns edit proceeds")
          (is (str/includes? after "[clojure.walk :as walk]") "the addition landed")
          (is (str/includes? after "[clojure.set :as set]") "nothing was lost"))))))

(deftest ns-spec-loss-guard-is-inert-on-non-ns-forms
  (testing "a defn rewrite in an ns-bearing file is untouched by the guard"
    (let [path (temp-clj-file src-ns-two-requires)]
      (with-redefs [carto-interceptors/resolve-form-location* kg-miss!
                    file-ops/fallback-resolve                 (constantly nil)]
        (let [text  (result-text (form-ops/handle-write-form
                                  {:qn "my.app.lossy/alpha" :new-body "(defn alpha [x] x)" :file path}))
              after (slurp path)]
          (is (str/includes? text "\"ok\":true") "non-ns write proceeds")
          (is (str/includes? after "(defn alpha [x] x)") "the edit landed")
          (is (str/includes? after "[clojure.set :as set]") "ns form untouched"))))))

(deftest positional-ns-form-write-honours-the-escape-hatch
  (testing "nameless positional mode refuses the loss, and the flag reaches hive-shape's guard"
    (let [path    (temp-clj-file src-ns-two-requires)
          before  (slurp path)
          refused (result-text (form-ops/handle-write-form
                                {:file path :target-line 1 :new-body ns-form-dropping-set}))]
      (is (= before (slurp path)) "positional refusal wrote nothing")
      (is (str/includes? refused "clojure.set") "refusal names the lost require")
      (let [allowed (result-text (form-ops/handle-write-form
                                  {:file                path
                                   :target-line         1
                                   :new-body            ns-form-dropping-set
                                   :allow-ns-spec-loss? true}))]
        (is (str/includes? allowed "\"ok\":true")
            ":allow-ns-spec-loss? is plumbed into the positional write")
        (is (not (str/includes? (slurp path) "clojure.set"))
            "declared removal applied")))))

(defn- ns-form-address
  "Structural id of the top-level ns form in `path` — the address branch's
   handle on the very form the guard protects."
  [path]
  (let [source (slurp path)]
    (some->> (address/addressable-syntax path source)
             (some (fn [entry]
                     (let [body (:body-str entry)]
                       (when (and (string? body)
                                  (str/starts-with? body "(ns ")
                                  (not (str/includes? body "defn")))
                         entry))))
             :address
             :syntax
             address/structural-id)))

(def ^:private lossy-ns-write-branches
  "Every resolution branch of the write-form COMMAND that can reach a write of
   the ns form: {:label str :stubs (fn [path] {var fn}) :params (fn [path] map)}.

   Each branch's stubs make that branch's own write REAL — the indexed branch
   dispatches into a :file/write that spits, the address branch falls through
   to its own spit — so a file left byte-unchanged can only mean the guard
   refused, never that the branch was inert."
  [{:label "indexed — KG-resolved, writes through the :file/write dispatch"
    :stubs (fn [path]
             {#'carto-interceptors/resolve-form-location*
              (fn [& _]
                {:resolved/loc {:file      path
                                :line      1
                                :col       1
                                :form-text src-ns-two-requires
                                :entry-id  "id-ns"}})
              #'handler-common/try-resolve
              (fn [sym]
                (when (= sym 'hive.events/dispatch-sync)
                  (fn [[_ event]] (spit (:path event) (:content event)) {})))})
    :params (fn [_] {:qn       "my.app.lossy"
                     :new-body ns-form-dropping-set
                     :scope    "test-proj"})}

   {:label "ns→file fallback — KG misses, ns resolves to a file, spits directly"
    :stubs (fn [path]
             {#'carto-interceptors/resolve-form-location* kg-miss!
              #'file-ops/fallback-resolve                 (constantly {:file path :line 1})})
    :params (fn [_] {:qn "my.app.lossy" :new-body ns-form-dropping-set})}

   {:label "single-file — unindexed qn rescued by an explicit :file"
    :stubs (fn [_]
             {#'carto-interceptors/resolve-form-location* kg-miss!
              #'file-ops/fallback-resolve                 (constantly nil)})
    :params (fn [path] {:qn       "my.app.lossy"
                        :new-body ns-form-dropping-set
                        :file     path})}

   {:label "positional — nameless :file + :target-line, no qn at all"
    :stubs (fn [_] {})
    :params (fn [path] {:file        path
                        :target-line 1
                        :new-body    ns-form-dropping-set})}

   {:label "structural address — the FormAddress branch of the same command"
    :stubs (fn [_] {#'handler-common/try-resolve (constantly nil)})
    :params (fn [path] {:address  (ns-form-address path)
                        :file     path
                        :new-body ns-form-dropping-set})}])

(deftest ns-form-write-refuses-require-loss-on-the-address-branch
  (testing "the FormAddress branch of write-form is not a way around the guard"
    (let [path    (temp-clj-file src-ns-two-requires)
          before  (slurp path)
          ns-addr (ns-form-address path)]
      (is (some? ns-addr)
          "precondition: the ns form is reachable by structural address")
      (with-redefs [handler-common/try-resolve (constantly nil)]
        (testing "apply is refused before write-address-source! spits"
          (let [text (result-text (form-ops/handle-write-form
                                   {:address  ns-addr
                                    :file     path
                                    :new-body ns-form-dropping-set}))]
            (is (= before (slurp path)) "file byte-unchanged")
            (is (str/includes? (slurp path) "[clojure.set :as set]")
                "the require the address write would have dropped survives")
            (is (str/includes? text "clojure.set") "refusal names the lost require")
            (is (str/includes? text "allow-ns-spec-loss")
                "refusal names the declared-removal escape hatch")
            (is (str/includes? text "ns-edit")
                "refusal points at the tool that edits specs without retyping")))
        (testing "preview is refused too — the answer does not depend on apply mode"
          (let [text (result-text (form-ops/handle-write-form
                                   {:address  ns-addr
                                    :file     path
                                    :new-body ns-form-dropping-set
                                    :preview? true}))]
            (is (str/includes? text "clojure.set")
                "a lossy preview is refused, not rendered")
            (is (= before (slurp path)) "preview stayed pure")))
        (testing "declared removal proceeds and replaces only the ns form"
          (let [text  (result-text (form-ops/handle-write-form
                                    {:address             ns-addr
                                     :file                path
                                     :new-body            ns-form-dropping-set
                                     :allow-ns-spec-loss? true}))
                after (slurp path)]
            (is (str/includes? text "structural") "the address write ran")
            (is (not (str/includes? after "clojure.set")) "declared removal applied")
            (is (str/includes? after "[clojure.string :as str]") "sibling require kept")
            (is (str/includes? after "(defn alpha [x] (inc x))")
                "the rest of the file is untouched")))))))

(deftest every-write-form-branch-refuses-the-ns-require-loss
  (testing "no branch of the write-form command can perform an ns write that drops a :require"
    (doseq [{:keys [label stubs params]} lossy-ns-write-branches]
      (testing label
        (let [path   (temp-clj-file src-ns-two-requires)
              before (slurp path)
              text   (with-redefs-fn (stubs path)
                       #(result-text (form-ops/handle-write-form (params path))))
              after  (slurp path)]
          (is (= before after)
              (str label " — the shrink was refused, not performed"))
          (is (str/includes? after "[clojure.set :as set]")
              (str label " — the require the rewrite would have dropped survives"))
          (is (str/includes? text "clojure.set")
              (str label " — the refusal names the lost require"))
          (is (str/includes? text "allow-ns-spec-loss")
              (str label " — the refusal names the declared-removal escape hatch")))))))

(deftest every-write-form-branch-honours-the-declared-removal
  (testing ":allow-ns-spec-loss? reaches the guard on every branch, so the
            advertised escape hatch is not decoration on any of them"
    (doseq [{:keys [label stubs params]} lossy-ns-write-branches]
      (testing label
        (let [path (temp-clj-file src-ns-two-requires)]
          (with-redefs-fn (stubs path)
            #(form-ops/handle-write-form
              (assoc (params path) :allow-ns-spec-loss? true)))
          (let [after (slurp path)]
            (is (not (str/includes? after "clojure.set"))
                (str label " — the declared removal reached disk"))
            (is (str/includes? after "[clojure.string :as str]")
                (str label " — the sibling require was kept"))
            (is (str/includes? after "(defn alpha [x] (inc x))")
                (str label " — the rest of the file is untouched"))))))))

(deftest write-form-stale-index-refuses-fallback-but-allows-single-file
  (let [path (temp-clj-file src-two-defns)
        resolved? (atom false)]
    (with-redefs [carto-interceptors/resolve-form-location*
                  (constantly {:resolved/miss :resolved/index-stale
                               :resolved/data {:hint "stale test row"}})
                  file-ops/fallback-resolve
                  (fn [& _] (reset! resolved? true) {:file path :line 5})
                  resolve-support/fallback-resolve-any (constantly nil)]
      (let [text (result-text
                  (form-ops/handle-write-form
                   {:qn "my.app.core/beta"
                    :new-body "(defn beta [y] (* y 2))"}))]
        (is (str/includes? text "refused (data-safety)"))
        (is (str/includes? text "stale test row"))
        (is (str/includes? (slurp path) "(dec y)")))
      (let [text (result-text
                  (form-ops/handle-write-form
                   {:qn "my.app.core/beta" :file path
                    :new-body "(defn beta [y] (* y 2))"}))]
        (is (str/includes? text "\"mode\":\"single-file\""))
        (is (str/includes? (slurp path) "(* y 2)")))
      (is (false? @resolved?) "a stale index row never falls back to ns->file"))))

(deftest write-form-pinned-file-targets-its-own-form
  (let [kg-path (temp-clj-file "(ns other.core)\n(defn beta [y] (dec y))\n")
        pinned-path (temp-clj-file src-two-defns)
        dispatched (atom nil)]
    (with-redefs [carto-interceptors/resolve-form-location*
                  (constantly {:resolved/loc {:file kg-path :line 99
                                              :form-text "(defn beta [y] (dec y))"
                                              :entry-id "id-beta"}})
                  form-ops/*file-write-dispatch*
                  (fn [[_ {:keys [path content] :as event}]]
                    (reset! dispatched event)
                    (spit path content)
                    {})]
      (let [text (result-text
                  (form-ops/handle-write-form
                   {:qn "my.app.core/beta"
                    :file pinned-path
                    :new-body "(defn beta [y] (* y 2))"}))]
        (is (re-find #"mode\W+indexed" text) text)
        (is (re-find #"replaced-lines\W+5\W+5" text) text)
        (is (str/includes? (slurp pinned-path) "(* y 2)"))
        (is (str/includes? (slurp kg-path) "(dec y)"))
        (is (= pinned-path (:path @dispatched)))))))

(deftest write-form-leaf-coordinates-and-indexed-preview
  (let [path (temp-clj-file "(ns my.app.reg)\n(def reg {:alpha 1})\n")
        dispatched (atom nil)]
    (with-redefs [carto-interceptors/resolve-form-location*
                  (constantly {:resolved/loc {:file path :line 2
                                              :form-text "(def reg {:alpha 1})"
                                              :leaf? true
                                              :target-line 2 :target-col 18}})
                  form-ops/*file-write-dispatch*
                  (fn [[_ {:keys [path content] :as event}]]
                    (reset! dispatched event)
                    (spit path content)
                    {})]
      (let [text (result-text
                  (form-ops/handle-write-form
                   {:qn "my.app.reg/reg::alpha" :new-body "2" :preview? true}))]
        (is (str/includes? text "preview?\":true") text)
        (is (str/includes? text "sub-form?\":true") text)
        (is (str/includes? text "mode\":\"indexed") text)
        (is (str/includes? text "kg-plan-summary") text)
        (is (nil? @dispatched))
        (is (str/includes? (slurp path) "{:alpha 1}")))
      (form-ops/handle-write-form
       {:qn "my.app.reg/reg::alpha" :new-body "2"})
      (is (= path (:path @dispatched)))
      (is (str/includes? (slurp path) "{:alpha 2}")))))

(deftest write-form-fallback-preview-and-indexed-write-refusals
  (let [path (temp-clj-file src-two-defns)]
    (with-redefs [carto-interceptors/resolve-form-location* kg-miss!
                  file-ops/fallback-resolve (constantly {:file path :line 5})]
      (let [text (result-text
                  (form-ops/handle-write-form
                   {:qn "my.app.core/beta"
                    :new-body "(defn beta [y] (* y 2))" :preview? true}))]
        (is (str/includes? text "mode\":\"fallback") text)
        (is (str/includes? text "preview?\":true") text)
        (is (str/includes? (slurp path) "(dec y)")))))
  (let [path (temp-clj-file src-two-defns)
        resolved {:file path :line 5 :col 1
                  :form-text "(defn beta  [y] (dec y))" :entry-id "id-beta"}]
    (with-redefs [carto-interceptors/resolve-form-location*
                  (constantly {:resolved/loc resolved})
                  handler-common/try-resolve (constantly nil)]
      (is (str/includes?
           (result-text (form-ops/handle-write-form
                         {:qn "my.app.core/beta"
                          :new-body "(defn beta [y] (* y 2))"}))
           "hive.events/dispatch-sync not available")))
    (with-redefs [carto-interceptors/resolve-form-location*
                  (constantly {:resolved/loc resolved})
                  form-ops/*file-write-dispatch* (constantly nil)]
      (is (str/includes?
           (str/replace
            (result-text (form-ops/handle-write-form
                          {:qn "my.app.core/beta"
                           :new-body "(defn beta [y] (* y 2))"}))
            "\\/" "/")
           "no :file/write handler is registered")))
    (is (str/includes? (slurp path) "(dec y)"))))

(deftest indexed-write-ignores-caller-line-and-blank-file
  (doseq [extra [{:line 3} {:file ""}]]
    (testing (str "resolved target wins over caller location " (pr-str extra))
      (let [path (temp-clj-file src-two-defns)
            dispatched (atom nil)
            resolved {:file path :line 5 :col 1
                      :form-text "(defn beta  [y] (dec y))"
                      :entry-id "id-beta"}]
        (with-redefs [carto-interceptors/resolve-form-location*
                      (constantly {:resolved/loc resolved})
                      form-ops/*file-write-dispatch*
                      (fn [[_ {:keys [path content] :as event}]]
                        (reset! dispatched event)
                        (spit path content)
                        {})]
          (form-ops/handle-write-form
           (merge {:qn "my.app.core/beta"
                   :new-body "(defn beta [y] (* y 2))"}
                  extra))
          (is (= path (:path @dispatched)))
          (is (= (str "(ns my.app.core)\n\n"
                      "(defn alpha [x] (inc x))\n\n"
                      "(defn beta [y] (* y 2))\n")
                 (slurp path))))))))
