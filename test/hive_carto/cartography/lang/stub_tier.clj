(ns hive-carto.cartography.lang.stub-tier
  "Test doubles for the foreign-tier ports.

   A double is a CLAIM about a port, so these are held to the port contract by
   `foreign-form-test`'s conformance suite — the same cases run against the
   real Go tier whenever hive-shape-go is on the classpath. A docstring
   asserting fidelity is not evidence.

   The toy language: a declaration starts at its line and runs to the line
   before the next blank one; a source containing BAD does not verify."
  (:require [clojure.string :as str]
            [hive-carto.cartography.lang.ports :as ports]
            [hive-carto.carto-editing.file-guard :as fg]))

(defn- lines [s] (vec (str/split-lines s)))

(defn- scan-end
  [ls line]
  (let [n (count ls)]
    (loop [j line]
      (cond (> j n) n
            (str/blank? (nth ls (dec j))) (dec j)
            :else (recur (inc j))))))

(defrecord ToyTier [verifies?]
  ports/ILangDialect
  (language [_] :toy)
  (claims-extension? [_ ext] (= "toy" ext))

  ports/ILangRender
  (form-data? [_ v] (and (map? v) (contains? v :toy/kind)))
  (render-node [_ node]
    (if (= :toy/decl (:toy/kind node))
      (str "decl " (:name node) " end")
      {:error (str "unknown toy kind " (pr-str (:toy/kind node)))
       :reason :render-failed}))

  ports/ILangEdit
  (declaration-extent [_ source line {:keys [end-line]}]
    (let [ls (lines source)
          n  (count ls)]
      (cond
        (or (not (integer? line)) (< line 1) (> line n))
        {:error "line is outside the source" :reason :invalid-address}

        (and (integer? end-line) (or (< end-line line) (> end-line n)))
        {:error "end-line is outside the source" :reason :invalid-address}

        :else {:start-line line :end-line (or end-line (scan-end ls line))})))

  (edit-declaration [this op source line new-text opts]
    (let [e (ports/declaration-extent this source line opts)]
      (cond
        (:error e) e

        (not (contains? #{:replace :insert-after :delete} op))
        {:error (str "this tier has no edit operation " (pr-str op))
         :reason :unknown-op}

        :else
        (let [ls    (lines source)
              head  (subvec ls 0 (dec (:start-line e)))
              decl  (subvec ls (dec (:start-line e)) (:end-line e))
              tail  (subvec ls (:end-line e))
              body  (str/split-lines (or new-text ""))
              ;; split-lines drops a terminating newline, and a splice that
              ;; silently unterminates the file is not faithful to a tier that
              ;; edits bytes. Replacing a declaration with its own text must
              ;; change nothing at all.
              term? (str/ends-with? source "\n")]
          {:ok true
           :source (cond-> (str/join "\n"
                                     (case op
                                       :replace      (concat head body tail)
                                       :insert-after (concat head decl [""] body tail)
                                       ;; A delete removes exactly the extent;
                                       ;; the blank lines around it stay.
                                       :delete       (concat head tail)))
                     term? (str "\n"))
           :deleted-text (str/join "\n" decl)}))))

  (verify-source [_ source]
    (cond
      (not verifies?) {:skip true :reason :no-verifier}
      (str/includes? source "BAD") {:error "toy source is malformed"
                                    :reason :parse-error}
      :else {:ok source})))

;; The parse role is declared OUTSIDE the record on purpose: a tier that
;; renders but cannot parse is the state hive-shape-go was in until the go/ast
;; host landed, and `EditOnlyTier` below is the double that still holds it.
(extend-type ToyTier
  ports/ILangParse
  (parse-source [_ source]
    (let [decls (into []
                      (keep (fn [l]
                              (when-let [[_ nm] (re-matches #"decl (\S+) end" l)]
                                {:toy/kind :toy/decl :name nm})))
                      (str/split-lines source))]
      (if (seq decls)
        {:decls decls}
        {:error "no toy declaration here" :reason :parse-error}))))

(defrecord EditOnlyTier [inner]
  ports/ILangDialect
  (language [_] :editonly)
  (claims-extension? [_ ext] (= "eo" ext))

  ports/ILangEdit
  (declaration-extent [_ source line opts]
    (ports/declaration-extent inner source line opts))
  (edit-declaration [_ op source line new-text opts]
    (ports/edit-declaration inner op source line new-text opts))
  (verify-source [_ source] (ports/verify-source inner source)))

(defn- block-around
  "The extent of the run of non-blank lines containing `line`, or a refusal."
  [ls line]
  (if (str/blank? (get ls (dec line) ""))
    {:error "no declaration covers this line" :reason :invalid-address}
    {:start-line (loop [i line]
                   (if (or (= 1 i) (str/blank? (ls (- i 2)))) i (recur (dec i))))
     :end-line   (scan-end ls line)}))

(defrecord ContainingTier [inner state-position]
  ports/ILangDialect
  (language [_] :toy)
  (claims-extension? [_ ext] (ports/claims-extension? inner ext))

  ports/ILangParse
  (parse-source [_ source]
    (if-let [[i l] (first (keep-indexed (fn [i l] (when (str/starts-with? l "decl ") [i l]))
                                        (lines source)))]
      {:decls [(state-position {:toy/kind :toy/decl :name (subs l 5)} (inc i))]}
      {:error "no toy declaration here" :reason :parse-error}))

  ports/ILangEdit
  (declaration-extent [_ source line _]
    (block-around (lines source) line))
  (edit-declaration [this op source line new-text opts]
    (let [e (ports/declaration-extent this source line opts)]
      (if (:error e)
        e
        (ports/edit-declaration inner op source (:start-line e) new-text
                                {:end-line (:end-line e)}))))
  (verify-source [_ source] (ports/verify-source inner source)))

(defrecord RecordingWorkspace [files writes reindexes]
  ports/IWorkspace
  (read-source [_ file]
    (if-let [c (get @files file)]
      c
      {:error (str "no such file " file) :reason :unreadable}))
  (write-source! [this file content]
    (ports/write-source! this file content nil))
  (write-source! [_ file content expected-hash]
    ;; Honours the expected hash as FileWorkspace does, so a raced file is
    ;; refused here too and its bytes stay as the racer left them.
    (let [actual (fg/content-hash (get @files file))]
      (if (and expected-hash (not= expected-hash actual))
        {:error  (str "cannot write " file ": file changed after read; nothing written.")
         :reason :changed-after-read}
        (do (swap! files assoc file content)
            (swap! writes conj file)
            {:ok true}))))
  (reindex! [_ scope]
    (swap! reindexes conj scope)
    {:reindexed? true :polyglot {:status :ok}}))

(defn toy-tier
  "A toy tier with a working verifier."
  []
  (->ToyTier true))

(defn unverified-toy-tier
  "A toy tier that declares no verifier — the stated-limit case."
  []
  (->ToyTier false))

(defn edit-only-tier
  "A tier that addresses and edits but cannot render: the ISP case, where
   `satisfies?` is the capability probe."
  []
  (->EditOnlyTier (toy-tier)))

(defn containing-tier
  "A tier whose extent falls back to the declaration CONTAINING a line. A
   declaration is a run of non-blank lines: leading marks, a `decl NAME`
   line, a body.

   `state-position` (decl, the 1-based line of `decl NAME` in the parsed
   text) -> decl is how the tier says where the declaration is named; by
   default it says nothing."
  ([] (containing-tier (fn [decl _] decl)))
  ([state-position] (->ContainingTier (toy-tier) state-position)))

(defn workspace
  "A recording workspace over an in-memory file map."
  [file->content]
  (->RecordingWorkspace (atom file->content) (atom []) (atom [])))

(defn tier-source
  "An ITierSource plug answering `tier` for every path, or for the paths
   `claims-extension?` accepts when `strict?`."
  ([tier] (tier-source tier false))
  ([tier strict?]
   (reify ports/ITierSource
     (tier-for [_ path]
       (when (or (not strict?)
                 (and (string? path)
                      (ports/claims-extension?
                       tier (last (str/split path #"\.")))))
         tier)))))

(defn resolver
  "An injectable qn resolver: a map of qn -> location."
  [qn->location]
  (fn [qn _scope]
    (when-let [loc (get qn->location qn)]
      {:qn qn :location loc})))

(def index-answer
  "A canned IndexAnswer: two packages, an interface, a struct satisfying it,
   a caller binding to the INTERFACE method, and one indexing error. The
   shape every indexing-tier double answers, so the analyzer and the leg are
   tested against one vocabulary."
  {:root     "/repo"
   :language :toy
   :module   "acme.test/mini"
   :packages [{:module "pkg.a" :dir "pkg/a" :name "a" :files 1 :test-files 0}
              {:module "pkg.b" :dir "pkg/b" :name "b" :files 1 :test-files 1}]
   :nodes    [{:id "pkg.a/Iface" :label "Interface" :name "Iface" :module "pkg.a"
               :file "pkg/a/a.toy" :line 3 :end-line 5 :exported true :test false}
              {:id "pkg.a/Iface.M" :label "Method" :name "Iface.M" :module "pkg.a"
               :file "pkg/a/a.toy" :line 4 :end-line 4 :exported true :test false
               :parent "Iface" :signature "func (Iface).M() int" :return-type "int"}
              {:id "pkg.a/T" :label "Struct" :name "T" :module "pkg.a"
               :file "pkg/a/a.toy" :line 7 :end-line 9 :exported true :test false}
              {:id "pkg.a/T.M" :label "Method" :name "T.M" :module "pkg.a"
               :file "pkg/a/a.toy" :line 11 :end-line 13 :exported true :test false
               :parent "T" :receiver "*T" :signature "func (*T).M() int" :return-type "int"}
              {:id "pkg.b/Caller" :label "Function" :name "Caller" :module "pkg.b"
               :file "pkg/b/b.toy" :line 5 :end-line 8 :exported false :test false}
              {:id "pkg.b/TestCaller" :label "Function" :name "TestCaller" :module "pkg.b"
               :file "pkg/b/b_test.toy" :line 3 :end-line 6 :exported true :test true}]
   :edges    [{:from "pkg.b/Caller" :to "pkg.a/Iface.M" :rel :calls :line 6}
              {:from "pkg.a/T" :to "pkg.a/Iface" :rel :inherits :line 7}
              {:from "pkg.a/T.M" :to "pkg.a/Iface.M" :rel :inherits :line 11}
              {:from "pkg.a/T" :to "pkg.a/T.M" :rel :defines-method :line 11}
              {:from "pkg.b/Caller" :to "pkg.a/T" :rel :usage :line 6}]
   :errors   ["pkg/b: could not import fmt"]
   :stats    {:packages 2 :nodes 6 :edges 5}})

(defrecord IndexingTier [lang ext answer available? roots]
  ports/ILangDialect
  (language [_] lang)
  (claims-extension? [_ e] (= ext e))

  ports/ILangIndex
  (index-module [_ root opts]
    (if (:probe? opts)
      {:available? available?}
      (do (swap! roots conj root)
          (if (map? answer)
            (assoc answer :root root :language lang)
            {:error "this double has no answer" :reason :index-failed})))))

(defn indexing-tier
  "A tier that indexes: claims `ext`, answers `answer` (or a failure when
   nil), and reports `available?` to the probe. Records every root it was
   asked to index in `:roots`."
  ([lang ext answer] (indexing-tier lang ext answer true))
  ([lang ext answer available?] (->IndexingTier lang ext answer available? (atom []))))
