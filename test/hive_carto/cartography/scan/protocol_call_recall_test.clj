;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.protocol-call-recall-test
  "Protocol method call targets in a DEGRADED (source-only, no LSP analysis)
   full scan ([CARTO-RECALL]).

   A protocol method var is not a top-level form, so the structural outline
   never mints an entry for it. With LSP up the sidecar defines the method,
   and nothing here changes that path. Without LSP the bounded kondo pass is
   the method's only definition: `collect/promote-protocol-method-defs` lifts
   it into per-file snippet collection, and only then does a call to the
   method keep its target id instead of being dropped.

   Three layers: the promotion itself (trifecta), real kondo + outline output
   through the edge collector, and `scan-project-full!` end to end on a
   sandbox project with no ICodeIntel provider."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-contracts.registry :as contracts]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.collect :as collect]
            [hive-carto.cartography.scan.dedupe :as dedupe]
            [hive-carto.cartography.scan.edge :as edge]
            [hive-carto.cartography.scan.kondo-data :as kondo]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.cartography.slots :as slots]
            [hive-carto.cartography.test-support.carto-sandbox :as sandbox]
            [hive-carto.structural :as structural]
            [hive-test.trifecta :refer [deftrifecta]]
            [clojure.test.check :as tc]
            [clojure.test.check.properties :as prop]
            [hive-test.mutation :refer [deftest-mutations]]))

(def ^:private fixture-tree
  "One protocol, and one caller that reaches its method through an alias."
  {"deps.edn"        "{:paths [\"src\"]}\n"
   "src/a/proto.clj" "(ns a.proto)\n(defprotocol P\n  (m [this]))\n"
   "src/a/user.clj"  "(ns a.user (:require [a.proto :as p]))\n(defn use-m [x] (p/m x))\n"})

;; -----------------------------------------------------------------------------
;; The promotion
;; -----------------------------------------------------------------------------

(defn- var-key
  "[ns name] of a var-definition row, as strings."
  [vd]
  [(str (:ns vd)) (str (:name vd))])

(defn- promotion-variant
  "A promote-protocol-method-defs look-alike with one guard switched off, for
   the mutation facet. Each opt names what the variant gets wrong."
  [{:keys [definers check-arglists? skip-known? once? key-fn]
    :or   {definers        '#{clojure.core/defprotocol cljs.core/defprotocol}
           check-arglists? true
           skip-known?     true
           once?           true
           key-fn          var-key}}]
  (fn [lsp kondo]
    (first
     (reduce (fn [[defs known :as acc] vd]
               (let [k (key-fn vd)]
                 (if (and (contains? definers (:defined-by vd))
                          (or (not check-arglists?) (seq (:arglists vd)))
                          (or (not skip-known?) (not (contains? known k))))
                   [(conj defs vd) (cond-> known once? (conj k))]
                   acc)))
             [(vec lsp) (into #{} (map key-fn) lsp)]
             kondo))))

(def ^:private fixture-categories
  "Closed acceptance table: each category declares its LSP rows, kondo rows,
   and exact appended row indices. Expected keys come from category decisions,
   not from the production promotion predicate or deduplication algorithm."
  {:clj-method     {:lsp [] :kondo [{:name 'm :defined-by 'clojure.core/defprotocol
                                     :arglists ["[this]"]}] :append [0]}
   :cljs-method    {:lsp [] :kondo [{:name 'm :defined-by 'cljs.core/defprotocol
                                     :arglists ["[this]"]}] :append [0]}
   :present-in-lsp {:lsp [{:name 'm}] :kondo [{:name 'm :defined-by 'clojure.core/defprotocol
                                              :arglists ["[this]"]}] :append []}
   :no-arglists    {:lsp [] :kondo [{:name 'P :defined-by 'clojure.core/defprotocol
                                     :arglists []}] :append []}
   :non-protocol   {:lsp [] :kondo [{:name 'm :defined-by 'clojure.core/defrecord
                                     :arglists ["[this]"]}] :append []}
   :duplicate      {:lsp [] :kondo [{:name 'm :defined-by 'clojure.core/defprotocol
                                     :arglists ["[this]"]}
                                    {:name 'm :defined-by 'clojure.core/defprotocol
                                     :arglists ["[this]"]}] :append [0]}
   :cljc-both-langs {:lsp [] :kondo [{:name 'm :defined-by 'clojure.core/defprotocol
                                      :arglists ["[this]"]}
                                     {:name 'm :defined-by 'cljs.core/defprotocol
                                      :arglists ["[this]"]}] :append [0]}})

(def ^:private promotion-args-gen
  "Compose independent acceptance categories in arbitrary order. Each fixture
   gets its own namespace so only its declared within-category collisions
   matter; :expect is read from the table's :append indices."
  (gen/fmap
   (fn [categories]
     (let [fixtures (map-indexed
                     (fn [i category]
                       (let [{:keys [lsp kondo append]} (fixture-categories category)
                             ns-name (symbol (str "fixture." i))
                             row #(assoc % :ns ns-name)]
                         {:lsp (mapv row lsp)
                          :kondo (mapv row kondo)
                          :expected (mapv (fn [index]
                                            [(str ns-name) (str (:name (nth kondo index)))])
                                          append)}))
                     categories)
           lsp (into [{:ns 'fixture.control :name 'control}] (mapcat :lsp fixtures))
           kondo (vec (mapcat :kondo fixtures))
           shared {:lsp-n (count lsp) :expect (vec (mapcat :expected fixtures))}
           tag (fn [src] (fn [i vd] (merge vd shared {:src src :i i})))]
       [(vec (map-indexed (tag :lsp) lsp))
        (vec (map-indexed (tag :kondo) kondo))]))
   (gen/vector (gen/elements (vec (keys fixture-categories))) 1 8)))

(defn- promotion-holds?
  "Output-only oracle: LSP rows survive in order and appended row identities
   match the category table's exact expected keys in order. The table, not
   this predicate, decides which kinds of rows merit promotion."
  [out]
  (let [[lsp added] (split-with #(= :lsp (:src %)) out)
        {:keys [lsp-n expect]} (first out)]
    (boolean
     (and (vector? out)
          (seq out)
          (= (range lsp-n) (map :i lsp))
          (every? #(= :kondo (:src %)) added)
          (= expect (mapv var-key added))))))

(deftrifecta protocol-method-promotion
  hive-carto.cartography.scan.collect/promote-protocol-method-defs
  {:golden-path "test/golden/cartography/scan/protocol-method-promotion.edn"
   :cases {:missing [[{:ns 'a.proto :name 'P :file "file:///a/proto.clj" :row 2}]
                     [{:ns 'a.proto :name 'm :defined-by 'clojure.core/defprotocol
                       :arglists ["[this]"] :file "file:///a/proto.clj" :row 3}]]
           :cljs [[] [{:ns 'a.proto :name 'm :defined-by 'cljs.core/defprotocol
                        :arglists ["[this]"] :file "file:///a/proto.cljs" :row 3}]]
           :present [[{:ns 'a.proto :name 'm :file "file:///a/proto.clj" :row 3}]
                     [{:ns 'a.proto :name 'm :defined-by 'clojure.core/defprotocol
                       :arglists ["[this]"] :file "file:///a/proto.clj" :row 3}]]
           :no-arglists [[] [{:ns 'a.proto :name 'P :defined-by 'clojure.core/defprotocol
                              :arglists [] :file "file:///a/proto.clj" :row 2}]]
           :header-and-method [[] [{:ns 'a.proto :name 'P :defined-by 'clojure.core/defprotocol
                                    :arglists [] :file "file:///a/proto.clj" :row 2}
                                   {:ns 'a.proto :name 'm :defined-by 'clojure.core/defprotocol
                                    :arglists ["[this]"] :file "file:///a/proto.clj" :row 3}]]
           :cljc-both-langs [[] [{:ns 'c.proto :name 'o :defined-by 'clojure.core/defprotocol
                                  :arglists ["[this]"] :file "file:///c/proto.cljc" :row 3}
                                 {:ns 'c.proto :name 'o :defined-by 'cljs.core/defprotocol
                                  :arglists ["[this]"] :file "file:///c/proto.cljc" :row 3}]]
           :string-spelled-lsp [[{:ns "a.proto" :name "m" :file "file:///a/proto.clj" :row 3}]
                                [{:ns 'a.proto :name 'm :defined-by 'clojure.core/defprotocol
                                  :arglists ["[this]"] :file "file:///a/proto.clj" :row 3}]]
           :implementation [[] [{:ns 'a.user :name 'm :defined-by 'clojure.core/defrecord
                                 :arglists ["[this]"] :file "file:///a/user.clj" :row 5}]]}
   :apply? true
   :gen promotion-args-gen
   :pred promotion-holds?
   :property-type :pred-fn
   :num-tests 100
   :mutations [["drop-methods: the base behaviour" (fn [lsp _] (vec lsp))]
               ["add every kondo row" (fn [lsp kondo] (into (vec lsp) kondo))]
               ["promote protocol headers too (no arglists guard)"
                (promotion-variant {:check-arglists? false})]
               ["clojure.core/defprotocol only"
                (promotion-variant {:definers '#{clojure.core/defprotocol}})]
               ["re-add vars LSP already defines"
                (promotion-variant {:skip-known? false})]
               ["append a .cljc method once per language"
                (promotion-variant {:once? false})]
               ["match vars on raw ns/name values"
                (promotion-variant {:key-fn (juxt :ns :name)})]]})

(deftest promotion-property-rejects-incomplete-method-sets
  (let [check (fn [subject]
                (tc/quick-check
                 300
                 (prop/for-all [[lsp kondo] promotion-args-gen]
                   (promotion-holds? (subject lsp kondo)))))]
    (is (:result (check collect/promote-protocol-method-defs)))
    (testing "dropping all method rows breaks completeness"
      (is (false? (:result (check (fn [lsp _] (vec lsp)))))))
    (testing "dropping cljs.core/defprotocol methods breaks completeness"
      (is (false? (:result (check (promotion-variant
                                   {:definers '#{clojure.core/defprotocol}}))))))))

;; -----------------------------------------------------------------------------
;; Real kondo + outline through the edge collector
;; -----------------------------------------------------------------------------

(deftest degraded-source-only-recovers-protocol-method-call-target
  (sandbox/run!
   {:tree fixture-tree}
   (fn [{:keys [files]}]
     (let [proto (get files "src/a/proto.clj")
           user (get files "src/a/user.clj")
           source-files [proto user]
           {:keys [var-defs call-graph]} (kondo/resolve-for-files {:files source-files})
           ;; No LSP provider: the kondo definitions are the only semantic rows.
           promoted-defs (collect/promote-protocol-method-defs [] var-defs)
           entries (into {}
                         (for [f source-files
                               :let [ns-name (if (= f proto) "a.proto" "a.user")
                                     outline (structural/outline {:file f})]
                               [qn entry] (collect/merge-var-def-entries
                                            (collect/forms->entries (:forms outline) f ns-name)
                                            (filter #(= (str "file://" f) (:file %)) promoted-defs)
                                            f ns-name)]
                           [qn entry]))
           ;; A recording port, not an extractor mock: only persistence is stubbed.
           writes (atom [])
           ids (dedupe/batch-add-memory-entries-core*
                 {:find-existing-fn (constantly nil)
                  :index-fn (fn [chunk] (swap! writes into chunk))
                  :hash-fn (constantly "hash")
                  :gen-id-fn (fn [qn scope] (str scope ":" qn))
                  :scope-fn (fn [tags _] tags)}
                 entries "fixture")
           edges (edge/collect-call-edges
                   (edge/normalize-call-graph call-graph identity) ids)]
       (testing "real extraction resolves the alias p/m to a.proto/m"
         (is (some #(and (= 'a.proto (:callee-ns %)) (= 'm (:callee-fn %))) call-graph)))
       (testing "the method is minted with source provenance and its call survives"
         (is (contains? entries "a.proto/m"))
         (is (every? (set (:tags (get entries "a.proto/m")))
                     [(str "file:" proto) "line:3" "defined-by:clojure.core/defprotocol"]))
         (is (some #(= "fixture:a.proto/m" (:id %)) @writes))
         (is (= [{:from "fixture:a.user/use-m" :to "fixture:a.proto/m"
                  :relation :depends-on :source-type :automated :confidence 0.95
                  :file user :line 2 :col 17}]
                edges)))))))

;; -----------------------------------------------------------------------------
;; scan-project-full! end to end
;; -----------------------------------------------------------------------------

(defn- without-code-intel
  "Call `f` with NO ICodeIntel provider registered, so a full scan takes the
   production degraded route: the registry's Noop answers
   :contracts/provider-unavailable and the scan indexes source-only. Whatever
   provider was registered before is registered again afterwards."
  [f]
  (let [prior (when (contracts/registered? :ICodeIntel)
                (contracts/provider :ICodeIntel))]
    (contracts/unregister! :ICodeIntel)
    (try (f)
         (finally (when prior (contracts/register! :ICodeIntel prior))))))

(defn- recording-indexer
  "An IEntryIndexer that records every chunk it is handed into `sink` and
   persists nothing."
  [sink]
  (reify ports/IEntryIndexer
    (-index-chunk! [_ chunk] (swap! sink into chunk) nil)))

(defn- degraded-full-scan
  "Run the production `scan-project-full!` over `fixture-tree` in a sandbox,
   with no ICodeIntel provider, and `params` merged into its input. Entries
   are recorded at the IEntryIndexer port; edges go through the production
   slot writer into the sandbox's in-memory :carto store and are read back
   from it. Returns {:result :scan :entries :edges :proto :user}."
  [params]
  (let [indexed (atom [])
        result  (without-code-intel
                 #(sandbox/run!
                   {:tree fixture-tree}
                   (fn [{:keys [root files]}]
                     {:proto (get files "src/a/proto.clj")
                      :user  (get files "src/a/user.clj")
                      :scan  (binding [scan/*scan-entry-indexer* (recording-indexer indexed)]
                               (scan/scan-project-full! (assoc params :scope root)))
                      :edges (slots/query :carto
                                          '[:find ?from ?to ?file
                                            :where [?e :kg-edge/from ?from]
                                                   [?e :kg-edge/to ?to]
                                                   [?e :kg-edge/file ?file]])})))]
    (assoc (:value result)
           :result  (select-keys result [:status :error])
           :entries @indexed)))

(defn- entry-for
  "The recorded entry tagged `qn:<qn>`, or nil."
  [entries qn]
  (some #(when (some #{(str "qn:" qn)} (:tags %)) %) entries))

(defn- fixture-qns
  "The qn tags of the entries the fixture's own namespaces produced, for a
   failure message that names what WAS minted (dependency entries elided)."
  [entries]
  (sort (for [e entries, t (:tags e) :when (str/starts-with? t "qn:a.")] t)))

(deftest production-full-scan-recovers-degraded-protocol-method
  ;; The production wiring end to end: scan-project-full! with no LSP
  ;; provider, the real parser pool and the real kondo pass. Reverting the
  ;; per-file merge in scan-project-full! from method-by-file to by-file
  ;; turns the :source-only arm red (no a.proto/m entry, so no edge).
  ;;
  ;; Two routes reach this state. Default (CARTO-SCAN-PERF): no fresh sidecar
  ;; generation, so the kondo prefetch IS the analysis and nothing degrades.
  ;; Forced through the :lsp-data-fn port: the old wait-then-degrade route.
  (doseq [[route params expect]
          [[:kondo-primary {} [:kondo-primary nil]]
           [:source-only {:ports {:lsp-data-fn #(scan/resolve-lsp-data-timeboxed %)}}
            [nil :source-only]]]]
    (testing (str route)
      (let [{:keys [result scan entries edges proto user]} (degraded-full-scan params)
            method (entry-for entries "a.proto/m")
            caller (entry-for entries "a.user/use-m")]
        (is (= :ok (:status result)) (pr-str (:error result)))
        (testing "the scan took the expected route and its kondo pass completed"
          (is (= expect ((juxt :analysis-source :degraded) scan))
              (pr-str (:warnings scan)))
          (is (= {:status :ok} (:kondo-union scan)))
          (is (empty? (:errors scan)) (pr-str (:errors scan))))
        (testing "the method is minted with its source location"
          (is (some? method) (pr-str (fixture-qns entries)))
          (is (every? (set (:tags method))
                      [(str "file:" proto) "line:3" "defined-by:clojure.core/defprotocol"])))
        (testing "the aliased call p/m survives as an edge to the method"
          (is (some? caller))
          (is (contains? edges [(:id caller) (:id method) user]) (pr-str edges)))))))

(deftest production-full-scan-reports-a-failed-kondo-pass
  ;; The other side of the same dependency: in a degraded scan the method's
  ;; only definition is the kondo pass, so a pass that fails must SAY so, in
  ;; :kondo-union and in :warnings, instead of leaving a confident 0 callers.
  (let [{:keys [result scan entries]}
        (degraded-full-scan
         {:kondo-union-opts {:resolve-fn (fn [_] {:error   :analysis/kondo-unavailable
                                                  :message "fixture: kondo absent"})}})]
    (is (= :ok (:status result)) (pr-str (:error result)))
    (is (= :source-only (:degraded scan)))
    (is (= {:status :error :error :analysis/kondo-unavailable :message "fixture: kondo absent"}
           (:kondo-union scan)))
    (is (some #(str/includes? % "clj-kondo union pass did not complete") (:warnings scan))
        (pr-str (:warnings scan)))
    (testing "the loss is real: without the pass no method entry is minted"
      (is (nil? (entry-for entries "a.proto/m")))
      (is (some? (entry-for entries "a.user/use-m"))))))
