(ns hive-carto.cartography.ns-edit-guard-trifecta-test
  "ns-edit refuses params it does not read and a require of the edited
   file's own namespace, and runs its read-modify-write under the carto file
   lock. The edit is a recording stub on the injected `edit!` port."
  (:require [clojure.test.check.generators :as gen]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.cartography.handlers.structural]
            [hive-carto.cartography.ns-edit-guard :as guard]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.carto-editing.ns-form :as ns-form]))

;; =============================================================================
;; unknown-params
;; =============================================================================

(def ^:private op-params [:ns :as :refer :new-ns :new-as :symbol :class])

(def ^:private gen-param-keys
  (gen/map (gen/elements [:ns :as :file :op :preview? :scope :alias :dry-run :bogus :select])
           gen/string-alphanumeric
           {:max-elements 5}))

(deftrifecta unknown-params-contract
  hive-carto.cartography.ns-edit-guard/unknown-params
  {:golden-path "test/golden/hive-carto/ns-edit-unknown-params.edn"
   :cases       {:clean      [op-params {:file "/a.clj" :op "add-require" :ns "a.b" :as "ab"}]
                 :alias      [op-params {:file "/a.clj" :op "add-require" :ns "a.b" :alias "ab"}]
                 :dry-run    [op-params {:file "/a.clj" :op "add-require" :ns "a.b" :dry-run true}]
                 :dispatcher [op-params {:file "/a.clj" :op "add-require" :ns "a.b"
                                         :scope "p" :scope-source :explicit :timeout-ms 5}]
                 :several    [op-params {:zeta 1 :alpha 2 :ns "a.b"}]}
   :apply?      true
   :gen         (gen/fmap (fn [p] [op-params p]) gen-param-keys)
   :pred        vector?
   :mutations   [["nothing-unknown" (fn [_ _] [])]
                 ["meta-params-unknown"
                  (fn [ops p] (vec (sort-by str (remove (set ops) (keys p)))))]]})

;; =============================================================================
;; validate-ns-edit-params refuses an unknown param before any file IO
;; =============================================================================

(deftrifecta validate-ns-edit-unknown-contract
  hive-carto.cartography.handlers.structural/validate-ns-edit-params
  {:golden-path "test/golden/hive-carto/ns-edit-validate-unknown.edn"
   :cases       {:valid    {:file "/a.clj" :op "add-require" :ns "a.b" :as "ab"}
                 :alias    {:file "/a.clj" :op "add-require" :ns "a.b" :alias "ab"}
                 :dry-run  {:file "/a.clj" :op "remove-require" :ns "a.b" :dry-run "true"}
                 :missing  {:file "/a.clj" :op "add-require"}}
   :mutations   [["never-refuses" (fn [_] nil)]
                 ["unknown-ignored"
                  (fn [p] (when-not (:ns p)
                            {:error "add-require expects :ns (+ optional :as, :refer); missing :ns"
                             :error-type :carto/ns-edit-invalid-params
                             :op :add-require :required [:ns] :optional [:as :refer]
                             :supplied [] :missing [:ns] :unexpected [] :invalid []}))]]})

;; =============================================================================
;; self-require-refusal
;; =============================================================================

(deftrifecta self-require-refusal-contract
  hive-carto.cartography.ns-edit-guard/self-require-refusal
  {:golden-path "test/golden/hive-carto/ns-edit-self-require.edn"
   :cases       {:add-require-self   [{:op :add-require :ns "demo.core"} "demo.core"]
                 :add-require-other  [{:op :add-require :ns "clojure.set"} "demo.core"]
                 :add-refer-self     [{:op :add-refer :ns "demo.core" :symbol "f"} "demo.core"]
                 :rename-to-self     [{:op :rename-require :ns "a.b" :new-ns "demo.core"} "demo.core"]
                 :remove-require     [{:op :remove-require :ns "demo.core"} "demo.core"]
                 :unknown-file-ns    [{:op :add-require :ns "demo.core"} nil]}
   :apply?      true
   :gen         (gen/tuple (gen/hash-map :op (gen/elements [:add-require :add-refer :rename-require
                                                            :remove-require :add-import])
                                         :ns (gen/elements ["demo.core" "a.b"])
                                         :new-ns (gen/elements ["demo.core" "c.d"]))
                           (gen/elements ["demo.core" "a.b" nil]))
   :pred        #(or (nil? %) (string? (:error %)))
   :mutations   [["never-refuses" (fn [_ _] nil)]
                 ["add-require-only"
                  (fn [{:keys [op ns]} file-ns]
                    (when (and (= :add-require op) (= ns file-ns))
                      {:error (str "ns-edit add-require refused: " file-ns
                                   " is the namespace of the file being edited, and a"
                                   " namespace cannot require itself. Nothing was written.")}))]]})

;; =============================================================================
;; locked-ns-edit! holds the file lock around the edit
;; =============================================================================

(defn- temp-source [ns-name]
  (let [f (java.io.File/createTempFile "ns-edit-guard" ".clj")]
    (spit f (str "(ns " ns-name ")\n"))
    (.deleteOnExit f)
    (.getPath f)))

(defn- recording-edit
  "Recording stub for the `edit!` port: counts calls, answers {:changed? true}."
  [calls]
  (fn [request] (swap! calls conj request) {:changed? true}))

(defn edit-outcome
  "Runs `locked-ns-edit!` with a recording stub on a fresh file declaring
   :file-ns. With :held? another thread holds the file's lock for the whole
   call and the lock wait is bounded at 200 ms. -> {:edit-calls n :error? b}."
  [{:keys [held? file-ns request]}]
  (let [file    (temp-source file-ns)
        calls   (atom [])
        request (assoc request :file file)
        run     #(binding [fg/*lock-timeout-ms* 200]
                   (guard/locked-ns-edit! (recording-edit calls) request))
        result  (if held?
                  (let [locked  (promise)
                        release (promise)
                        holder  (future (fg/with-file-locks [file]
                                          (deliver locked true)
                                          @release))]
                    @locked
                    (try (run) (finally (deliver release true) @holder)))
                  (run))]
    {:edit-calls (count @calls)
     :error?     (contains? result :error)}))

(def ^:private lock-cases
  {:free         {:held? false :file-ns "demo.core" :request {:op :add-require :ns "clojure.set"}}
   :held         {:held? true  :file-ns "demo.core" :request {:op :add-require :ns "clojure.set"}}
   :self-require {:held? false :file-ns "demo.core" :request {:op :add-require :ns "demo.core"}}})

(deftrifecta locked-ns-edit-contract
  hive-carto.cartography.ns-edit-guard-trifecta-test/edit-outcome
  {:golden-path "test/golden/hive-carto/ns-edit-locked.edn"
   :cases       lock-cases
   :gen         (gen/elements (vals lock-cases))
   :pred        #(and (int? (:edit-calls %)) (boolean? (:error? %)))
   :num-tests   10
   :mutations   [["unlocked"
                  (fn [{:keys [file-ns request]}]
                    (let [calls (atom [])]
                      ((recording-edit calls) (assoc request :file (temp-source file-ns)))
                      {:edit-calls (count @calls) :error? false}))]]})

;; =============================================================================
;; the self-require guard sees an ns form beneath reader metadata
;; =============================================================================

(defn self-require-outcome
  "Runs `locked-ns-edit!` with the real `ns-form/edit-ns-file!` on a fresh
   file holding `source`. -> {:error? b :unchanged? b}, :unchanged? true when
   the file is byte-identical afterwards."
  [source request]
  (let [f    (java.io.File/createTempFile "ns-edit-guard-meta" ".clj")
        file (.getPath f)]
    (.deleteOnExit f)
    (spit f source)
    (let [result (guard/locked-ns-edit! ns-form/edit-ns-file! (assoc request :file file))]
      {:error?     (contains? result :error)
       :unchanged? (= source (slurp file))})))

(def ^:private self-require-meta-cases
  {:map-meta     ["^{:nextjournal.clerk/visibility {:code :hide}} (ns foo.bar (:require [clojure.string :as str]))\n"
                  {:op :add-require :ns "foo.bar"}]
   :stacked-meta ["^:a ^:b (ns foo.bar)\n" {:op :add-require :ns "foo.bar"}]
   :refer-meta   ["^:a (ns foo.bar)\n" {:op :add-refer :ns "foo.bar" :symbol "f"}]
   :rename-meta  ["^:a (ns foo.bar (:require [a.b :as ab]))\n"
                  {:op :rename-require :ns "a.b" :new-ns "foo.bar"}]
   :other-meta   ["^:a ^:b (ns foo.bar)\n" {:op :add-require :ns "clojure.set"}]})

(deftrifecta self-require-metadata-contract
  hive-carto.cartography.ns-edit-guard-trifecta-test/self-require-outcome
  {:golden-path "test/golden/hive-carto/ns-edit-self-require-metadata.edn"
   :cases       self-require-meta-cases
   :apply?      true
   :gen         (gen/elements (vals self-require-meta-cases))
   :pred        #(and (boolean? (:error? %)) (boolean? (:unchanged? %)))
   :num-tests   10
   :mutations   [["unguarded"
                  (fn [source request]
                    (let [f (java.io.File/createTempFile "ns-edit-guard-meta" ".clj")]
                      (.deleteOnExit f)
                      (spit f source)
                      (let [result (ns-form/edit-ns-file! (assoc request :file (.getPath f)))]
                        {:error?     (contains? result :error)
                         :unchanged? (= source (slurp f))})))]]})
