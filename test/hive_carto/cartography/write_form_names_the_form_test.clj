;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.write-form-names-the-form-test
  "A write or delete addressed by name changes the form that DEFINES the name,
   or nothing.

   An index row carries a line measured in the bytes it was indexed from. When
   the file holds other bytes, that line lands on whatever stands there now,
   and a form that only mentions the name is not the form that was asked for."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-carto.cartography.handlers.refactor-tx :as refactor-tx]
            [hive-carto.cartography.read-heal :as read-heal]
            [hive-carto.cartography.read-model :as read-model]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.tags :as tags]
            [hive-carto.cartography.scope :as scope]
            [hive-carto.cartography.store-breaker :as breaker]
            [hive-carto.cartography.worktree.file-mask :as file-mask]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.ports :as mem]
            [hive-test.fixtures :as fx])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private rel "src/acme/a.clj")
(def ^:private qn "acme.a/target")
(def ^:private new-body "(defn target [x] :mine)")

(def ^:private mentions
  "Line 3 defines `kept`, whose parameter is called `target`."
  "(ns acme.a)\n\n(defn kept [target] (inc target))\n")

(def ^:private defines
  "Line 3 defines `target`."
  "(ns acme.a)\n\n(defn target [x] (inc x))\n\n(defn kept [t] (target t))\n")

;; ---------------------------------------------------------------------------
;; Fixture
;; ---------------------------------------------------------------------------

(defonce ^:private serial (atom 0))

(defn- put! [root path content]
  (let [f (io/file root path)] (io/make-parents f) (spit f content)))

(defn- project
  "A main checkout holding `main-source` and its linked worktree on `feat/x`
   holding `wt-source`, neither under git: only the on-disk shape the scope
   resolvers read. git answers nothing here, so no delta hides a parent row."
  [main-source wt-source]
  (let [root  (.toFile (Files/createTempDirectory "carto-names" (into-array FileAttribute [])))
        main  (io/file root "main")
        wt    (io/file root "wt")
        admin (io/file main ".git" "worktrees" "wt1")
        pid   (str "names-demo-" (swap! serial inc))]
    (put! main ".git/HEAD" "ref: refs/heads/main\n")
    (put! admin "commondir" "../..\n")
    (put! admin "HEAD" "ref: refs/heads/feat/x\n")
    (put! admin "gitdir" (str (.getPath (io/file wt ".git")) "\n"))
    (put! wt ".git" (str "gitdir: " (.getPath admin) "\n"))
    (doseq [[dir source] {main main-source wt wt-source}]
      (put! dir ".hive-project.edn" (pr-str {:project-id pid}))
      (put! dir rel source))
    {:pid pid :wt-scope (str pid "@feat~x")
     :main (.getCanonicalPath main) :wt (.getCanonicalPath wt)}))

(defn- git-project
  "`project` under real git: both checkouts hold `source`, committed."
  [source]
  (let [root (.toFile (Files/createTempDirectory "carto-names-git" (into-array FileAttribute [])))
        main (io/file root "main")
        wt   (io/file root "wt")
        pid  (str "names-git-" (swap! serial inc))]
    (put! main ".hive-project.edn" (pr-str {:project-id pid}))
    (put! main rel source)
    (fx/init-repo! main)
    (fx/git! main "add" ".")
    (fx/git! main "commit" "-q" "-m" "init")
    (fx/git! main "worktree" "add" "-q" "-b" "feat/x" (.getPath wt))
    {:pid pid :wt-scope (str pid "@feat~x")
     :main (.getCanonicalPath main) :wt (.getCanonicalPath wt)}))

(defn- row
  [{:keys [pid main]} form-type qname line]
  {:id         (str pid "-" qname)
   :project-id pid
   :content    (str "(" form-type " " (subs qname (inc (str/index-of qname "/"))) ")")
   :tags       ["carto" "ns:acme.a" (str "qn:" qname)
                (str "name:" (subs qname (inc (str/index-of qname "/"))))
                (str "form:" form-type) "vis:public"
                (str "file:" main "/" rel) (str "line:" line)]})

(defn- hash-row
  "The per-file hash row a scan of main leaves for `source`."
  [{:keys [pid main]} source]
  (let [f (java.io.File/createTempFile "carto-names" ".src")]
    (spit f source)
    {:id         (str pid "-hash")
     :project-id pid
     :content    ""
     :tags       ["carto" tags/perfile-hash-tag (tags/file-path-tag (str main "/" rel))
                  (str "sha:" (scan/file-content-hash (.getPath f)))]}))

(defn- rows-of
  "What a scan of `source` leaves: a row per line starting a definition, and
   the file's hash row."
  [project source]
  (into [(hash-row project source)]
        (keep-indexed (fn [i line]
                        (when-let [[_ head nm] (re-find #"^\((def\w*) (\S+?)\)?(?:\s|$)" line)]
                          (row project head (str "acme.a/" nm) (inc i)))))
        (str/split-lines source)))

(defn- store [rows]
  (reify mem/IMemoryStore
    (connect! [_ _] true)
    (disconnect! [_] true)
    (connected? [_] true)
    (health-check [_] {:ok true})
    (add-entry! [_ entry] (:id entry))
    (get-entry [_ id] (first (filter #(= id (:id %)) rows)))
    (update-entry! [_ _id _updates] nil)
    (delete-entry! [_ _id] nil)
    (query-entries [_ {:keys [tags project-id project-ids]}]
      (let [pids (or (seq project-ids) (when project-id [project-id]))]
        (filterv #(and (or (nil? pids) (some #{(:project-id %)} pids))
                       (every? (set (:tags %)) tags))
                 rows)))
    (search-similar [_ _query _opts] rows)
    (supports-semantic-search? [_] true)
    (cleanup-expired! [_] {:count 0 :deleted-ids []})
    (entries-expiring-soon [_ _days _opts] [])
    (find-duplicate [_ _type _hash _opts] nil)
    (store-status [_] {:status :ok})
    (reset-store! [_] nil)))

(defn- with-rows
  "Run `f` over an index holding `rows`, the background read heal off."
  [rows f]
  (scope/clear-project-dir-cache!)
  (read-model/clear!)
  (resolve/clear-qn-cache!)
  (let [s (store (vec rows))]
    (try
      (binding [breaker/*slots* (atom {})]
        (with-redefs [read-heal/maybe-heal! (fn [& _] nil)]
          (ports/with-ports {:memory/store (fn [_slot] s)} (f))))
      (finally (scope/clear-project-dir-cache!)))))

(defn- body [result] (json/read-str (:text result) :key-fn keyword))

(defn- on-disk [{:keys [main wt]}]
  {:main (slurp (io/file main rel)) :wt (slurp (io/file wt rel))})

(defn- in-main
  "Index `indexed` for a main checkout that holds `source`, run `f` on the
   project, answer [answer main's file after]."
  [indexed source f]
  (let [p (project source source)]
    (with-rows (rows-of p indexed)
      (fn [] (let [res (body (f p))] [res (:main (on-disk p))])))))

;; ---------------------------------------------------------------------------
;; The wrong form is never replaced
;; ---------------------------------------------------------------------------

(def ^:private ways-in
  "Every way a call names `target` and may reach the form on its row's line."
  {"write-form by scope id"
   (fn [{:keys [wt-scope]}] (form-ops/handle-write-form {:qn qn :scope wt-scope :new-body new-body}))
   "write-form by worktree path"
   (fn [{:keys [wt]}] (form-ops/handle-write-form {:qn qn :scope wt :new-body new-body}))
   "write-form with :file"
   (fn [{:keys [wt wt-scope]}]
     (form-ops/handle-write-form {:qn qn :scope wt-scope :file (str wt "/" rel) :new-body new-body}))
   "inline patch"
   (fn [{:keys [wt-scope]}]
     (form-ops/handle-write-form {:qn qn :scope wt-scope :target-line 3 :target-col 21
                                  :new-body "(dec target)"}))
   "inline patch with :file"
   (fn [{:keys [wt wt-scope]}]
     (form-ops/handle-write-form {:qn qn :scope wt-scope :file (str wt "/" rel)
                                  :target-line 3 :target-col 21 :new-body "(dec target)"}))
   "delete-form"
   (fn [{:keys [wt-scope]}] (form-ops/handle-delete-form {:qn qn :scope wt-scope}))
   "refactor-tx write-form"
   (fn [{:keys [wt-scope]}]
     (refactor-tx/handle-refactor-tx {:scope wt-scope :preview? false
                                      :ops [{:op :write-form :qn qn :new-body new-body}]}))
   "refactor-tx delete-form"
   (fn [{:keys [wt-scope]}]
     (refactor-tx/handle-refactor-tx {:scope wt-scope :preview? false
                                      :ops [{:op :delete-form :qn qn}]}))})

(deftest a-form-that-only-mentions-the-name-is-never-replaced
  (doseq [[way call!] ways-in]
    (testing way
      (let [p (project defines mentions)]
        (with-rows (rows-of p defines)
          (fn []
            (let [res (body (call! p))]
              (is (not (true? (:ok res))) (pr-str res))
              (is (some? (:error res)))
              (is (= {:main defines :wt mentions} (on-disk p))))))))))

(deftest the-refusal-names-the-file-the-line-and-what-stands-there
  (let [{:keys [wt wt-scope] :as p} (project defines mentions)]
    (with-rows (rows-of p defines)
      (fn []
        (let [message (:error (body (form-ops/handle-write-form
                                     {:qn qn :scope wt-scope :new-body new-body})))]
          (is (str/includes? message (str wt "/" rel)))
          (is (str/includes? message "line 3"))
          (is (str/includes? message "(defn kept [target]")))))))

(deftest a-stale-row-of-main-replaces-nothing-in-main
  (let [[res after] (in-main defines mentions
                             (fn [{:keys [pid]}]
                               (form-ops/handle-write-form {:qn qn :scope pid :new-body new-body})))]
    (is (not (:ok res)) (pr-str res))
    (is (= mentions after))))

(deftest read-form-never-answers-another-form-under-the-asked-name
  (let [{:keys [wt-scope] :as p} (project defines mentions)]
    (with-rows (rows-of p defines)
      (fn []
        (let [res (body (form-ops/handle-read-form {:qn qn :scope wt-scope}))]
          (is (nil? (:content res)))
          (is (some? (:error res))))))))

(deftest a-commit-in-main-inside-the-delta-cache-replaces-nothing
  (let [{:keys [main wt wt-scope] :as p} (git-project mentions)]
    (is (= {:changed [] :untracked []} (file-mask/cached-delta main wt)) "the cache is primed")
    (put! main rel defines)
    (fx/git! (io/file main) "commit" "-q" "-a" "-m" "main moves")
    (is (= [] (:changed (file-mask/cached-delta main wt))) "and still answers the old delta")
    (with-rows (rows-of p defines)
      (fn []
        (let [res (body (form-ops/handle-write-form {:qn qn :scope wt-scope :new-body new-body}))]
          (is (not (:ok res)) (pr-str res))
          (is (= {:main defines :wt mentions} (on-disk p))))))))

(deftest an-uncommitted-edit-in-main-replaces-nothing
  (let [{:keys [main wt-scope] :as p} (git-project mentions)]
    (put! main rel defines)
    (with-rows (rows-of p defines)
      (fn []
        (let [res (body (form-ops/handle-write-form {:qn qn :scope wt-scope :new-body new-body}))]
          (is (not (:ok res)) (pr-str res))
          (is (= {:main defines :wt mentions} (on-disk p))))))))

;; ---------------------------------------------------------------------------
;; Names that are not the second element of a top-level list
;; ---------------------------------------------------------------------------

(defn- write-in-main
  "Write `text` under `qname` in a main checkout holding `source`, whose index
   (rows of `source` plus `extra`, [form-type qn line]) is `indexed`'s."
  ([source extra qname text] (write-in-main source source extra qname text))
  ([indexed source extra qname text]
   (let [p (project source source)]
     (with-rows (into (rows-of p indexed) (map (fn [[t q l]] (row p t q l))) extra)
       (fn []
         (let [res (body (form-ops/handle-write-form {:qn qname :scope (:pid p) :new-body text}))]
           [(boolean (:ok res)) (:main (on-disk p)) res]))))))

(def ^:private protocol-source
  "(ns acme.a)\n\n(defprotocol Shape\n  (area [this] \"doc\")\n  (edge [this n]))\n")

(deftest a-protocol-method-is-written-in-place
  (let [extra [["defn" "acme.a/area" 4]]]
    (is (= [true (str/replace protocol-source "(area [this] \"doc\")" "(area [this u] \"new\")")]
           (take 2 (write-in-main protocol-source extra "acme.a/area" "(area [this u] \"new\")"))))
    (testing "one method takes one form"
      (is (= [false protocol-source]
             (take 2 (write-in-main protocol-source extra "acme.a/area" "(area [this]) (more [this])")))))))

(def ^:private record-source
  "(ns acme.a)\n\n(defrecord Box [w])\n\n(deftype Dot [x])\n")

(deftest a-generated-constructor-names-its-record-or-type
  (let [extra [["defn" "acme.a/->Box" 3] ["defn" "acme.a/map->Box" 3] ["defn" "acme.a/->Dot" 5]]]
    (doseq [[qname old new] [["acme.a/->Box" "(defrecord Box [w])" "(defrecord Box [w h])"]
                             ["acme.a/map->Box" "(defrecord Box [w])" "(defrecord Box [w h])"]
                             ["acme.a/->Dot" "(deftype Dot [x])" "(deftype Dot [x y])"]]]
      (testing qname
        (is (= [true (str/replace record-source old new)]
               (take 2 (write-in-main record-source extra qname new))))))
    (testing "a body that drops the record is refused"
      (is (= [false record-source]
             (take 2 (write-in-main record-source extra "acme.a/->Box" "(defn ->Box [w] w)")))))
    (testing "a deftype generates no map-> constructor"
      (is (= [false record-source]
             (take 2 (write-in-main record-source [["defn" "acme.a/map->Dot" 5]]
                                    "acme.a/map->Dot" "(deftype Dot [x y])")))))))

(def ^:private multi-source
  "(ns acme.a)\n\n(defmulti calc :kind)\n\n(defmethod calc :a [m] m)\n\n(defmethod calc :b [m] m)\n")

(deftest a-defmethod-is-its-dispatch-value-too
  (is (= [true (str/replace multi-source "(defmethod calc :b [m] m)" "(defmethod calc :b [m] 2)")]
         (take 2 (write-in-main multi-source [["defmethod" "acme.a/calc::b" 7]]
                                "acme.a/calc::b" "(defmethod calc :b [m] 2)"))))
  (testing "a dispatch value that is gone never lands on another method"
    (is (= [false multi-source]
           (take 2 (write-in-main multi-source [["defmethod" "acme.a/calc::c" 7]]
                                  "acme.a/calc::c" "(defmethod calc :c [m] 2)")))))
  (testing "the multimethod's own name never lands on its one remaining method"
    (let [left "(ns acme.a)\n\n(defmethod calc :a [m] m)\n"]
      (is (= [false left]
             (take 2 (write-in-main "(ns acme.a)\n\n(defmulti calc :kind)\n" left []
                                    "acme.a/calc" "(defmulti calc :other)")))))))

(deftest metadata-hints-and-def-macros-keep-their-name
  (doseq [form ["(defn ^{:private true :doc \"d\"} target ^long [^long x] x)"
                "(defn ^:private ^String target [x] x)"
                "(def ^:dynamic target 1)"
                "(defonce target 1)"
                "(defthing target 1 2)"]]
    (testing form
      (let [source (str "(ns acme.a)\n\n" form "\n")]
        (is (= [true (str "(ns acme.a)\n\n" new-body "\n")]
               (take 2 (write-in-main source [["defn" qn 3]] qn new-body))))))))

(deftest a-form-whose-name-is-unknown-is-written-only-while-row-and-file-agree
  (doseq [form ["(>defn target [x] x)" "(extend-type target Object (f [x] x))"]]
    (testing form
      (let [source  (str "(ns acme.a)\n\n" form "\n")
            drifted (str source "\n(def later 1)\n")]
        (is (= [true (str "(ns acme.a)\n\n" new-body "\n")]
               (take 2 (write-in-main source [["defn" qn 3]] qn new-body)))
            "the row was indexed from these bytes")
        (let [[ok? after res] (write-in-main source drifted [["defn" qn 3]] qn new-body)]
          (is (false? ok?))
          (is (= drifted after) "the file holds other bytes")
          (is (str/includes? (str (:error res)) "line 3"))))))
  (testing "the hash is current and the row's line is not"
    (let [added (str "(ns acme.a)\n\n(>defn added [x] x)\n\n(>defn target [x] x)\n")]
      (is (= [false added]
             (take 2 (write-in-main added [["defn" qn 3]] qn new-body)))))))

(deftest a-nested-definition-is-written-without-its-wrapper
  (doseq [wrapper ["(do (defn target [x] x) (defn kept [] 1))"
                   "(let [k 1] (defn target [x] x))"
                   "(comment (defn target [x] x) (kept))"
                   "#?(:clj (defn target [x] x))"]]
    (testing wrapper
      (let [source (str "(ns acme.a)\n\n" wrapper "\n")
            extra  [["defn" qn 3]]]
        (is (= [true (str/replace source "(defn target [x] x)" new-body)]
               (take 2 (write-in-main source extra qn new-body))))
        (testing "one form takes one form"
          (is (= [false source]
                 (take 2 (write-in-main source extra qn (str new-body " (def more 1)"))))))
        (testing "and is not deleted with it"
          (doseq [file? [false true]]
            (let [p (project source source)]
              (with-rows (into (rows-of p source) (map (fn [[t q l]] (row p t q l))) extra)
                (fn []
                  (let [res (body (form-ops/handle-delete-form
                                   (cond-> {:qn qn :scope (:pid p)}
                                     file? (assoc :file (str (:main p) "/" rel)))))]
                    (is (not (:ok res)) (pr-str res))
                    (is (= source (:main (on-disk p))))))))))))))

(deftest a-method-body-in-extend-type-is-not-the-protocol-method
  (let [source "(ns acme.a)\n\n(extend-type String\n  Shape\n  (area [s] 1))\n"]
    (testing "a row of the protocol method, stale here, replaces nothing"
      (is (= [false source]
             (take 2 (write-in-main protocol-source source [["defn" "acme.a/area" 5]]
                                    "acme.a/area" "(area [this])")))))))

(deftest the-second-form-of-a-line-is-the-one-written
  (let [source "(ns acme.a)\n\n(defn kept [] 1) (defn target [x] x)\n"]
    (is (= [true (str/replace source "(defn target [x] x)" new-body)]
           (take 2 (write-in-main source [["defn" qn 3]] qn new-body))))))

;; ---------------------------------------------------------------------------
;; Property
;; ---------------------------------------------------------------------------

(def ^:private names ["target" "kept" "other"])

(def ^:private gen-form
  "[name text]: a definition whose parameter, body or docstring may mention
   any of `names`."
  (gen/let [nm   (gen/elements names)
            word (gen/elements names)
            text (gen/elements ["(defn %s [%s] 1)" "(defn %s [x] (%s x))" "(def %s %s)"
                                "(defn ^:private %s [%s] 1)" "(defn %s \"%s\" [] 1)"
                                "(defn %s\n  [%s]\n  1)"])]
    [nm (format text nm word)]))

(def ^:private gen-forms
  "Definitions with distinct names, in any order."
  (gen/fmap (fn [forms] (vec (vals (reduce (fn [m f] (assoc m (first f) f)) (array-map) forms))))
            (gen/vector gen-form 0 5)))

(defn- render-source [forms gap]
  (str "(ns acme.a)\n" (apply str (repeat gap "\n")) (str/join "\n" (map second forms)) "\n"))

(defspec a-write-changes-only-the-form-that-defines-the-name 60
  (prop/for-all [main-forms gen-forms
                 wt-forms   gen-forms
                 [gap-main gap-wt] (gen/tuple (gen/choose 0 3) (gen/choose 0 3))
                 asked      (gen/elements names)]
    (let [main-source (render-source main-forms gap-main)
          wt-source   (render-source wt-forms gap-wt)
          written     (format "(defn %s [] :written)" asked)
          {:keys [wt-scope] :as p} (project main-source wt-source)
          expected    (render-source (mapv #(if (= asked (first %)) [asked written] %) wt-forms) gap-wt)]
      (with-rows (rows-of p main-source)
        (fn []
          (let [ok?   (:ok (body (form-ops/handle-write-form
                                  {:qn (str "acme.a/" asked) :scope wt-scope :new-body written})))
                after (on-disk p)]
            (and (= main-source (:main after))
                 (= (:wt after) (if ok? expected wt-source))
                 (or (not ok?) (some #(= asked (first %)) wt-forms)))))))))
