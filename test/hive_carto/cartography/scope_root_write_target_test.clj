(ns hive-carto.cartography.scope-root-write-target-test
  "A qn-addressed mutation under an absolute-path scope writes only inside
   that scope's root. Two checkouts declaring the same project-id hold the
   same ns and qn; the index (injected through the :memory/store port) holds
   ONE row for the qn, naming checkout A. Writing via either scope must
   change exactly that scope's file, and a scope whose copy is missing is
   refused with nothing written. The :file/write event runs through the
   registered carto chain, so the carto-resolve re-resolution is exercised."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.artisan.carto.apply.interceptors :as interceptors]
            [hive-carto.carto-editing.events :as events]
            [hive-carto.cartography.config :as cfg]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.ports :as mem])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private pid "qnscope-demo")
(def ^:private qn "demo.core/greet")
(def ^:private rel "src/demo/core.clj")
(def ^:private source "(ns demo.core)\n\n(defn greet [x] (str \"hello \" x))\n")
(def ^:private new-body "(defn greet [x] (str \"hi \" x))")

(use-fixtures :once
  (fn [t]
    (events/register-events!)
    (interceptors/register-interceptors!)
    (t)))

(defn- checkout!
  "A plain checkout under `parent` declaring `pid` and holding `rel`."
  [^java.io.File parent name]
  (let [dir (io/file parent name)]
    (io/make-parents (io/file dir rel))
    (spit (io/file dir ".hive-project.edn") (pr-str {:project-id pid}))
    (spit (io/file dir rel) source)
    (.getCanonicalPath dir)))

(defn- fixture []
  (let [root (.toFile (Files/createTempDirectory "carto-qn-scope" (into-array FileAttribute [])))]
    {:a (checkout! root "a") :b (checkout! root "b")}))

(defn- index-store
  "A :carto store answering every lookup of `qn` with one row whose `file:`
   names checkout `a`; every other query answers []."
  [a]
  (reify mem/IMemoryStore
    (get-entry [_ _id] nil)
    (query-entries [_ {:keys [tags]}]
      (if (some #{(str "qn:" qn)} tags)
        [{:id         "entry-greet"
          :project-id pid
          :type       "snippet"
          :content    "(defn greet [x] (str \"hello \" x))"
          :tags       ["carto" (str "qn:" qn) (str "file:" a "/" rel) "ns:demo.core"]}]
        []))))

(defn- body [result] (json/read-str (:text result) :key-fn keyword))

(defn- written? [dir] (str/includes? (slurp (io/file dir rel)) "\"hi \""))

(deftest scope-write-root-bounds-an-absolute-scope
  (let [{:keys [a b]} (fixture)]
    (is (= a (cfg/scope-write-root a)))
    (is (= a (cfg/scope-write-root (str a "/src"))))
    (is (nil? (cfg/scope-write-root pid)) "a bare project-id bounds nothing")
    (is (nil? (cfg/worktree-write-refusal a (str a "/" rel) "write-form")))
    (is (str/includes? (str (cfg/worktree-write-refusal b (str a "/" rel) "write-form"))
                       "refused (data-safety)"))
    (is (= (str b "/" rel) (cfg/rebase-into-scope-root b (str a "/" rel))))))

(deftest write-form-by-qn-writes-only-the-scopes-checkout
  (let [{:keys [a b]} (fixture)]
    (ports/with-ports {:memory/store (fn [_slot] (index-store a))}
      (testing "via scope b: b changes, a does not"
        (let [res (body (form-ops/handle-write-form {:qn qn :scope b :new-body new-body}))]
          (is (true? (:ok res)) (pr-str res))
          (is (= (str b "/" rel) (:file res)) "the result names the absolute path written")
          (is (written? b))
          (is (= source (slurp (io/file a rel))))))
      (testing "via scope a: a changes"
        (let [res (body (form-ops/handle-write-form {:qn qn :scope a :new-body new-body}))]
          (is (true? (:ok res)) (pr-str res))
          (is (= (str a "/" rel) (:file res)))
          (is (written? a)))))))

(deftest delete-form-by-qn-deletes-only-in-the-scopes-checkout
  (let [{:keys [a b]} (fixture)]
    (ports/with-ports {:memory/store (fn [_slot] (index-store a))}
      (let [res (body (form-ops/handle-delete-form {:qn qn :scope b}))]
        (is (true? (:ok res)) (pr-str res))
        (is (= (str b "/" rel) (:file res)))
        (is (not (str/includes? (slurp (io/file b rel)) "greet")))
        (is (= source (slurp (io/file a rel))))))))

(deftest a-scope-without-its-own-copy-is-refused
  (let [{:keys [a b]} (fixture)]
    (io/delete-file (io/file b rel))
    (ports/with-ports {:memory/store (fn [_slot] (index-store a))}
      (testing "write-form"
        (let [res (body (form-ops/handle-write-form {:qn qn :scope b :new-body new-body}))]
          (is (str/includes? (str (:error res)) "refused (data-safety)") (pr-str res))
          (is (= source (slurp (io/file a rel))) "the other checkout is untouched")))
      (testing "delete-form"
        (let [res (body (form-ops/handle-delete-form {:qn qn :scope b}))]
          (is (str/includes? (str (:error res)) "refused (data-safety)") (pr-str res))
          (is (= source (slurp (io/file a rel)))))))))

(deftest the-file-write-event-never-redirects-a-callers-path
  (let [{:keys [a b]} (fixture)
        before (:before (interceptors/carto-resolve-interceptor))
        ctx    (fn [path]
                 {:coeffects {:event [:file/write {:path    path
                                                   :fn-name qn
                                                   :scope   pid
                                                   :content "x"}]}})]
    (ports/with-ports {:memory/store (fn [_slot] (index-store a))}
      (testing "the index answers checkout a; a :path in b is kept"
        (is (nil? (get-in (before (ctx (str b "/" rel))) [:coeffects :carto-resolved]))))
      (testing "a :path that agrees with the index still carries the resolution"
        (is (= (str a "/" rel)
               (get-in (before (ctx (str a "/" rel))) [:coeffects :carto-resolved :file])))))))
