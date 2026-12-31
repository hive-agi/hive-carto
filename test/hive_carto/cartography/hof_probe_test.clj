(ns hive-carto.cartography.hof-probe-test
  "CARTO-HOF-PROBE: what carto can address, read and
   edit in a higher-order function, and in the anonymous fns inside one.

   Findings pinned by the golden `test/golden/cartography/hof-probe.edn`:

   - A top-level HOF (`compose2` returns a fn, `apply-twice` takes one) is an
     ordinary `defn`: it has a qn, `read-form` and `write-form` by qn behave
     exactly as for `plain`.
   - An anonymous fn (returned, argument, or the `#(...)` literal) has NO qn.
     A qn spelled for it is refused. It IS reachable three other ways: a
     structural address (`@3.3.1~hash`, from `addressable-syntax`) for
     `read-form` and `write-form`, a `:file` + `:target-line` + `:target-col`
     coordinate for `write-form`, and `structural-search` for discovery.
   - Every write in the golden is a PREVIEW; the file on disk is
     byte-identical after.

   Each case writes its own fixture to a temp file; the golden carries no
   path."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.handlers.common :as hc]
            [hive-carto.cartography.handlers.form-ops :as fo]
            [hive-carto.cartography.handlers.structural :as hs]
            [hive-shape.parse.address :as address]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private fixture-source
  (str "(ns hof.fixture)\n\n"
       "(defn compose2 [f g]\n  (fn [x] (f (g x))))\n\n"
       "(defn apply-twice [f x]\n  (f (f x)))\n\n"
       "(defn use-hof [xs]\n  (map (fn [y] (inc y)) xs))\n\n"
       "(defn use-lit [xs]\n  (mapv #(* 2 %) xs))\n\n"
       "(defn plain [x] (inc x))\n"))

(defn- temp-clj-file
  [content]
  (let [f (doto (java.io.File/createTempFile "hof-probe-" ".clj")
            .deleteOnExit)]
    (spit f content)
    (.getAbsolutePath f)))

(defn- address-of
  "Structural address of the node whose source text is exactly `body`."
  [file body]
  (some #(when (= body (:body-str %))
           (-> % :address :syntax address/structural-id))
        (address/addressable-syntax file fixture-source)))

(defn- decode
  "A handler answer as a map: map results pass; text is parsed as JSON
   (structural-search) or EDN (read-form and write-form print a map)."
  [result]
  (let [text (:text result)]
    (if (string? text)
      (try (json/read-str text :key-fn keyword)
           (catch Exception _
             (try (let [v (edn/read-string text)]
                    (if (map? v) v {:text text}))
                  (catch Exception _ {:text text}))))
      result)))

(def ^:private kept-keys
  [:ok :mode :type :qn :content :line :col :end-line :end-col :address
   :requested-address :preview? :new-content :old-form-str :new-form-str
   :sub-form? :count :old-sub-str :new-sub-str])

(defn- observe
  "The part of a handler answer the probe pins. A refusal keeps only the fact
   of refusal and whether its message names the missing address. The address
   hash and the temp path are not pinned: the hash is content-derived and the
   golden stays stable, the path is not."
  [result]
  (let [m    (decode result)
        kept (dissoc (select-keys m kept-keys) :address :requested-address)]
    (if (seq kept)
      kept
      {:refused true
       :explains-address? (boolean
                           (some-> (or (:error m) (:text m) (pr-str m))
                                   str/lower-case
                                   (str/includes? "address")))})))

(defn- run-case
  "Run one probe case against a fresh fixture; the answer is the observed
   shape plus whether the file survived byte-identical."
  [case-key]
  (let [file (temp-clj-file fixture-source)
        ret  (address-of file "(fn [x] (f (g x)))")
        arg  (address-of file "(fn [y] (inc y))")
        lit  (address-of file "#(* 2 %)")
        run  (fn [thunk] (with-redefs [hc/try-resolve (constantly nil)]
                           (observe (thunk))))
        obs  (case case-key
               :read-hof-qn
               (run #(fo/handle-read-form {:qn "hof.fixture/compose2" :file file}))
               :read-hof-arg-qn
               (run #(fo/handle-read-form {:qn "hof.fixture/apply-twice" :file file}))
               :read-plain-qn
               (run #(fo/handle-read-form {:qn "hof.fixture/plain" :file file}))
               :read-anon-qn
               (run #(fo/handle-read-form {:qn "hof.fixture/compose2/fn" :file file}))
               :read-returned-fn-address
               (run #(fo/handle-read-form {:address ret :file file}))
               :read-argument-fn-address
               (run #(fo/handle-read-form {:address arg :file file}))
               :read-reader-literal-address
               (run #(fo/handle-read-form {:address lit :file file}))
               :preview-returned-fn-address
               (run #(fo/handle-write-form {:address ret :file file :preview? true
                                            :new-body "(fn [x] (g (f x)))"}))
               :preview-argument-fn-address
               (run #(fo/handle-write-form {:address arg :file file :preview? true
                                            :new-body "(fn [y] (dec y))"}))
               :preview-reader-literal-address
               (run #(fo/handle-write-form {:address lit :file file :preview? true
                                            :new-body "#(* 3 %)"}))
               :preview-returned-fn-coordinate
               (run #(fo/handle-write-form {:file file :target-line 4 :target-col 3
                                            :preview? true
                                            :new-body "(fn [x] (g (f x)))"}))
               :preview-hof-qn
               (run #(fo/handle-write-form {:qn "hof.fixture/compose2" :file file
                                            :preview? true
                                            :new-body "(defn compose2 [f g] (comp f g))"}))
               :preview-plain-qn
               (run #(fo/handle-write-form {:qn "hof.fixture/plain" :file file
                                            :preview? true
                                            :new-body "(defn plain [x] (dec x))"}))
               :search-fn-pattern
               (let [m (decode (hs/handle-structural-search
                                {:pattern "(fn [?x] ?body)" :paths [file]}))]
                 {:count (:count m)
                  :hits (mapv #(select-keys % [:line :col :match-str]) (:matches m))})
               :search-reader-literal
               (let [m (decode (hs/handle-structural-search
                                {:pattern "#(* 2 %)" :paths [file]}))]
                 {:count (:count m)
                  :hits (mapv #(select-keys % [:line :col :match-str]) (:matches m))}))]
    {:case case-key
     :observed obs
     :file-unchanged? (= fixture-source (slurp file))}))

(def ^:private case-keys
  [:read-hof-qn :read-hof-arg-qn :read-plain-qn :read-anon-qn
   :read-returned-fn-address :read-argument-fn-address
   :read-reader-literal-address
   :preview-returned-fn-address :preview-argument-fn-address
   :preview-reader-literal-address :preview-returned-fn-coordinate
   :preview-hof-qn :preview-plain-qn
   :search-fn-pattern :search-reader-literal])

(deftrifecta hof-probe
  hive-carto.cartography.hof-probe-test/run-case
  {:golden-path "test/golden/cartography/hof-probe.edn"
   :cases (into {} (map (fn [k] [k k])) case-keys)
   :gen (gen/elements case-keys)
   :pred #(and (map? %) (true? (:file-unchanged? %)))
   :num-tests 30
   :mutations [["constant-empty" (fn [_] {})]
               ["pretends-file-changed"
                (fn [k] {:case k :observed {} :file-unchanged? false})]]})

(deftest hof-is-a-defn-and-anonymous-fns-are-not-qn-addressable
  (let [plain (run-case :read-plain-qn)
        hof   (run-case :read-hof-qn)
        anon  (run-case :read-anon-qn)]
    (testing "a top-level HOF reads exactly like a plain defn"
      (is (= :defn (-> hof :observed :type) (-> plain :observed :type)))
      (is (= :single-file (-> hof :observed :mode) (-> plain :observed :mode))))
    (testing "the fn inside it has no qn of its own"
      (is (:refused (:observed anon)) (pr-str anon)))
    (testing "but it is reachable by structural address and by coordinate"
      (is (= "(fn [x] (f (g x)))"
             (-> (run-case :read-returned-fn-address) :observed :content)))
      (is (= "(fn [y] (inc y))"
             (-> (run-case :read-argument-fn-address) :observed :content)))
      (is (= "#(* 2 %)"
             (-> (run-case :read-reader-literal-address) :observed :content)))
      (is (true? (-> (run-case :preview-returned-fn-coordinate)
                     :observed :sub-form?))))))

(deftest anonymous-fn-edit-touches-only-the-fn
  (let [file (temp-clj-file fixture-source)
        arg  (address-of file "(fn [y] (inc y))")
        out  (with-redefs [hc/try-resolve (constantly nil)]
               (decode (fo/handle-write-form
                        {:address arg :file file :new-body "(fn [y] (dec y))"})))]
    (is (true? (:ok out)) (pr-str out))
    (is (= (str/replace fixture-source "(fn [y] (inc y))" "(fn [y] (dec y))")
           (slurp file)))))
