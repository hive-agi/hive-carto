(ns hive-carto.cartography.write-scope-trifecta-test
  "A write command with an absolute :file and no scope takes the scope of
   the file's project root: the nearest ancestor holding deps.edn,
   .hive-project.edn or .git. The marker probe is a stub over a fixed tree."
  (:require [clojure.data.json :as json]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.tools :as tools]
            [hive-carto.cartography.write-scope :as ws]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private tree
  "Stub filesystem: the marker entries that exist."
  #{["/ws" ".hive-project.edn"]
    ["/ws/repo" ".git"]
    ["/ws/repo/sub" "deps.edn"]
    ["/lone" "deps.edn"]})

(defn- stub-marker? [dir marker] (contains? tree [dir marker]))

(def ^:private root-cases
  {:nested-deps   [stub-marker? "/ws/repo/sub/src/a.clj"]
   :git-root      [stub-marker? "/ws/repo/src/b.go"]
   :workspace     [stub-marker? "/ws/notes/c.md"]
   :lone          [stub-marker? "/lone/src/d.clj"]
   :no-marker     [stub-marker? "/elsewhere/e.clj"]
   :relative      [stub-marker? "src/a.clj"]
   :blank         [stub-marker? ""]
   :non-string    [stub-marker? nil]})

(deftrifecta nearest-root-contract
  hive-carto.cartography.write-scope/nearest-root
  {:golden-path "test/golden/hive-carto/write-scope-nearest-root.edn"
   :cases       root-cases
   :apply?      true
   :gen         (gen/fmap (fn [segs] [stub-marker? (apply str (map #(str "/" %) segs))])
                          (gen/vector (gen/elements ["ws" "repo" "sub" "src" "lone" "x"]) 0 5))
   :pred        #(or (nil? %) (string? %))
   :mutations   [["farthest-root"
                  (fn [marker? path]
                    (when (and (string? path) (.startsWith ^String path "/"))
                      (->> (iterate #(when % (.getParent (java.io.File. ^String %)))
                                    (.getParent (java.io.File. ^String path)))
                           (take-while some?)
                           (filter (fn [d] (some #(marker? d %) ws/root-markers)))
                           last)))]
                 ["clojure-markers-only"
                  (fn [marker? path]
                    (when (and (string? path) (.startsWith ^String path "/"))
                      (->> (iterate #(when % (.getParent (java.io.File. ^String %)))
                                    (.getParent (java.io.File. ^String path)))
                           (take-while some?)
                           (some (fn [d] (when (marker? d "deps.edn") d))))))]]})

(defn- stub-root-of [f] (ws/nearest-root stub-marker? f))

(deftrifecta with-file-scope-contract
  hive-carto.cartography.write-scope/with-file-scope
  {:golden-path "test/golden/hive-carto/write-scope-with-file-scope.edn"
   :cases       {:file        [stub-root-of {:file "/ws/repo/sub/src/a.clj"}]
                 :file-path   [stub-root-of {:file-path "/lone/src/d.clj"}]
                 :no-root     [stub-root-of {:file "/elsewhere/e.clj"}]
                 :relative    [stub-root-of {:file "src/a.clj"}]
                 :no-file     [stub-root-of {:qn "a/b"}]}
   :apply?      true
   :gen         (gen/fmap (fn [f] [stub-root-of {:file f}])
                          (gen/elements ["/ws/repo/sub/x.clj" "/lone/y.clj" "/z.clj" "rel.clj"]))
   :pred        map?
   :mutations   [["never-derives" (fn [_ p] p)]
                 ["file-key-only" (fn [root-of p]
                                    (if-let [r (some-> (:file p) root-of)]
                                      (assoc p :scope r)
                                      p))]]})

;; =============================================================================
;; Through the dispatcher: no scope + absolute file no longer refuses
;; =============================================================================

(defn- temp-project []
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                      "write-scope" (make-array java.nio.file.attribute.FileAttribute 0)))
        src (java.io.File. dir "src/demo/core.clj")]
    (spit (java.io.File. dir "deps.edn") "{}\n")
    (.mkdirs (.getParentFile src))
    (spit src "(ns demo.core)\n\n(defn f [x]\n  (+ x 1))\n")
    (.getPath src)))

(defn write-form-refusal
  "Dispatches a previewed write-form with NO scope against `file-kind`
   (:absolute or :relative). -> true when the dispatcher refused for
   missing scope."
  [file-kind]
  (let [abs  (temp-project)
        file (if (= :absolute file-kind) abs "src/demo/core.clj")
        out  (tools/handle-codebase-map {:command "write-form" :file file
                                         :qn "demo.core/f"
                                         :new-body "(defn f [x] (+ x 2))"
                                         :preview? true})
        body (json/read-str (:text out) :key-fn keyword)]
    (boolean (some-> (:error body) (.contains "without an explicit scope")))))

(deftrifecta write-form-file-scope-contract
  hive-carto.cartography.write-scope-trifecta-test/write-form-refusal
  {:golden-path "test/golden/hive-carto/write-form-file-scope.edn"
   :cases       {:absolute :absolute :relative :relative}
   :gen         (gen/elements [:absolute :relative])
   :pred        boolean?
   :num-tests   4
   :mutations   [["refuses-every-unscoped-write" (fn [_] true)]]})
