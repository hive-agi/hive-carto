;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.move-namespace-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-carto.carto-editing.move-namespace :as move-ns]
            [hive-carto.cartography.tools :as tools]
            [hive-carto.cartography.handlers.core :as core]
            [hive-shape.fs.ops :as file-ops]
            [hive-carto.carto-editing.events :as events]))

(defn- temp-project []
  (.toFile (java.nio.file.Files/createTempDirectory "move-namespace-test" (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- rm-rf! [^java.io.File f]
  (when (.exists f)
    (doseq [child (reverse (file-seq f))]
      (.delete child))))

(clojure.test/use-fixtures
  :once
  (fn [f]
    (events/register-events!)
    (f)))

(defn- write-file! [root rel body]
  (let [f (io/file root rel)]
    (io/make-parents f)
    (spit f body)
    (.getAbsolutePath f)))

(defn- seed-project! [root]
  (write-file! root "deps.edn" "{:paths [\"src\" \"test\"]}\n")
  {:source (write-file!
            root "src/app/old.clj"
            (str "(ns app.old\n"
                 "  (:require [clojure.string :as str]))\n\n"
                 "(defn f [x]\n"
                 "  (str/upper-case x))\n\n"
                 "(defn g [] app.old/f)\n"))
   :caller (write-file!
            root "src/app/caller.clj"
            (str "(ns app.caller\n"
                 "  (:require [app.old :as old]))\n\n"
                 "(defn call [x]\n"
                 "  [(old/f x) app.old/f])\n"))})

(deftest rewrite-moved-source-renames-ns-and-qualified-symbols
  (let [source "(ns app.old)\n\n(defn g [] app.old/f)\n"
        result (move-ns/rewrite-moved-source source "app.old" "app.new")]
    (is (:changed? result))
    (is (str/includes? (:source result) "(ns app.new)"))
    (is (str/includes? (:source result) "app.new/f"))))

(deftest move-namespace-applies-file-move-and-reference-rewrites
  (let [root (temp-project)]
    (try
      (let [{:keys [source caller]} (seed-project! root)
            result (move-ns/move-namespace
                    {:source-ns "app.old"
                     :target-ns "app.new"
                     :project-dir (.getAbsolutePath root)})
            target (io/file root "src/app/new.clj")
            caller-body (slurp caller)
            target-body (slurp target)]
        (is (:ok result))
        (is (not (.exists (io/file source))))
        (is (.exists target))
        (is (str/includes? target-body "(ns app.new"))
        (is (str/includes? target-body "app.new/f"))
        (is (str/includes? caller-body "[app.new :as old]"))
        (is (not (str/includes? caller-body "app.old/f")))
        (is (str/includes? caller-body "app.new/f")))
      (finally
        (rm-rf! root)))))

(deftest mcp-command-dispatches-move-namespace-preview
  (let [root (temp-project)]
    (try
      (let [{:keys [source]} (seed-project! root)
            response (tools/handle-codebase-map
                      {:command "carto move namespace"
                       :directory (.getAbsolutePath root)
                       :source-ns "app.old"
                       :target-ns "app.new"
                       :preview? true})
            text (:text response)]
        (is (= "text" (:type response)))
        (is (str/includes? text "\"command\":\"move-namespace\""))
        (is (str/includes? text "\"preview?\":true"))
        (is (.exists (io/file source))))
      (finally
        (rm-rf! root)))))

(deftest mcp-preview-syncs-before-planning
  (let [root  (temp-project)
        calls (atom [])]
    (try
      (seed-project! root)
      (with-redefs [core/handle-sync (fn [params]
                                       (swap! calls conj params)
                                       {:type "text" :text "{}"})]
        (let [response (tools/handle-codebase-map
                        {:command "carto move namespace"
                         :directory (.getAbsolutePath root)
                         :source-ns "app.old"
                         :target-ns "app.new"
                         :preview? true})]
          (is (= "text" (:type response)))
          (is (= 1 (count @calls)))
          (is (not (contains? (first @calls) :paths)))))
      (finally
        (rm-rf! root)))))

(deftest mcp-apply-syncs-changed-paths-after-write
  (let [root  (temp-project)
        calls (atom [])]
    (try
      (let [{:keys [source caller]} (seed-project! root)
            target (.getAbsolutePath (io/file root "src/app/new.clj"))]
        (with-redefs [core/handle-sync (fn [params]
                                         (swap! calls conj params)
                                         {:type "text" :text "{}"})]
          (let [response (tools/handle-codebase-map
                          {:command "carto move namespace"
                           :directory (.getAbsolutePath root)
                           :source-ns "app.old"
                           :target-ns "app.new"})
                post-sync (second @calls)]
            (is (= "text" (:type response)))
            (is (= 2 (count @calls)))
            (is (= #{source caller target} (set (:paths post-sync)))))))
      (finally
        (rm-rf! root)))))

(deftest move-namespace-uses-injected-filesystem-port
  (let [calls (atom [])
        files (atom {"/p/src/app/old.clj"
                     (str "(ns app.old)\n\n"
                          "(defn f [] :ok)\n")
                     "/p/src/app/caller.clj"
                     (str "(ns app.caller\n"
                          "  (:require [app.old :as old]))\n\n"
                          "(defn call [] app.old/f)\n")})
        dirs  #{"/p/src" "/p/src/app"}
        fs    (reify move-ns/NamespaceMoveFilesystem
                (fs-exists? [_ path]
                  (or (contains? @files path) (contains? dirs path)))
                (fs-directory? [_ path]
                  (contains? dirs path))
                (fs-regular-file? [_ path]
                  (contains? @files path))
                (fs-absolute? [_ path]
                  (str/starts-with? path "/"))
                (fs-absolute-path [_ path]
                  path)
                (fs-children [_ path]
                  (case path
                    "/p/src" ["/p/src/app"]
                    "/p/src/app" ["/p/src/app/old.clj" "/p/src/app/caller.clj"]
                    []))
                (fs-read [_ path]
                  (swap! calls conj [:read path])
                  (get @files path))
                (fs-write! [_ path source]
                  (swap! calls conj [:write path])
                  (swap! files assoc path source)
                  true)
                (fs-delete! [_ path]
                  (swap! calls conj [:delete path])
                  (swap! files dissoc path)
                  true)
                (fs-make-parents! [_ path]
                  (swap! calls conj [:parents path])
                  true))]
    (with-redefs [file-ops/resolve-ns-to-file (fn [_ _] "/p/src/app/old.clj")
                  file-ops/discover-source-roots (fn [_] ["src"])]
      (let [result (move-ns/move-namespace
                    {:source-ns "app.old"
                     :target-ns "app.deep.new"
                     :project-dir "/p"
                     :filesystem fs})]
        (is (:ok result))
        (is (contains? @files "/p/src/app/deep/new.clj"))
        (is (not (contains? @files "/p/src/app/old.clj")))
        (is (some #{[:parents "/p/src/app/deep/new.clj"]} @calls))
        (is (some #{[:delete "/p/src/app/old.clj"]} @calls))))))