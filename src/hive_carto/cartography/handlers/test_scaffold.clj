;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.test-scaffold
  "MCP handler for the carto `scaffold-test` verb: write (or preview) a
   hive-test skeleton for a source namespace or one of its fns.

   The source file is found under the project's src/ root by namespace name,
   the test namespace and file come from `test-paths`, the public fns from the
   source text, and the text from `test-scaffold/render`. The write goes
   through `create-file`, which refuses to clobber an existing test file."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.common
             :refer [text-result error-result coerce-bool]]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-carto.cartography.test-paths :as test-paths]
            [hive-carto.cartography.test-scaffold :as scaffold]))

(def ^:dynamic *create-file*
  "Port that writes the new test file: (fn [{:keys [path content scope]}])
   -> MCP text result. Default: the carto `create-file` handler."
  (fn [params] (form-ops/handle-create-file params)))

(defn- ns->rel-stem
  "src-relative path stem of namespace `ns-str`, without extension."
  [ns-str]
  (-> ns-str (str/replace "-" "_") (str/replace "." "/")))

(defn source-file
  "Absolute path of `ns-str`'s .clj/.cljc file under `project-dir`/src, or nil."
  [project-dir ns-str]
  (some (fn [ext]
          (let [f (io/file project-dir "src" (str (ns->rel-stem ns-str) ext))]
            (when (.isFile f) (.getAbsolutePath f))))
        [".clj" ".cljc"]))

(defn- target-ns
  "[source-ns fn-name-or-nil] named by :ns or :qn, or nil."
  [ns-param qn]
  (let [qn  (when (string? qn) (not-empty (str/trim qn)))
        nsp (when (string? ns-param) (not-empty (str/trim ns-param)))]
    (cond
      nsp                            [nsp (when qn (second (str/split qn #"/" 2)))]
      (and qn (str/includes? qn "/")) (str/split qn #"/" 2)
      :else                          nil)))

(defn handle-scaffold-test
  "Synthesize a hive-test skeleton for a source namespace.

   Params:
     :ns       (str)  source namespace (or give :qn)
     :qn       (str)  ns/fn — scaffold just that fn (its ns is the source ns)
     :mode     (str)  trifecta (default) | facets | a-la-carte
     :scope    (str)  project-id / abs path; :directory is accepted too
     :preview? (bool) return the text without writing

   Returns text-result {:command :source-ns :test-ns :source-file :test-file
   :mode :fns :content} on preview, plus the create-file result otherwise.
   Refuses when the test file already exists."
  [{:keys [ns qn mode scope directory preview?]}]
  (let [[src-ns fn-name] (target-ns ns qn)
        mode'            (scaffold/parse-mode mode)]
    (cond
      (nil? src-ns)
      (error-result "scaffold-test: provide :ns (source namespace) or :qn (ns/fn).")

      (nil? mode')
      (error-result (str "scaffold-test: unknown mode " (pr-str mode)
                         ". Use one of " (str/join ", " (map name scaffold/modes)) "."))

      :else
      (let [scope'      (config/resolve-scope-or-pwd (or scope directory))
            project-dir (config/scope->project-dir scope')
            src-file    (source-file project-dir src-ns)
            fns         (when src-file
                          (cond->> (scaffold/public-fns (slurp src-file))
                            fn-name (filter #(= fn-name (:name %)))))]
        (cond
          (nil? src-file)
          (error-result (str "scaffold-test: no source file for " src-ns
                             " under " project-dir "/src"))

          (empty? fns)
          (error-result (str "scaffold-test: no public fn "
                             (if fn-name (str "named " fn-name " ") "")
                             "in " src-file))

          :else
          (let [test-ns   (str (test-paths/src-ns->test-ns src-ns))
                test-file (test-paths/src-path->test-path src-file)
                content   (scaffold/render {:source-ns src-ns :test-ns test-ns
                                            :fns fns :mode mode'})
                summary   {:command     "scaffold-test"
                           :scope       scope'
                           :source-ns   src-ns
                           :test-ns     test-ns
                           :source-file src-file
                           :test-file   test-file
                           :mode        (name mode')
                           :fns         (mapv :name fns)}]
            (cond
              (coerce-bool preview?)
              (text-result (assoc summary :preview? true :content content))

              (.exists (io/file test-file))
              (error-result (str "scaffold-test: " test-file " already exists; "
                                 "pass preview? true for the text, then extend it "
                                 "with insert-form.")
                            summary)

              :else
              (let [res (*create-file* {:path test-file :content content :scope scope'})]
                (text-result (assoc summary :preview? false :create-file res))))))))))
