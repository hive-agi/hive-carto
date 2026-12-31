;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.config-trifecta-test
  "Schema-derived facets for `cartography.config`, driven by its `m/=>`
   contracts. The pure path helpers get trifectas; the filesystem resolvers
   get a golden over this repository's own checkout."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.cartography.config :as config]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: a vendored .edn is exactly one ending in a vendored file fragment or
;; lying under a vendored directory fragment.
(hst/deftrifecta-from-schema vendored-edn-matches-the-fragment-list
  config/vendored-edn?
  {:in  (cio/in #'config/vendored-edn?)
   :out (cio/out #'config/vendored-edn?)
   :rel (fn [[p] out]
          (= out (boolean (and (string? p)
                               (or (str/ends-with? p "/.lsp/config.edn")
                                   (str/includes? p "/.clj-kondo/imports/"))))))
   :num-tests 200})

;; THEOREM: a path under the root answers relative, and rejoins to the original;
;; any other path is returned unchanged.
(hst/deftrifecta-from-schema project-rel-path-rejoins
  config/project-rel-path
  {:in  (cio/in #'config/project-rel-path)
   :out (cio/out #'config/project-rel-path)
   :rel (fn [[root abs] out]
          (if (str/starts-with? abs (str root "/"))
            (= abs (str root "/" out))
            (= abs out)))
   :num-tests 200})

;; THEOREM: the nearest boolean declaration wins; no boolean declared reads true.
(hst/deftrifecta-from-schema extra-paths-nearest-boolean-wins
  config/extra-paths-from-chain
  {:in  (cio/in #'config/extra-paths-from-chain)
   :out (cio/out #'config/extra-paths-from-chain)
   :rel (fn [[chain] out]
          (let [bs (filter boolean? (map #(get-in % [:carto :extra-paths?]) chain))]
            (= out (if (seq bs) (last bs) true))))
   :num-tests 200})

;; THEOREM: subdir filtering never invents a hit and keeps every hit for a
;; scope that names no nested directory.
(hst/deftrifecta-from-schema filter-hits-never-invents
  config/filter-hits-to-subdir
  {:in  [:cat [:enum nil "hive-carto" "/nonexistent/x"] [:sequential config/Hit]]
   :out (cio/out #'config/filter-hits-to-subdir)
   :rel (fn [[_ hits] out] (= out (vec hits)))
   :num-tests 100})

(def ^:private root
  "This checkout's root: the test JVM runs with it as user.dir."
  (System/getProperty "user.dir"))

(defn- rel [p] (when (string? p) (config/project-rel-path root p)))

(deftest-golden config-resolves-this-checkout
  "test/golden/hive-carto/config-resolution.edn"
  {:canonical    [(config/canonical-project-id "hive-carto")
                  (config/canonical-project-id nil)
                  (config/canonical-project-id "/nonexistent/x/y")]
   :write-root   [(config/scope-write-root "hive-carto")
                  (config/scope-write-root nil)
                  (= root (config/scope-write-root (str root "/src")))]
   :refusal      [(config/worktree-write-refusal nil "/x.clj" "write-form")
                  (some? (config/worktree-write-refusal root "/nonexistent/a.clj" "write-form"))
                  (config/worktree-write-refusal root (str root "/deps.edn") "write-form")]
   :subdir       [(rel (config/subdir-scope-path (str root "/src")))
                  (config/subdir-scope-path root)
                  (config/subdir-scope-path "hive-carto")]
   :filter       (mapv #(rel (:file %))
                       (config/filter-hits-to-subdir (str root "/src")
                                                     [{:file (str root "/src/a.clj")}
                                                      {:file (str root "/test/b.clj")}
                                                      {:file nil}]))
   :rebase-same  (rel (config/rebase-into-scope-root root (str root "/deps.edn")))
   :vendored     (mapv config/vendored-edn? ["/r/.lsp/config.edn" "/r/.clj-kondo/config.edn"
                                             "/r/.clj-kondo/imports/a/config.edn" nil])
   :ignore       ((config/ignore-pred "/nonexistent/x") "src/a.clj")
   :watermarks   (set (keys (config/heap-watermarks)))
   :reconcile?   (boolean? (config/reconcile-on-scan?))})

(deftest resolve-cartography-config-honours-caller-overrides
  (let [res (config/resolve-cartography-config {:caller-overrides {:collection-name "c1"}
                                                :overrides-fn (constantly {:collection-name "c0"})
                                                :env-fn (constantly nil)})]
    (is (= "c1" (get-in res [:ok :collection-name]))))
  (let [res (config/resolve-cartography-config {:overrides-fn (constantly {})
                                                :env-fn {"CARTO_COLLECTION" "from-env"}})]
    (is (= "from-env" (get-in res [:ok :collection-name])))))
