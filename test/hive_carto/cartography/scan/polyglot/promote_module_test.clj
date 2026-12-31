;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.promote-module-test
  "The module half of a polyglot address, and who gets to mint it.

   - a provider that KNOWS the module names it in a column, and that wins
   - a provider that does not falls back to the path, as before
   - an extension a native tier claims is refused by the spec that says so
   - the outline reads the module off its forms: one mint site
   - a file whose address moved sweeps its legacy module, scoped to itself"
  (:require [clojure.test :refer [deftest testing is]]
            [malli.core :as m]
            [hive-carto.cartography.scan.polyglot.cbm :as cbm]
            [hive-carto.cartography.scan.polyglot.ports :as ports]
            [hive-carto.cartography.scan.polyglot.promote :as promote]
            [hive-carto.cartography.scan.polyglot.schema :as schema]
            [hive-carto.cartography.scan.polyglot.tier-analyzer :as ta]))

(deftest the-module-column-wins-over-the-path
  (let [row {"label" "Method" "name" "T.M" "id" "pkg.a/T.M" "module" "pkg.a"
             "file" "pkg/a/a.go" "line" 11 "end-line" 13 "exported" true "test" false}
        f   (promote/row->form ta/row-spec "/repo" row)]
    (is (= "pkg.a" (:module f)))
    (is (= "pkg.a/T.M" (:qn f)))
    (is (= "pkg.a/T.M" (:provider-qn f)) "the tier's id is the provider address")
    (is (= 13 (:end-line f)))
    (is (schema/valid-form? f))))

(deftest without-a-module-column-the-path-is-the-module
  (let [row {"label" "Function" "name" "f" "qn" "p.x" "file" "pkg/a/a.py"
             "line" "1" "end_line" "2" "exported" "true" "test" "false" "doc" ""}
        f   (promote/row->form cbm/row-spec "/repo" row)]
    (is (= "pkg.a.a" (:module f)))
    (is (= "pkg.a.a/f" (:qn f))))
  (testing "a spec naming the column but a row without it also falls back"
    (let [row {"label" "Function" "name" "f" "id" "x/f" "file" "pkg/a/a.toy"
               "line" 1 "end-line" 2 "exported" true "test" false}]
      (is (= "pkg.a.a" (:module (promote/row->form ta/row-spec "/repo" row)))))))

(deftest an-excluded-extension-is-refused-by-the-spec-that-names-it
  (let [spec (assoc cbm/row-spec :exclude-exts #{"go"})
        go   {"label" "Function" "name" "f" "qn" "q" "file" "a/b.go" "line" "1"
              "end_line" "1" "exported" "true" "test" "false" "doc" ""}
        py   (assoc go "file" "a/b.py")]
    (is (nil? (promote/row->form spec "/repo" go)))
    (is (some? (promote/row->form spec "/repo" py)))
    (is (some? (promote/row->form cbm/row-spec "/repo" go)) "no set, no refusal")
    (testing "the engine's analyzer projects the set onto its spec"
      (is (= #{"go"} (:exclude-exts (ports/-row-spec (cbm/make-analyzer {:exclude-exts ["go"]})))))
      (is (nil? (:exclude-exts (ports/-row-spec (cbm/make-analyzer {})))))
      (is (schema/valid-row-spec? (ports/-row-spec (cbm/make-analyzer {:exclude-exts #{"go" "rs"}})))))))

(deftest excluded-file-is-total
  (is (false? (promote/excluded-file? nil "a.go")))
  (is (false? (promote/excluded-file? #{} "a.go")))
  (is (false? (promote/excluded-file? #{"go"} nil)))
  (is (false? (promote/excluded-file? #{"go"} "Makefile")))
  (is (false? (promote/excluded-file? #{"go"} ".go")))
  (is (true?  (promote/excluded-file? #{"go"} "x/A.GO")) "case-insensitive on the extension"))

(deftest the-outline-reads-the-module-off-its-forms
  (let [rows     [{"label" "Function" "name" "f" "id" "pkg.a/f" "module" "pkg.a"
                   "file" "pkg/a/a.toy" "line" 1 "end-line" 1 "exported" true "test" false}
                  {"label" "Function" "name" "g" "id" "pkg.a/g" "module" "pkg.a"
                   "file" "pkg/a/b.toy" "line" 1 "end-line" 1 "exported" true "test" false}]
        outlines (promote/rows->outlines ta/row-spec "/repo" promote/path->lang rows)]
    (is (= ["pkg.a" "pkg.a"] (map :module outlines)) "two files, one package, one module")
    (is (= ["pkg/a/a.toy" "pkg/a/b.toy"] (map :file outlines)))
    (is (every? schema/valid-outline? outlines))))

(deftest a-moved-address-sweeps-its-legacy-module
  (let [outlines [{:file "pkg/a/a.go" :module "pkg.a" :lang :go
                   :forms [{:name "f" :qn "pkg.a/f" :kind :function :module "pkg.a"
                            :file "pkg/a/a.go" :abs-file "/repo/pkg/a/a.go"
                            :line 1 :private? false}]}
                  {:file "src/m.py" :module "src.m" :lang :py
                   :forms [{:name "g" :qn "src.m/g" :kind :function :module "src.m"
                            :file "src/m.py" :abs-file "/repo/src/m.py"
                            :line 1 :private? false}]}]
        spec     (promote/outlines->reap-spec outlines)]
    (is (m/validate schema/ReapSpec spec))
    (is (= {:qns #{"pkg.a/f"} :files #{"/repo/pkg/a/a.go"}} (get spec "pkg.a")))
    (is (= {:qns #{} :files #{"/repo/pkg/a/a.go"}} (get spec "pkg.a.a"))
        "everything still filed under the path-derived address is swept, scoped to this file")
    (is (= {:qns #{"src.m/g"} :files #{"/repo/src/m.py"}} (get spec "src.m")))
    (is (= #{"pkg.a" "pkg.a.a" "src.m"} (set (keys spec)))
        "a module equal to its path-derived address adds no key")))
