;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.cbm-table-test
  "Contract for reading the engine's RENDERED answer.

   codebase-memory-mcp 0.10.8 answers `query_graph` with a text table instead
   of the columnar JSON this adapter was written against, so every node and
   edge query failed with `{:error :cbm/unparseable, :message \"JSON error
   (unexpected character): r\"}` - the `r` of `rows:`. Measured on bookstore
   2026-09-22, where it reported against label `Channel` purely because
   `fetched-labels` is sorted and `-nodes` reduces with `reduced` on the first
   error; every label failed identically.

   The samples below are captured VERBATIM from that engine rather than
   invented, because the hazard this guards is misalignment: a row split on
   bare whitespace tears a signature into several cells and every column after
   it shifts, which produces forms that are wrong rather than absent."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan.polyglot.cbm :as cbm]))

;; ---------------------------------------------------------------------------
;; Captured engine output
;; ---------------------------------------------------------------------------

(def node-answer
  "The node projection, blanks rendered as a bare `-`."
  (str "rows: 2  (cols: name qn file line end_line exported test doc signature return_type parent complexity)\n"
       "  pages bookstore.inventory.views.pages inventory/src/views.cljs \"29\" \"49\" \"true\" \"false\" - - - - \"0\"\n"
       "  Leaks bookstore.till.FastMMMonitorTest.Leaks till/Fontes/FastMMMonitorTest.pas \"56\" \"56\" \"true\" \"true\" - - integer - \"0\"\n"
       "total: 2\n"))

(def signature-answer
  "A signature carrying spaces AND commas, which is what makes a naive split
   lose the file column."
  (str "rows: 3  (cols: name sig file)\n"
       "  writeJSON \"(w http.ResponseWriter, status int, body string)\" till-payment/internal/simulator/sicoobsim/bank.go\n"
       "  init () libs/bookstore-domain-spec/modules/legal/gen/go/legal/v1/invariant.pb.go\n"
       "  cobTxIDFromPath \"(path string)\" till-payment/internal/simulator/sicoobsim/bank.go\n"
       "total: 3\n"))

(def edge-answer
  "The edge projection over a small Rust fixture (`main` calls `Counter::new`
   and `Counter::bump`, `bump` calls `helper`). Its `type(c)` column carries
   its own parentheses, which is what once truncated the header."
  (str "rows: 3  (cols: a.qualified_name b.qualified_name type(c) c.line c.confidence)\n"
       "  fixture.src.main.main fixture.src.main.Counter.new CALLS \"12\" \"0.95\"\n"
       "  fixture.src.main.main fixture.src.main.Counter.bump CALLS \"13\" \"0.95\"\n"
       "  fixture.src.main.Counter.bump fixture.src.main.helper CALLS \"7\" -\n"
       "total: 3\n"))

;; ---------------------------------------------------------------------------
;; Alignment
;; ---------------------------------------------------------------------------

(deftest every-row-carries-exactly-one-cell-per-column
  (testing "a row that loses or gains a cell shifts every column after it, so
            the forms it promotes are wrong rather than missing"
    (let [{:strs [columns rows]} (cbm/parse-table node-answer)]
      (is (= 12 (count columns)))
      (is (= [12 12] (mapv count rows))))
    (let [{:strs [columns rows]} (cbm/parse-table signature-answer)]
      (is (= 3 (count columns)))
      (is (= [3 3 3] (mapv count rows))))))

(deftest a-quoted-value-keeps-its-spaces
  (testing "the engine quotes exactly the values a bare token cannot carry"
    (let [{:strs [rows]} (cbm/parse-table signature-answer)]
      (is (= "(w http.ResponseWriter, status int, body string)"
             (nth (first rows) 1)))
      (is (= "till-payment/internal/simulator/sicoobsim/bank.go"
             (nth (first rows) 2)))
      (testing "and an unquoted one is left alone"
        (is (= "()" (nth (second rows) 1)))))))

(deftest a-bare-dash-is-the-engines-null
  (testing "an absent property must read as nil, not as the string \"-\";
            `row->form` drops blanks and would otherwise keep a literal dash"
    (let [{:strs [rows]} (cbm/parse-table node-answer)]
      (is (nil? (nth (first rows) 7)) "doc")
      (is (nil? (nth (first rows) 9)) "return_type")
      (testing "while a real word in the same column survives"
        (is (= "integer" (nth (second rows) 9)))))))

(deftest a-quoted-number-stays-a-string
  (testing "the promoters read these columns as strings; silently narrowing to
            a number here would move the coercion somewhere nothing declares it"
    (let [{:strs [rows]} (cbm/parse-table node-answer)]
      (is (= "29" (nth (first rows) 3)))
      (is (= "true" (nth (first rows) 5))))))

;; ---------------------------------------------------------------------------
;; It must not eat JSON
;; ---------------------------------------------------------------------------

(deftest json-is-never-read-as-a-table
  (testing "the table is a FALLBACK: an engine that answers JSON again must be
            parsed as JSON, and a payload that merely CONTAINS the word rows
            must not be mistaken for a rendered one"
    (is (nil? (cbm/parse-table "{\"columns\":[\"a\"],\"rows\":[[1]]}")))
    (is (nil? (cbm/parse-table "{\"note\":\"rows: 5  (cols: x)\"}")))
    (is (nil? (cbm/parse-table "")))
    (is (nil? (cbm/parse-table "no such project")))))

(deftest an-empty-result-is-an-empty-table-and-not-a-refusal
  (testing "a label the engine does not know answers with zero rows; reading
            that as nil would make it indistinguishable from a parse failure"
    (is (= {"columns" ["name" "file"] "rows" []}
           (cbm/parse-table "rows: 0  (cols: name file)\ntotal: 0\n")))))

;; ---------------------------------------------------------------------------
;; It composes with what -nodes actually consumes
;; ---------------------------------------------------------------------------

(deftest the-parsed-table-feeds-columns+rows->maps-unchanged
  (testing "query-rows hands the payload straight to columns+rows->maps, so the
            keys must be the column names the row-spec addresses"
    (let [{:strs [columns rows]} (cbm/parse-table signature-answer)
          ms (cbm/columns+rows->maps {:columns columns :rows rows})]
      (is (= {"name" "writeJSON"
              "sig"  "(w http.ResponseWriter, status int, body string)"
              "file" "till-payment/internal/simulator/sicoobsim/bank.go"}
             (first ms))))))

(deftest a-parenthesised-column-keeps-the-whole-header
  (testing "`type(c)` closes its own paren inside the cols list; stopping at
            the first `)` truncated the header and every edge lost its kind"
    (let [{:strs [columns rows]} (cbm/parse-table edge-answer)]
      (is (= ["a.qualified_name" "b.qualified_name" "type(c)" "c.line" "c.confidence"]
             columns))
      (is (= [5 5 5] (mapv count rows))))))

(deftest rendered-edges-reach-the-promoters-with-their-kind
  (testing "the rendered edge table, read end to end through fetch-edges,
            answers every CALLS row and records nothing as skipped"
    (let [table    (cbm/parse-table edge-answer)
          rows     (cbm/columns+rows->maps {:columns (get table "columns")
                                            :rows    (get table "rows")})
          {:keys [rows skipped]} (cbm/fetch-edges (constantly rows) "Function"
                                                  ["CALLS"] {:rows [] :skipped []})]
      (is (= 3 (count rows)))
      (is (every? #(= :calls (:rel %)) rows))
      (is (empty? skipped)))))

(deftest an-edge-row-without-a-readable-kind-is-recorded-not-dropped
  (testing "a row whose kind cannot be read is a read failure; a silent drop
            is how a whole call graph read as zero edges"
    (let [rows [{"a.qualified_name" "a" "b.qualified_name" "b" "type(c" "CALLS"}]
          {:keys [rows skipped]} (cbm/fetch-edges (constantly rows) "Function"
                                                  ["CALLS"] {:rows [] :skipped []})]
      (is (empty? rows))
      (is (= 1 (count skipped)))
      (is (= "Function" (:label (first skipped)))))))
