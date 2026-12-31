;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.answer-quality-test
  "Acceptance tests for the carto answer-quality cards. An agent re-checks an
   answer it cannot trust, and every re-check is a paid turn. Each section
   names its card and states the DESIRED behaviour next to the UNDESIRED one,
   so a fix that over-reaches fails as surely as one that under-reaches.

   The seams are pure functions in `kg-queries`, resolved at run time, so an
   unimplemented card fails as an assertion rather than breaking the load."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.path-anchor :as anchor]))

(defn- seam
  "The kg-queries var named `sym`, or nil when the card is not implemented."
  [sym]
  (requiring-resolve (symbol "hive-carto.cartography.handlers.kg-queries" (name sym))))

(defmacro ^:private with-seam
  "Bind `f` to the seam named `sym` and run `body`, or fail with the card id."
  [[f sym card] & body]
  `(if-let [~f (seam '~sym)]
     (do ~@body)
     (is false (str ~card ": kg-queries/" '~sym " is not implemented"))))

(def ^:private wt "/w/hive-wt/feature")
(def ^:private main "/w/hive/hive-mcp")
(def ^:private sibling "/w/hive-wt/other")

(def ^:private mixed-rows
  [{:qn "a.q/f" :file (str wt "/src/a/q.clj") :line 10}
   {:qn "a.q/f" :file (str main "/src/a/q.clj") :line 12}
   {:qn "a.w/g" :file (str sibling "/src/a/w.clj") :line 7}
   {:qn "a.t/h" :file (str wt "/test/a/t_test.clj") :line 3}
   {:qn "a.x/missing" :id "u-1" :missing-entry? true}])

;; ---------------------------------------------------------------------------
;; [CARTO-SCOPE-ISOLATION] a path scope answers for that tree and no other
;; ---------------------------------------------------------------------------

(deftest scope-isolation-keeps-only-rows-under-the-scope-directory
  (with-seam [in-scope rows-in-scope "[CARTO-SCOPE-ISOLATION]"]
    (let [kept (in-scope mixed-rows wt)]
      (testing "desired: every row with a file lies under the scope directory"
        (is (every? #(or (nil? (:file %)) (str/starts-with? (:file %) (str wt "/"))) kept))
        (is (= #{"a.q/f" "a.t/h"} (set (keep #(when (:file %) (:qn %)) kept)))))
      (testing "undesired: a sibling worktree or the main checkout never answers"
        (is (not-any? #(some-> (:file %) (str/starts-with? sibling)) kept))
        (is (not-any? #(some-> (:file %) (str/starts-with? main)) kept))))))

(deftest scope-isolation-bounds-on-a-directory-not-a-string-prefix
  (with-seam [in-scope rows-in-scope "[CARTO-SCOPE-ISOLATION]"]
    (let [rows [{:qn "a/f" :file "/w/hive-wt/feature/src/a.clj"}
                {:qn "b/g" :file "/w/hive-wt/feature-2/src/b.clj"}]]
      (is (= ["a/f"] (mapv :qn (in-scope rows "/w/hive-wt/feature"))))
      (is (= ["a/f"] (mapv :qn (in-scope rows "/w/hive-wt/feature/")))
          "a trailing slash names the same directory"))))

(deftest scope-isolation-leaves-a-project-id-scope-alone
  (with-seam [in-scope rows-in-scope "[CARTO-SCOPE-ISOLATION]"]
    (testing "undesired: a scope that is not an absolute path must not filter anything"
      (is (= mixed-rows (in-scope mixed-rows "hive-mcp")))
      (is (= mixed-rows (in-scope mixed-rows nil))))))

(def ^:private search-rows
  [{:qn "a.q/f" :scope "hive-mcp" :file (str main "/src/a/q.clj")}
   {:qn "a.q/f" :scope "hive-mcp" :file (str sibling "/src/a/q.clj")}
   {:qn "a.r/g" :scope "hive-mcp" :file "src/a/r.clj"}
   {:qn "s.u/h" :scope "/w/hive/assay/src" :file "/w/hive/assay/src/s/u.clj"}
   {:qn "deps" :scope "/w/hive/assay/src" :file "/w/hive/assay/deps.edn"}
   {:qn "n.o/p" :scope "unrooted" :file "/anywhere/n/o.clj"}])

(def ^:private search-roots
  {"hive-mcp" main "/w/hive/assay/src" "/w/hive/assay/src"})

(deftest search-rows-stay-under-their-scope-root
  (with-seam [under rows-under-scope-roots "[CARTO-SEARCH-SCOPE-LEAK]"]
    (let [{:keys [rows dropped]} (under #(get search-roots (:scope %)) search-rows)]
      (testing "desired: only absolute rows under a resolved root are kept"
        (is (= ["a.q/f" "s.u/h"] (mapv :qn rows))))
      (testing "undesired: a sibling worktree row answers for the project id"
        (is (not-any? #(some-> (:file %) (str/starts-with? sibling)) rows)))
      (testing "undesired: a sub-path scope answers with files outside the sub-path"
        (is (not-any? #(= "/w/hive/assay/deps.edn" (:file %)) rows)))
      (testing "desired: the drop is counted"
        (is (= {:out-of-scope 4} dropped))))))

(deftest search-rows-without-a-root-are-dropped
  (with-seam [under rows-under-scope-roots "[CARTO-SEARCH-SCOPE-LEAK]"]
    (testing "unknown roots cannot authorize any row"
      (is (= {:rows [] :dropped {:out-of-scope (count search-rows)}}
             (under (constantly nil) search-rows))))))

(deftest search-rows-reject-missing-empty-relative-and-unresolved-files
  (with-seam [under rows-under-scope-roots "[CARTO-SEARCH-SCOPE-LEAK]"]
    (let [rows [{:file (str main "/src/yes.clj")}
                {:file nil} {:file ""} {:file "src/no.clj"}
                {:file "/elsewhere/no.clj"}]]
      (is (= {:rows [(first rows)] :dropped {:out-of-scope 4}}
             (under (constantly main) rows))))))

(deftest search-scope-resolution-can-be-injected
  (let [under (requiring-resolve 'hive-carto.cartography.handlers.answer-rows/rows-under-scope-roots)
        seen (atom [])
        resolve (fn [s]
                  (swap! seen conj s)
                  (.normalize (java.nio.file.Paths/get s (make-array String 0))))]
    (is (= {:rows [{:file "/r/src/a.clj"}] :dropped {:out-of-scope 1}}
           (under resolve (constantly "/r")
                  [{:file "/r/src/a.clj"} {:file "/r2/src/b.clj"}])))
    (is (some #{"/r"} @seen))
    (is (some #{"/r2/src/b.clj"} @seen))))

(deftest search-paths-are-normalized-and-resolved-before-comparison
  (let [under (requiring-resolve 'hive-carto.cartography.handlers.answer-rows/rows-under-scope-roots)
        temp (java.nio.file.Files/createTempDirectory "carto-scope-" (make-array java.nio.file.attribute.FileAttribute 0))
        target (.resolve temp "target")
        link (.resolve temp "link")]
    (try
      (java.nio.file.Files/createDirectory target (make-array java.nio.file.attribute.FileAttribute 0))
      (java.nio.file.Files/createSymbolicLink link target (make-array java.nio.file.attribute.FileAttribute 0))
      (let [root (str link)
            rows [{:file (str target "/src/yes.clj")}
                  {:file (str link "/../outside/no.clj")}
                  {:file (str target "2/src/no.clj")}]]
        (is (= {:rows [(first rows)] :dropped {:out-of-scope 2}}
               (under (constantly root) rows))))
      (finally
        (java.nio.file.Files/deleteIfExists link)
        (java.nio.file.Files/deleteIfExists target)
        (java.nio.file.Files/deleteIfExists temp)))))

(defn- stub-anchor
  "An IPathAnchor port answering roots from the map `roots`; every file exists."
  [roots]
  (reify anchor/IPathAnchor
    (-root [_ pid] (get roots pid))
    (-exists? [_ _] true)))

(defn- no-rebase [rows _scope] rows)

(def ^:private overlay-rows
  [{:qn "a.q/f" :scope "hive-mcp@feature" :file (str wt "/src/a/q.clj")}
   {:qn "a.w/g" :scope "hive-mcp@feature" :file (str sibling "/src/a/w.clj")}
   {:qn "a.r/k" :scope "hive-mcp" :file (str main "/src/a/r.clj")}
   {:qn "a.o/m" :scope "hive-mcp" :file (str sibling "/src/a/o.clj")}])

(defn- rebase-main-into-wt
  "Stands in for the git-backed overlay: every main file is unchanged in the
   worktree, so it moves under it."
  [rows scope]
  (if (= "hive-mcp@feature" scope)
    (mapv (fn [{:keys [file] :as row}]
            (if (str/starts-with? (str file) (str main "/"))
              (assoc row :file (str wt (subs file (count main))))
              row))
          rows)
    rows))

(deftest an-overlay-scope-never-answers-with-sibling-tree-rows
  (with-seam [answer search-answer "[CARTO-SEARCH-SCOPE-LEAK]"]
    (let [{:keys [results]} (answer {:anchor  (stub-anchor {"hive-mcp@feature" wt "hive-mcp" main})
                                     :scopes  ["hive-mcp@feature"]
                                     :rows    overlay-rows
                                     :rebase  rebase-main-into-wt})]
      (testing "undesired: a sibling worktree row answers for parent@branch"
        (is (= #{"a.q/f" "a.r/k"} (set (map :qn results)))))
      (testing "desired: an unchanged parent row survives, rebased and relative to the worktree"
        (is (some #(= {:qn "a.r/k" :file "src/a/r.clj" :scope "hive-mcp@feature"}
                      (select-keys % [:qn :file :scope]))
                  results))))))

(def ^:private assay-src "/w/hive/assay/src")

(def ^:private assay-rows
  ;; tag rows carry the canonical project id, not the sub-path asked for
  [{:qn "s.u/h" :scope "hive-assay" :file (str assay-src "/s/u.clj")}
   {:qn "deps" :scope "hive-assay" :file "/w/hive/assay/deps.edn"}
   {:qn "dev/smoke" :scope "hive-assay" :file "/w/hive/assay/dev/carto_smoke.clj"}
   {:qn "s.u/h" :scope "hive-assay" :file "/w/hive-wt/tw4-assay/src/s/u.clj"}])

(defn- assay-answer [extra]
  (when-let [answer (seam 'search-answer)]
    (answer (merge {:anchor (stub-anchor {"hive-assay" "/w/hive/assay"})
                    :scopes [assay-src]
                    :rows   assay-rows
                    :rebase no-rebase}
                   extra))))

(deftest a-sub-path-scope-answers-only-from-under-the-sub-path
  (with-seam [_ search-answer "[CARTO-SEARCH-SCOPE-LEAK]"]
    (let [{:keys [results]} (assay-answer {})
          outside? (fn [row] (some #(str/includes? (str (:file row)) %) ["deps.edn" "/dev/" "hive-wt"]))]
      (testing "desired: the one row under the sub-path, relative to it"
        (is (= [{:qn "s.u/h" :file "s/u.clj"}] (mapv #(select-keys % [:qn :file]) results))))
      (testing "undesired: deps.edn, dev/ or a sibling worktree under scope hive-assay/src"
        (is (not-any? outside? results))))))

(deftest a-search-answer-reports-dropped-and-checked
  (with-seam [answer search-answer "[CARTO-SEARCH-SCOPE-LEAK]"]
    (let [a (assay-answer {})]
      (testing "desired: what left the answer is counted, like the edge queries"
        (is (= {:out-of-scope 3} (:dropped a))))
      (testing "desired: the answer says what it checked"
        (is (= {"s" 1} (get-in a [:checked :source-roots])))
        (is (= 3 (get-in a [:checked :excluded :out-of-scope])))
        (is (string? (get-in a [:checked :basis])))))
    (let [clean (answer {:anchor (stub-anchor {"hive-assay" "/w/hive/assay"})
                         :scopes [assay-src]
                         :rows   (take 1 assay-rows)
                         :rebase no-rebase})]
      (testing "desired: zero drops are explicitly reported without invented exclusions"
        (is (= {} (:dropped clean)))
        (is (empty? (get-in clean [:checked :excluded])))))
    (testing "desired: verbose rows are still scoped, and the drop still counted"
      (let [v (assay-answer {:verbose? true})]
        (is (= ["s.u/h"] (mapv :qn (:results v))))
        (is (= {:out-of-scope 3} (:dropped v)))
        (is (= 3 (get-in v [:checked :excluded :out-of-scope])))
        (is (string? (get-in v [:checked :basis])))))))

;; ---------------------------------------------------------------------------
;; [CARTO-DROP-UNUSABLE-ROWS] rows an agent cannot act on leave the answer
;; ---------------------------------------------------------------------------

(def ^:private noisy-rows
  [{:qn "a.q/handle" :file "/r/src/a/q.clj" :line 20}
   {:qn "a.q/ns" :file "/r/src/a/q.clj" :line 1}
   {:qn "8f0c2a4e-1b2c-5d3e-9f40-123456789abc" :id "8f0c2a4e-1b2c-5d3e-9f40-123456789abc"
    :file "/r/src/a/q.clj" :line 30 :missing-entry? true}
   {:qn "a.q/handle" :file "/r/src/a/q.clj" :line 20}
   {:qn "orphan" :id "target-42" :missing-entry? true}])

(deftest unusable-rows-are-dropped-and-counted
  (with-seam [usable usable-rows "[CARTO-DROP-UNUSABLE-ROWS]"]
    (let [{:keys [rows dropped]} (usable noisy-rows)]
      (testing "desired: one real call site per (qn, file, line)"
        (is (= 1 (count (filter #(= "a.q/handle" (:qn %)) rows)))))
      (testing "desired: a require site is not a caller row"
        (is (not-any? #(str/ends-with? (str (:qn %)) "/ns") rows)))
      (testing "desired: a missing entry whose qn is only a UUID carries no name to act on"
        (is (not-any? #(re-matches #"[0-9a-f-]{36}" (str (:qn %))) rows)))
      (testing "desired: what was dropped is counted, so nothing vanishes silently"
        (is (= {:require-sites 1 :unresolved 1 :duplicates 1} dropped))))))

(deftest a-named-missing-entry-is-still-an-answer
  (with-seam [usable usable-rows "[CARTO-DROP-UNUSABLE-ROWS]"]
    (testing "undesired: dropping a missing entry that names its target"
      (is (some #(= "orphan" (:qn %)) (:rows (usable noisy-rows)))))))

(deftest usable-rows-leave-clean-input-untouched
  (with-seam [usable usable-rows "[CARTO-DROP-UNUSABLE-ROWS]"]
    (let [clean [{:qn "a/f" :file "/r/src/a.clj" :line 1} {:qn "b/g" :file "/r/src/b.clj" :line 2}]]
      (is (= {:rows clean :dropped {}} (usable clean))
          "no drops means an empty :dropped, never invented counts"))))

;; ---------------------------------------------------------------------------
;; [CARTO-ANSWER-CHECKS] the answer says what it checked
;; ---------------------------------------------------------------------------

(def ^:private compact-answer
  {:root "/r/"
   :rows [{:qn "a.q/handle" :file "src/a/q.clj" :line 20}
          {:qn "a.w/add" :file "src/a/w.clj" :line 9}
          {:qn "a.t/h" :file "test/a/t_test.clj" :line 3}
          {:qn "a.z/late" :file "src/a/z.clj" :line 4 :kind "quoted-symbol"}]
   :dropped {:require-sites 2 :unresolved 1}})

(deftest the-answer-counts-rows-per-source-root
  (with-seam [checks answer-checks "[CARTO-ANSWER-CHECKS]"]
    (let [c (checks compact-answer)]
      (testing "desired: an agent asked about src/ reads the split instead of grepping"
        (is (= {"src" 3 "test" 1} (:source-roots c)))))))

(deftest the-answer-states-what-it-excluded-and-why
  (with-seam [checks answer-checks "[CARTO-ANSWER-CHECKS]"]
    (let [c (checks compact-answer)]
      (testing "desired: late-bound references and dropped rows are named, with counts"
        (is (= 1 (get-in c [:excluded :quoted-symbol])))
        (is (= 2 (get-in c [:excluded :require-site])))
        (is (= 1 (get-in c [:excluded :unresolved]))))
      (testing "desired: the basis says text matches cannot occur"
        (is (re-find #"(?i)docstring" (str (:basis c))))
        (is (re-find #"(?i)comment" (str (:basis c))))))))

(deftest the-answer-checks-stay-small
  (with-seam [checks answer-checks "[CARTO-ANSWER-CHECKS]"]
    (testing "undesired: a checks block that costs more than the rows it describes"
      (is (< (count (pr-str (checks compact-answer))) 300)))
    (testing "undesired: invented counts for an empty answer"
      (is (= {} (:source-roots (checks {:rows []}))))
      (is (empty? (:excluded (checks {:rows []})))))))

(deftest the-answer-summary-is-one-true-short-line
  (let [summary (requiring-resolve 'hive-carto.cartography.handlers.answer-rows/answer-summary)
        s       (summary compact-answer "call sites")]
    (testing "desired: counts real calls only, by namespace and source root"
      (is (str/starts-with? s "3 call sites in 3 ns (src 2, test 1)")))
    (testing "desired: names what it excluded, quoted rows as late-bound"
      (is (str/includes? s "excluded quoted-symbol 1, require-site 2, unresolved 1"))
      (is (str/includes? s "late-bound")))
    (testing "desired: the basis says text matches cannot occur"
      (is (str/includes? s "no docstring/comment hits")))
    (testing "undesired: a summary that costs more than the rows it describes"
      (is (< (count s) (count (pr-str (:rows compact-answer))))))
    (testing "undesired: invented exclusions for a clean answer"
      (is (not (str/includes? (summary {:rows [{:qn "a/f" :file "src/a.clj"}]} "callees") "excluded"))))))
