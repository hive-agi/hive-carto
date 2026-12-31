(ns hive-carto.cartography.handlers.multi.op-test
  "Op grammar: the spellings, the batch-level reader, and the OCP seam."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.handlers.multi.op :as op]
            [hive-carto.cartography.handlers.multi.schema :as schema]))

(defn- restore-spellings
  "The spelling registry is process-global. Snapshot it, run, put it back —
   an OCP test that registers a spelling must not leak into its neighbours."
  [f]
  (let [before (op/registered-spellings)]
    (try (f)
         (finally
           (doseq [kind (remove (set before) (op/registered-spellings))]
             (swap! @#'op/spellings
                    (fn [v] (vec (remove #(= kind (:kind %)) v)))))))))

(use-fixtures :each restore-spellings)

;; =============================================================================
;; Spellings
;; =============================================================================

(deftest three-spellings-ship
  (is (= [:map :vector :token] (op/registered-spellings))))

(deftest normalize-reads-every-shipped-spelling
  (testing "map"
    (is (= {:command "read-form" :id nil :params {:qn "a/b"}}
           (op/normalize {:command "read-form" :qn "a/b"}))))
  (testing "map with JSON string keys, folded exactly as a top-level request is"
    ;; `normalize-params` ADDS the canonical key and leaves the alias in place,
    ;; so both spellings ride along. Asserting only the canonical one would
    ;; hold multi to a stricter contract than every other carto entry point,
    ;; which is the divergence, not the fix.
    (is (= {:command "read-form" :id nil :params {:preview_ true :preview? true}}
           (op/normalize {"command" "read-form" "preview_" true}))))
  (testing "vector"
    (is (= {:command "read-form" :id nil :params {:qn "a/b"}}
           (op/normalize ["read-form" {:qn "a/b"}])))
    (is (= {:command "patterns-list" :params {}}
           (op/normalize ["patterns-list"]))))
  (testing "token"
    (is (= {:command "patterns-list" :params {}} (op/normalize "patterns-list")))
    (is (= {:command "patterns-list" :params {}} (op/normalize :patterns-list)))
    (is (= {:command "patterns-list" :params {}} (op/normalize 'patterns-list)))))

(deftest every-normalized-op-conforms-to-its-schema
  (doseq [spec [{:command "read-form" :qn "a/b"}
                ["read-form" {:qn "a/b"}]
                "patterns-list"]]
    (is (schema/normalized-op? (op/normalize spec)) (pr-str spec))))

(deftest normalize-refuses-what-it-cannot-address
  (doseq [bad [{} {:qn "a/b"} "   " ["read-form" "not-a-map"] 42 nil]]
    (is (schema/grammar-error? (op/normalize bad)) (pr-str bad))))

(deftest the-default-method-names-the-registered-spellings
  (is (re-find #":map" (:error (op/normalize 42)))))

;; =============================================================================
;; OCP: a new spelling is a registration, not an edit
;; =============================================================================

(defmethod op/normalize ::pair
  [op]
  {:command (name (key (first op))) :params (val (first op))})

(deftest a-new-spelling-needs-no-edit-to-the-existing-ones
  (let [before (op/normalize {:command "read-form"})]
    ;; FRONT, not append: this spelling REFINES :map, which matches a
    ;; one-entry map first, so an appended pred would never be consulted.
    (op/register-spelling-first! ::pair (fn [x] (and (map? x) (= 1 (count x))
                                                     (keyword? (ffirst x))
                                                     (map? (val (first x))))))
    (is (= {:command "read-form" :params {:qn "a/b"}}
           (op/normalize {:read-form {:qn "a/b"}}))
        "the newly registered spelling is read by its own method")
    (is (= before (op/normalize {:command "read-form"}))
        "and the shipped spellings still read exactly as before")))

;; =============================================================================
;; Batch-level reader
;; =============================================================================

(deftest parse-ops-lifts-and-reads-edn
  (is (= [{:command "a"}] (:ops (op/parse-ops [{:command "a"}]))))
  (testing "a lone map or token is a one-op batch"
    (is (= [{:command "a"}] (:ops (op/parse-ops {:command "a"}))))
    (testing "a bare token STRING decodes through the EDN reader, so the op
              arrives as a symbol. Assert the command it normalizes to, not the
              reader's intermediate type: the token grammar accepts string,
              keyword and symbol alike, and pinning the representation would
              fail the moment the decoder chain is reordered."
      (let [ops (:ops (op/parse-ops "patterns-list"))]
        (is (= 1 (count ops)))
        (is (= {:command "patterns-list" :params {}}
               (op/normalize (first ops)))))))
  (testing "EDN source text is accepted"
    (is (= [{:command "a"} {:command "b"}]
           (:ops (op/parse-ops "[{:command \"a\"} {:command \"b\"}]")))))
  (testing "empty is refused, never treated as a no-op batch"
    (is (:error (op/parse-ops [])))
    (is (:error (op/parse-ops nil))))
  (testing "unreadable EDN is refused with the reader's own complaint"
    (is (:error (op/parse-ops "[{:command")))))

(deftest shared-defaults-drops-control-keys-only
  (is (= {:scope "s" :limit 5}
         (op/shared-defaults {:command "multi" :ops [] :parallel? true
                              :strategy :parallel :stop-on-error? true
                              :agent-id "x" :scope-source "cwd"
                              :scope "s" :limit 5}))))

(deftest ops-source-text-is-read-as-edn-or-json
  (testing "both decoders ship, EDN first"
    (is (= [:edn :json] (op/registered-decoders))))
  (testing "EDN source text"
    (is (= [{:command "a"}]
           (:ops (op/parse-ops "[{:command \"a\"}]")))))
  (testing "JSON source text - the shape a transport that stringifies produces"
    (is (= [["carto_callers" {:qn "a/b"}]]
           (:ops (op/parse-ops "[[\"carto_callers\", {\"qn\": \"a/b\"}]]"))))
    (is (= [{:command "read-form" :qn "a/b"}]
           (:ops (op/parse-ops "[{\"command\": \"read-form\", \"qn\": \"a/b\"}]")))))
  (testing "a JSON-decoded op still normalizes"
    (let [[spec] (:ops (op/parse-ops "[{\"command\": \"read-form\", \"qn\": \"a/b\"}]"))]
      (is (= {:command "read-form" :id nil :params {:qn "a/b"}}
             (op/normalize spec)))))
  (testing "text readable as neither is refused, naming every format tried"
    (let [{:keys [error]} (op/parse-ops "{{{ not a thing")]
      (is (re-find #"edn" error))
      (is (re-find #"json" error)))))
