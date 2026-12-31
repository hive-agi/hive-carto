(ns hive-carto.cartography.handlers.form-ops-stages-test
  "Table tests for the pure and promotion stages form-ops handlers share."
  (:require [clojure.data.json :as json]
            [hive-carto.cartography.handlers.op-facts :as op-facts]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.handlers.form-ops :as fo]
            [hive-dsl.result :as r]))

(defn- temp-file!
  "A fresh temp .clj file holding `content`; deleted on JVM exit."
  [content]
  (let [f (doto (java.io.File/createTempFile "form-ops-stages" ".clj") (.deleteOnExit))]
    (spit f content)
    (.getCanonicalPath f)))

(def ^:private conflict-ctx
  {:effects {:carto-conflict {:message "carto write refused: stale"}}})

(defn- stage [sym] @(ns-resolve 'hive-carto.cartography.handlers.form-ops sym))

(defn- payload [mcp] (json/read-str (:text mcp) :key-fn keyword))

(deftest promote-map-table
  (doseq [[in expected] [[nil (r/ok nil)]
                         [{:a 1} (r/ok {:a 1})]
                         [{:error nil :a 1} (r/ok {:error nil :a 1})]
                         [{:error "nope"} {:error :carto/refused :message "nope"}]
                         ["text" (r/ok "text")]]]
    (testing (pr-str in)
      (is (= expected ((stage 'promote-map) in))))))

(deftest refusal-answer-table
  (doseq [[res expected] [[{:error :carto/refused :message "flat"} {:error "flat"}]
                          [{:error {:type :carto/anchor-required :message "typed"}}
                           {:error "typed" :type "carto/anchor-required" :message "typed"}]]]
    (testing (pr-str res)
      (is (= expected (payload ((stage 'refusal-answer) res)))))))

(deftest run-ok-table
  (doseq [[res expected] [[(r/ok {:x 1}) {:x 1}]
                          [{:error :carto/refused :message "stop"} {:error "stop"}]]]
    (testing (pr-str res)
      (is (= expected (payload ((stage 'run-ok) res common/text-result)))))))

(deftest answer-table
  (doseq [[m expected] [[{:error "bad"} {:error "bad"}]
                        [{:k 1} {:k 1 :tagged true}]]]
    (is (= expected (payload ((stage 'answer) m #(assoc % :tagged true)))))))

(deftest insert-anchors-table
  (doseq [[req expected] [[{:direction :before :anchor "a/b"} {:before "a/b" :after nil}]
                          [{:direction :after :anchor "a/b"} {:before nil :after "a/b"}]
                          [{:direction nil :anchor nil} {:before nil :after nil}]]]
    (is (= expected ((stage 'insert-anchors) req)))))

(deftest insert-plan-refusals
  (doseq [[params message] [[{:file nil :new-body "(def x 1)"}
                             "Provide 'file' — absolute path to target file"]
                            [{:file "  " :new-body "(def x 1)"}
                             "Provide 'file' — absolute path to target file"]
                            [{:file "/tmp/x.clj" :new-body " "}
                             "Provide 'new-body' — the form source to insert"]]]
    (is (= {:error :carto/refused :message message}
           ((stage 'insert-plan) params {:direction nil :anchor nil})))))

(deftest create-file-request-table
  (doseq [[params expected]
          [[{:path "/a.clj" :file "/b.clj" :content "x"} (r/ok {:path "/a.clj" :content "x"})]
           [{:path " " :file "/b.clj" :content "x"} (r/ok {:path "/b.clj" :content "x"})]
           [{:content "x"} {:error :carto/refused
                            :message "Provide 'path' (or its alias 'file') — absolute path to the new file"}]
           [{:path "/a.clj" :content ""} {:error :carto/refused
                                          :message "Provide 'content' — full file body (must be non-empty)"}]]]
    (testing (pr-str params)
      (is (= expected ((stage 'create-file-request) params))))))

(deftest scoped-create-path-table
  (doseq [[root path expected]
          [[(r/err :patch/unresolvable-scope {:scope "s"}) "/abs/new.clj" (r/ok "/abs/new.clj")]
           [(r/err :patch/unresolvable-scope {:scope "s" :hint "no root"}) "rel.clj"
            {:error :carto/refused :message "Cannot create file in scope s: no root"}]]]
    (is (= expected ((stage 'scoped-create-path) "s" root path)))))

(deftest create-file-answer-table
  (let [base {:command "create-file" :path "/n.clj" :scope "s" :preview? false}]
    (doseq [[result index preview? expected]
            [[{:ok {:applied 1}} {:ok? true} false
              (assoc base :ok? true :applied 1 :index {:ok? true})]
             [{:ok {:applied 1}} nil true
              (assoc base :ok? true :applied 1)]
             [{:error :patch/failed :why "x"} nil false
              (assoc base :ok? false :error :patch/failed :why "x")]
             [{:ok {}} {:ok? false :error "idx"} false
              (assoc base :ok? false :index {:ok? false :error "idx"} :file-created? true
                     :error (str "File was created, but immediate single-file indexing failed; "
                                 "qn operations are not yet guaranteed to resolve. idx"))]]]
      (is (= expected ((stage 'create-file-answer) base result index preview?))))))

(deftest verify-load-target-table
  (doseq [[params payload expected]
          [[{:verify-load? true} {:ok true :file "/f.clj"} "/f.clj"]
           [{:verify-load? "true"} {:ok true :file "/f.clj"} "/f.clj"]
           [{:verify-load? true :preview? true} {:ok true :file "/f.clj"} nil]
           [{:verify-load? true} {:ok false :file "/f.clj"} nil]
           [{:verify-load? true} {:ok true} nil]
           [{} {:ok true :file "/f.clj"} nil]]]
    (is (= expected ((stage 'verify-load-target) params payload)))))

(deftest verify-load-qns-table
  (doseq [[qn expected] [["a/b" ["a/b"]] ["@x~y" []] [nil []]]]
    (is (= expected ((stage 'verify-load-qns) qn)))))

(deftest rollback-answer-table
  (doseq [[original rollback rolled-back? err]
          [["src" nil true nil]
           ["src" "refused" false "refused"]
           [nil nil false "pre-image unavailable"]]]
    (is (= {:error "load-verify-failed" :load-verify {:load-ok? false} :file "/f.clj"
            :rolled-back? rolled-back? :rollback-error err}
           (payload ((stage 'rollback-answer) {:load-ok? false} "/f.clj" original rollback))))))

(deftest delete-stages
  (let [del {:new-content "new" :deleted-source "(def x 1)" :deleted-lines [3 3]
             :type "def" :name "x"}]
    (is (= {:command "delete-form" :ok true :qn "a/x" :file "/f.clj"
            :deleted-source "(def x 1)" :deleted-lines [3 3] :type "def" :name "x"
            :mode :indexed}
           ((stage 'delete-answer) "a/x" "/f.clj" del :indexed)))
    (is (= {:path "/f.clj" :content "new" :fn-name "a/x" :scope "p"
            :requester :carto-delete-form :expected-hash "h"
            :deleted-forms [{:qn "a/x" :target-line 3 :deleted-lines [3 3]}]}
           ((stage 'delete-write-event)
            {:qn "a/x" :pid "p" :file "/f.clj" :target-line 3 :pre-hash "h"} del)))))

(deftest unresolved-delete-message-table
  (doseq [[diag expected]
          [[{} "Could not resolve qn: a/x — run `carto scan` to index the project, or pass :file for single-file mode (KG-free)."]
           [{:resolved/miss :resolved/index-stale :resolved/data {:hint "rescan"}}
            "Could not resolve qn: a/x — index-stale (rescan) — run `carto scan` to index the project, or pass :file for single-file mode (KG-free)."]]]
    (is (= expected ((stage 'unresolved-delete-message) "a/x" diag)))))

(deftest address-splice-lines-table
  (is (= [4 9] ((stage 'address-splice-lines) {:address {:syntax {:line 4 :end-line 9}}})))
  (is (= [nil nil] ((stage 'address-splice-lines) {}))))

(deftest address-write-plan-blank-body
  (is (= {:error :carto/refused
          :message "Provide 'new-body' — the replacement form source string"}
         ((stage 'address-write-plan) {:file "/f.clj" :new-body ""} "@x~y"))))

(deftest dispatch-file-write!-table
  (doseq [[label dispatch expected]
          [["landed" (constantly {:effects {}})
            (r/ok (r/ok {:effects {}}))]
           ["event shape" (fn [v] {:effects {} :seen v})
            (r/ok (r/ok {:effects {} :seen [:file/write {:path "/f.clj"}]}))]
           ["nil ctx" (constantly nil)
            {:error :carto/refused
             :message (str "carto write failed, nothing written: no :file/write handler is"
                           " registered (dispatch-sync answered nil). Load carto-editing events.")}]
           ["throw" (fn [_] (throw (ex-info "disk full" {})))
            {:error :carto/refused
             :message "carto write failed, nothing written: the :file/write handler threw (disk full)"}]
           ["conflict" (constantly conflict-ctx)
            {:error :carto/refused :message "carto write refused: stale"}]]]
    (testing label
      (is (= expected ((stage 'dispatch-file-write!) dispatch :test/failed {:path "/f.clj"}))))))

(deftest with-dispatch-hands-the-bound-dispatcher-to-f
  (binding [fo/*file-write-dispatch* (constantly :dispatched)]
    (is (= :dispatched ((stage 'with-dispatch) #(%  :event))))))

(deftest land-address-splice!-table
  (let [land (stage 'land-address-splice!)
        file (temp-file! "(def a 1)\n")
        plan {:source "(def a 1)\n" :splice {:source "(def a 2)\n"}}]
    (testing "preview answers the new content and writes nothing"
      (is (= {:a 1 :new-content "(def a 2)\n"}
             (payload (land {:file file :preview? true} :req {:a 1} plan))))
      (is (= "(def a 1)\n" (slurp file))))
    (testing "write dispatches the splice with the pre-image hash"
      (let [seen (atom nil)]
        (binding [fo/*file-write-dispatch* (fn [[_ event]] (reset! seen event) {:effects {}})]
          (is (= {:a 1 :write-mode "indexed"}
                 (payload (land {:file file :preview? false} :req {:a 1} plan)))))
        (is (= {:path file :content "(def a 2)\n" :requester :req
                :expected-hash (fg/content-hash "(def a 1)\n")}
               (dissoc @seen :scope)))))
    (testing "a refused write answers the refusal"
      (binding [fo/*file-write-dispatch* (constantly conflict-ctx)]
        (is (= {:error "carto write refused: stale"}
               (payload (land {:file file :preview? false} :req {:a 1} plan))))))))

(def ^:private two-forms "(ns t)\n\n(defn a [] 1)\n\n(defn b [] 2)\n")

(deftest locked-delete-table
  (let [locked-delete (stage 'locked-delete)]
    (testing "mode nil previews without :mode and keeps the file"
      (let [file (temp-file! two-forms)
            p    (payload (locked-delete file {:qn "t/a" :preview? true} nil))]
        (is (= "delete-form" (:command p)))
        (is (not= "fallback" (:mode p)))
        (is (= two-forms (slurp file)))))
    (testing ":fallback deletes the form and tags the answer"
      (let [file (temp-file! two-forms)
            p    (payload (locked-delete file {:qn "t/a"} :fallback))]
        (is (= ["delete-form" "fallback"] [(:command p) (:mode p)]))
        (is (not (.contains ^String (slurp file) "(defn a")))
        (is (.contains ^String (slurp file) "(defn b [] 2)"))))
    (testing "a missing form answers the op's error"
      (let [file (temp-file! two-forms)]
        (is (string? (:error (payload (locked-delete file {:qn "t/zz"} nil)))))))))

(deftest delete-guard-table
  (let [guard (stage 'delete-guard)
        one   (temp-file! two-forms)
        dup   (temp-file! "(ns t)\n\n(defn a [] 1)\n\n(defn a [] 2)\n")]
    (doseq [[label pid file line check]
            [["no refusal" "no-such-project" one nil #(= (r/ok nil) %)]
             ["coordinate skips the ambiguity guard" "no-such-project" dup 3 #(= (r/ok nil) %)]
             ["ambiguous name refuses" "no-such-project" dup nil
              #(and (= :carto/refused (:error %))
                    (.startsWith ^String (:message %) "delete-form refused"))]
             ["outside the scope checkout refuses" "/nonexistent-carto-root" one nil
              #(and (= :carto/refused (:error %))
                    (.startsWith ^String (:message %) "delete-form refused (data-safety)"))]]]
      (testing label
        (is (check (guard pid "t/a" file line)))))))

(deftest indexed-delete-plan!-holds-the-pre-image
  (let [plan! (stage 'indexed-delete-plan!)
        file  (temp-file! two-forms)
        held  (atom {})]
    (binding [op-facts/*pre-images* held]
      (let [res (plan! "no-such-project" "t/a" file nil)]
        (is (r/ok? res))
        (is (= (fg/content-hash two-forms) (get-in res [:ok :pre-hash])))
        (is (not (.contains ^String (get-in res [:ok :del :new-content]) "(defn a")))))
    (is (= {file two-forms} @held))
    (is (= two-forms (slurp file)) "the plan writes nothing")
    (is (r/err? (plan! "no-such-project" "t/zz" file nil)))))

(deftest write-insert!-table
  (let [write-insert! (stage 'write-insert!)
        file   (temp-file! "(ns t)\n")
        target {:file file :pid "no-such-project" :pre-hash "h0"
                :new-content "(ns t)\n\n(def x 1)\n"
                :bundle {:kg-plan {:kg.tx/id "tx-1"} :summaries {:kg-summary "s"}}
                :base {:ok true :command "insert-form" :file file}}]
    (testing "landed write answers base, summaries and landed fields"
      (let [seen (atom nil)]
        (binding [fo/*file-write-dispatch* (fn [[_ event]] (reset! seen event) {:effects {}})]
          (let [p (payload (write-insert! target))]
            (is (= [true "insert-form" "s" false]
                   [(:ok p) (:command p) (:kg-summary p) (:reprojection-owed? p)]))))
        (is (= {:path file :content "(ns t)\n\n(def x 1)\n" :scope "no-such-project"
                :kg-tx-id "tx-1" :requester :carto-insert-form :expected-hash "h0"}
               @seen))))
    (testing "refused write answers the refusal"
      (binding [fo/*file-write-dispatch* (constantly conflict-ctx)]
        (is (= {:error "carto write refused: stale"} (payload (write-insert! target))))))))

(defn- recording-verifier
  "A *load-verifier* stand-in answering `lv` and recording each call's args."
  [calls lv]
  (fn [& args] (swap! calls conj (vec args)) lv))

(deftest verify-load!-table
  (let [verify-load! (stage 'verify-load!)]
    (testing "a passing load merges :load-verify"
      (let [file  (temp-file! "post")
            calls (atom [])]
        (binding [fo/*load-verifier* (recording-verifier calls {:load-ok? true})]
          (is (= {:ok true :file file :load-verify {:load-ok? true}}
                 (payload (verify-load! {:qn "a/b"} (common/text-result {:ok true :file file}) file)))))
        (is (= [[[file] ["a/b"] {:pre-images {} :repair-aliases? false}]] @calls))))
    (testing "a failed load without rollback still merges"
      (let [file (temp-file! "post")]
        (binding [fo/*load-verifier* (constantly {:load-ok? false})]
          (is (= {:ok true :file file :load-verify {:load-ok? false}}
                 (payload (verify-load! {:qn "@x~y"} (common/text-result {:ok true :file file}) file)))))))
    (testing "a failed load with rollback restores the held pre-image and reloads"
      (let [file  (temp-file! "post")
            calls (atom [])]
        (binding [op-facts/*pre-images* (atom {file "orig"})
                  fo/*load-verifier* (recording-verifier calls {:load-ok? false})]
          (is (= {:error "load-verify-failed" :load-verify {:load-ok? false} :file file
                  :rolled-back? true :rollback-error nil}
                 (payload (verify-load! {:qn "a/b" :rollback-on-load-fail? true}
                                        (common/text-result {:ok true :file file}) file)))))
        (is (= "orig" (slurp file)))
        (is (= [[file] ["a/b"] {:pre-images {file "orig"} :repair-aliases? false}]
               (first @calls)))
        (is (= [[[file]]] (vec (rest @calls))))))))

(deftest rollback-write!-table
  (let [rollback-write! (stage 'rollback-write!)]
    (testing "no pre-image: nothing written, no reload"
      (let [file  (temp-file! "post")
            calls (atom [])]
        (binding [fo/*load-verifier* (recording-verifier calls {:load-ok? true})]
          (is (= {:error "load-verify-failed" :load-verify {:load-ok? false} :file file
                  :rolled-back? false :rollback-error "pre-image unavailable"}
                 (payload (rollback-write! {:load-ok? false} file nil (fg/file-hash file))))))
        (is (= "post" (slurp file)))
        (is (= [] @calls))))
    (testing "a file changed since the write is not rolled back"
      (let [file  (temp-file! "post")
            calls (atom [])]
        (binding [fo/*load-verifier* (recording-verifier calls {:load-ok? true})]
          (let [p (payload (rollback-write! {:load-ok? false} file "orig" (fg/content-hash "other")))]
            (is (false? (:rolled-back? p)))
            (is (.startsWith ^String (:rollback-error p) "carto write refused:"))))
        (is (= "post" (slurp file)))
        (is (= [] @calls))))))
