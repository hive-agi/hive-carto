(ns hive-carto.cartography.formulas.verification-process-test
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.formulas.verification-process :as subject]
            [hive-carto.cartography.formulas.verification-containment :as containment])
  (:import [java.io File]
           [java.nio.file FileVisitOption Files LinkOption Path Paths]
           [java.nio.file.attribute FileAttribute]))

(defn- path-of
  ^Path [value]
  (Paths/get (str value) (make-array String 0)))

(defn- java-path
  []
  (str (.toRealPath
        (path-of (str (File. (System/getProperty "java.home")
                            "bin/java")))
        (make-array LinkOption 0))))

(defn- runtime-classpath-entries
  []
  (->> (str/split
        (System/getProperty "java.class.path")
        (re-pattern
         (java.util.regex.Pattern/quote File/pathSeparator)))
       (filter #(re-find
                 #"/org/clojure/(clojure|spec\.alpha|core\.specs\.alpha)/"
                 %))
       (map #(str (.toRealPath (path-of %)
                              (make-array LinkOption 0))))
       distinct
       vec))

(defn- create-session!
  []
  (let [root (Files/createTempDirectory
              subject/verification-temp-prefix
              (make-array FileAttribute 0))
        output (.resolve root "output")
        marker (.resolve root subject/verification-marker-name)
        token (str (random-uuid))]
    (Files/createDirectories output (make-array FileAttribute 0))
    (spit (str marker) (pr-str {:token token}))
    {:root (str root)
     :output-root (str output)
     :marker (str marker)
     :token token}))

(defn- delete-session!
  [{:keys [root]}]
  (let [root (path-of root)]
    (when (Files/exists root (make-array LinkOption 0))
      (with-open [paths (Files/walk root (make-array FileVisitOption 0))]
        (doseq [^Path path
                (reverse
                 (sort-by #(.getNameCount ^Path %)
                          (iterator-seq (.iterator paths))))]
          (Files/deleteIfExists path))))))

(defn- request-for
  ([session expression]
   (request-for session expression {}))
  ([{:keys [root output-root marker token]} expression overrides]
   (let [java (java-path)
         entries (runtime-classpath-entries)]
     (merge
      {:invocation
       {:java java
        :jvm-opts []
        :classpath (mapv (fn [path] {:path path :provenance :host-runtime})
                         entries)
        :main {:mode :clojure-eval :expr expression}
        :request "request.edn"
        :response "output/response.edn"
        :cwd {:path root :provenance :session}
        :capabilities #{}}
       :cwd root
       :owned-root root
       :writable-output-root output-root
       :ownership-marker marker
       :ownership-token token
       :read-only-mounts
       (into [{:path java :provenance :java-runtime}]
             (map (fn [path]
                    {:path path :provenance :tool-classpath}))
             entries)
       :timeout-ms 30000
       :stdout-limit-bytes 65536
       :stderr-limit-bytes 65536
       :required-capabilities #{:sandbox/os}}
      overrides))))

(def real-process
  (delay (subject/bubblewrap-process)))

;; ── the concretion gate ─────────────────────────────────────────────────────
;;
;; Two tiers live in this ns, and conflating them is what made CI red:
;;
;;   CONTRACT tier   — asserts IVerificationProcess's contract through a stub.
;;                     Depends on no binary, so it runs everywhere, CI included.
;;   CONFORMANCE tier— asserts the REAL bubblewrap adapter honours that contract.
;;                     Needs /usr/bin/bwrap, a kernel that permits user
;;                     namespaces, and a real java sentinel. A runner without
;;                     them is not a failing build; it is a host that cannot
;;                     make the observation.
;;
;; Constructing the adapter is safe without the binary — the probe is a delay —
;; so this gate is total.

(def ^:private sandbox-available?
  (delay
    (boolean
     (contains? (:provided (subject/process-capabilities @real-process))
                subject/sandbox-capability))))

(defn- skip-without-sandbox
  [t]
  (println (str "SKIP [verification-process] " t
                " — host provides no OS sandbox (bubblewrap absent or"
                " user namespaces denied). The contract this demonstrates is"
                " covered against a stub adapter in the same ns."))
  true)

(defn- stub-process
  "In-process IVerificationProcess returning `result` from run-verification!.

   The point of a stub here is NOT to re-prove sandboxing — it cannot. It is to
   pin that `execute!`'s validate-then-capability-gate pipeline hands the
   adapter's result back unaltered, which is the half of the contract every
   adapter shares and which previously only the real sandbox exercised."
  ([result] (stub-process result (atom false)))
  ([result called?]
   (reify subject/IVerificationProcess
     (process-capabilities [_]
       {:provided #{subject/sandbox-capability}
        :backend :stub
        :probe {:status :ok}})
     (execution-view [_ context]
       (subject/identity-execution-view context))
     (run-verification! [_ _]
       (reset! called? true)
       result))))

(deftest execution-view-is-stable-and-path-segment-safe
  (let [session (create-session!)]
    (try
      (let [view (subject/execution-view @real-process session)
            nested (str (:root session) "/src/example/core.clj")]
        (is (= "/work/session" (:guest-root view)))
        (is (= "/work/session/output" (:guest-output view)))
        (is (= "/tmp" (:guest-tmp view)))
        (is (= "/work/session/src/example/core.clj"
               (subject/project-owned-path view nested)))
        (is (thrown-with-msg?
             clojure.lang.ExceptionInfo
             #"escapes execution view"
             (subject/project-owned-path
              view
              (str (:root session) "-collision/file.clj")))))
      (finally
        (delete-session! session)))))

(deftest bubblewrap-command-is-compiled-from-the-invocation
  (let [session (create-session!)]
    (try
      (let [request (:ok (subject/validate-request
                          (request-for session "(println :unused)")))
            environment (subject/sanitized-environment (:root session))
            argv (subject/bubblewrap-command "/usr/bin/bwrap" request environment)
            sep (.indexOf ^java.util.List argv "--")
            sandbox-args (subvec argv 0 sep)
            launch (subvec argv (inc sep))]
        (testing "the worker launch after -- names NO host session path"
          (is (not-any? #(str/includes? % (:root session)) launch)))
        (testing "the boundary owns tmpdir/home, injected right after java"
          (is (= (str "-Djava.io.tmpdir=" subject/sandbox-private-tmp) (nth launch 1)))
          (is (str/starts-with? (nth launch 2) "-Duser.home=/work/session")))
        (testing "every external classpath entry is bound once, at a /opt/hive/cp guest"
          (let [binds (->> (partition 3 1 sandbox-args)
                           (filter #(= "--ro-bind" (first %)))
                           (map rest))
                cp-guests (set (keep (fn [[_ g]] (when (str/starts-with? g "/opt/hive/cp/") g))
                                     binds))]
            (is (= (count (get-in request [:invocation :classpath])) (count cp-guests)))
            (is (every? (fn [g] (some #(str/includes? % g) launch)) cp-guests)
                "the launch classpath names exactly the guests it was bound at")))
        (testing "prlimit is NOT inside the sandbox argv; it wraps from outside"
          (is (not-any? #(str/includes? % "prlimit") argv)))
        (testing "a plan that asks for the network is refused, not silently unshared"
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unshares the network"
                                (subject/bubblewrap-command
                                 "/usr/bin/bwrap"
                                 (assoc-in request [:invocation :capabilities] #{:network})
                                 environment)))))
      (finally
        (delete-session! session)))))

(deftest ^:integration bubblewrap-isolates-environment-cwd-and-writable-scope
  (if-not @sandbox-available?
    (skip-without-sandbox "bubblewrap-isolates-environment-cwd-and-writable-scope")
    (let [session (create-session!)]
      (try
        (let [view (subject/execution-view @real-process session)
              expression
              (str
               "(prn {:cwd (System/getProperty \"user.dir\")"
               " :home-prop (System/getProperty \"user.home\")"
               " :tmp-prop (System/getProperty \"java.io.tmpdir\")"
               " :env (into {} (System/getenv))"
               " :host-visible (.exists (java.io.File. "
               (pr-str (:root session))
               "))"
               " :root-write (try (spit \"/work/session/forged\" \"x\")"
               "                  :writable (catch Throwable _ :read-only))"
               " :marker-write (try (spit \"/work/session/.hive-formula-verification.edn\" \"x\")"
               "                    :writable (catch Throwable _ :read-only))"
               " :output-write (try (spit "
               (pr-str (str (:guest-output view) "/probe"))
               " \"ok\") :writable (catch Throwable _ :read-only))})")
              request (request-for session expression)
              result (subject/execute! @real-process request)]
          (is (r/ok? result) (pr-str result))
          (when (r/ok? result)
            (let [observed (edn/read-string (get-in result [:ok :stdout]))
                  environment (:env observed)
                  sandbox (get-in result [:ok :sandbox])]
              (is (= "/work/session" (:cwd observed)))
              (is (= "/work/session/sandbox-home" (:home-prop observed)))
              (is (= "/tmp" (:tmp-prop observed)))
              (is (= subject/allowed-environment-keys
                     (set (keys environment))))
              (is (= "/work/session/sandbox-home"
                     (get environment "HOME")))
              (is (= "/tmp" (get environment "TMPDIR")))
              (is (not-any? #(contains? environment %)
                            subject/forbidden-environment-keys))
              (is (false? (:host-visible observed)))
              (is (= :read-only (:root-write observed)))
              (is (= :read-only (:marker-write observed)))
              (is (= :writable (:output-write observed)))
              (is (Files/exists
                   (.resolve (path-of (:output-root session)) "probe")
                   (make-array LinkOption 0)))
              (is (= {:guest-root "/work/session"
                      :guest-output "/work/session/output"
                      :guest-tmp "/tmp"
                      :root-read-only? true
                      :writable-scope :dedicated-output-channel}
                     (:workspace sandbox)))
              (is (= (count (:read-only-mounts request))
                     (get-in sandbox [:mount-provenance :entry-count])))
              (is (false?
                   (get-in sandbox [:mount-provenance :broad-mounts]))))))
        (finally
          (delete-session! session))))))

(deftest ^:integration capability-probe-requires-real-java-sentinel
  (if-not @sandbox-available?
    (skip-without-sandbox "capability-probe-requires-real-java-sentinel")
    (let [report (subject/process-capabilities @real-process)]
      ;; :sandbox/os is the floor this test has always pinned. :sandbox/cgroup
      ;; is additive — a host that can delegate cgroup memory/pids reports it
      ;; too — so assert containment-of, not equality, or a stronger host would
      ;; read as a regression.
      (is (contains? (:provided report) subject/sandbox-capability))
      (is (every? #{subject/sandbox-capability containment/containment-capability}
                  (:provided report))
          "no capability is claimed that this adapter does not implement")
      (is (= :ok (get-in report [:probe :status])))
      (is (re-find #"^bubblewrap [0-9]" (:version report)))
      (testing "the containment sub-report is always present, available or not"
        (let [sub (:containment report)]
          (is (contains? sub :available?))
          (is (= (contains? (:provided report)
                            containment/containment-capability)
                 (true? (:available? sub)))
              "the capability is claimed exactly when the probe says it works"))))))

(deftest capability-probe-reports-an-absent-binary
  (testing "no sandbox on the host is EVIDENCE, not an error — this needs no binary"
    (let [unavailable (subject/bubblewrap-process
                       {:binary "/tmp/hive-verification-missing/bwrap"
                        :allow-custom-binary? true})
          report      (subject/process-capabilities unavailable)]
      (is (empty? (:provided report)))
      (is (= :binary-unavailable (get-in report [:probe :reason]))))))

(deftest port-contract-shortfalls-survive-the-capability-gate
  (testing "execute! hands an adapter's shortfall back unaltered"
    (let [session (create-session!)]
      (try
        (let [request (request-for session "(println :unused)")
              bounded (r/err :formula/verification-output-incomplete
                             {:shortfall :process/output-bounded
                              :stdout-truncated? true
                              :stderr-truncated? true
                              :stdout-bytes-seen 2048
                              :stderr-bytes-seen 3072})
              timed-out (r/err :formula/verification-process-timeout
                               {:shortfall :process/timeout
                                :termination-evidence
                                {:attempts [{:root-alive-after false
                                             :descendants-alive-after 0}
                                            {:root-alive-after false
                                             :descendants-alive-after 0}]}})]
          (testing "bounded output"
            (let [result (subject/execute! (stub-process bounded) request)]
              (is (= :formula/verification-output-incomplete (:error result)))
              (is (= :process/output-bounded (:shortfall result)))
              (is (:stdout-truncated? result))
              (is (:stderr-truncated? result))
              (is (= 2048 (:stdout-bytes-seen result)))
              (is (= 3072 (:stderr-bytes-seen result)))))
          (testing "timeout evidence"
            (let [result (subject/execute! (stub-process timed-out) request)
                  attempts (get-in result [:termination-evidence :attempts])]
              (is (= :formula/verification-process-timeout (:error result)))
              (is (= :process/timeout (:shortfall result)))
              (is (= 2 (count attempts)))
              (is (every? false? (map :root-alive-after attempts)))
              (is (zero? (:descendants-alive-after (last attempts)))))))
        (finally
          (delete-session! session))))))

(deftest port-contract-a-valid-request-reaches-the-adapter
  (testing "the gate is not a wall: a well-formed request is passed through"
    (let [session (create-session!)
          called? (atom false)]
      (try
        (let [result (subject/execute!
                      (stub-process (r/ok {:exit 0 :stdout "" :stderr ""})
                                    called?)
                      (request-for session "(println :unused)"))]
          (is (r/ok? result) (pr-str result))
          (is (true? @called?)
              "run-verification! must be invoked once validation and the
               capability check both pass — otherwise the gated tests above
               would be vacuous everywhere the sandbox is absent"))
        (finally
          (delete-session! session))))))

(deftest ^:integration bounded-drains-preserve-separate-stream-evidence
  (if-not @sandbox-available?
    (skip-without-sandbox "bounded-drains-preserve-separate-stream-evidence")
    (let [session (create-session!)]
      (try
        (let [expression
              "(do (print (apply str (repeat 2048 \"o\"))) (flush)
                 (binding [*out* *err*]
                   (print (apply str (repeat 3072 \"e\")))
                   (flush)))"
              result
              (subject/execute!
               @real-process
               (request-for session expression
                            {:stdout-limit-bytes 64
                             :stderr-limit-bytes 96}))]
          (is (= :formula/verification-output-incomplete (:error result)))
          (is (= :process/output-bounded (:shortfall result)))
          (is (:stdout-truncated? result))
          (is (:stderr-truncated? result))
          (is (<= 2048 (:stdout-bytes-seen result)))
          (is (<= 3072 (:stderr-bytes-seen result))))
        (finally
          (delete-session! session))))))

(deftest ^:integration timeout-terminates-descendant-tree-before-late-write
  (if-not @sandbox-available?
    (skip-without-sandbox "timeout-terminates-descendant-tree-before-late-write")
    (let [session (create-session!)]
      (try
        (let [view (subject/execution-view @real-process session)
              host-late (.resolve (path-of (:output-root session)) "late")
              guest-late (str (:guest-output view) "/late")
              child-code
              (str "(do (Thread/sleep 1200) (spit "
                   (pr-str guest-late)
                   " \"escaped\"))")
              parent-code
              (str
               "(let [cmd [(str (System/getProperty \"java.home\") \"/bin/java\")"
               " \"-cp\" (System/getProperty \"java.class.path\")"
               " \"clojure.main\" \"-e\" "
               (pr-str child-code)
               "] _ (.start (ProcessBuilder. cmd))]"
               " (Thread/sleep 60000))")
              result
              (subject/execute!
               @real-process
               (request-for session parent-code {:timeout-ms 300}))]
          (is (= :formula/verification-process-timeout (:error result)))
          (is (= :process/timeout (:shortfall result)))
          (let [attempts (get-in result [:termination-evidence :attempts])]
            (is (= 2 (count attempts)))
            (is (every? false? (map :root-alive-after attempts)))
            (is (zero? (:descendants-alive-after (last attempts)))))
          (Thread/sleep 1500)
          (is (not (Files/exists host-late (make-array LinkOption 0)))))
        (finally
          (delete-session! session))))))

(deftest closed-request-exact-mounts-and-capability-refusal
  (let [session (create-session!)
        called? (atom false)
        unavailable
        (reify subject/IVerificationProcess
          (process-capabilities [_]
            {:provided #{}
             :backend :test
             :probe {:status :unavailable}})
          (execution-view [_ context]
            (subject/identity-execution-view context))
          (run-verification! [_ _]
            (reset! called? true)
            (r/ok {:exit 0})))
        request (request-for session "(println :unreachable)")]
    (try
      (testing "closed schema and exact command-derived mount manifest"
        (is (= :formula/verification-request-invalid
               (:error
                (subject/validate-request
                 (assoc request :environment {"SECRET" "value"})))))
        (is (= :formula/verification-request-invalid
               (:error
                (subject/validate-request
                 (update request :read-only-mounts pop)))))
        (is (= :formula/verification-request-invalid
               (:error
                (subject/validate-request
                 (assoc request :cwd
                        (System/getProperty "java.io.tmpdir")))))))
      (testing "capability refusal happens before the adapter run method"
        (let [result (subject/execute! unavailable request)]
          (is (= :formula/verification-capability-shortfall
                 (:error result)))
          (is (= :sandbox/os (:shortfall result)))
          (is (false? @called?))))
      (testing "writable output channels must start empty"
        (spit (str (File. (:output-root session) "preexisting")) "x")
        (is (= :formula/verification-request-invalid
               (:error (subject/validate-request request)))))
      (finally
        (delete-session! session)))))

(deftest recursive-mount-sealing-refuses-unix-sockets
  (let [session (create-session!)
        tree (.resolve (path-of (:root session)) "classpath-tree")
        socket (.resolve tree "escape.sock")]
    (try
      (Files/createDirectories tree (make-array FileAttribute 0))
      (with-open [server
                  (java.nio.channels.ServerSocketChannel/open
                   java.net.StandardProtocolFamily/UNIX)]
        (.bind server (java.net.UnixDomainSocketAddress/of socket))
        (let [request
              (-> (request-for session "(println :unreachable)")
                  (update-in [:invocation :classpath]
                             conj {:path (str tree) :provenance :host-runtime})
                  (update :read-only-mounts
                          conj
                          {:path (str tree)
                           :provenance :tool-classpath}))
              result (subject/validate-request request)]
          (is (= :formula/verification-request-invalid
                 (:error result)))
          (is (= :unsupported-file-type
                 (get-in result [:data :reason])))))
      (finally
        (delete-session! session)))))
(deftest runtime-link-mounts-follow-out-of-image-symlinks
  (testing "a distro JDK image whose conf/ links into /etc gets exact mounts"
    (let [session (create-session!)
          base (path-of (:root session))
          image (.resolve base "jdk")
          etc (.resolve base "etc-jdk")
          mounted (.resolve base "mounted-lib")
          mk-dir! #(Files/createDirectories % (make-array FileAttribute 0))
          link! #(Files/createSymbolicLink %1 %2 (make-array FileAttribute 0))]
      (try
        (mk-dir! (.resolve image "conf/security"))
        (mk-dir! (.resolve image "lib"))
        (mk-dir! (.resolve etc "security"))
        (mk-dir! mounted)
        (spit (str (.resolve etc "security/java.security")) "x")
        (spit (str (.resolve etc "net.properties")) "x")
        (spit (str (.resolve mounted "libz.so")) "x")
        (spit (str (.resolve image "lib/modules")) "x")
        ;; out-of-image, existing: must be mounted
        (link! (.resolve image "conf/security/java.security")
               (.resolve etc "security/java.security"))
        (link! (.resolve image "conf/net.properties")
               (path-of "../../etc-jdk/net.properties"))
        ;; inside the image: already covered by the image mount
        (link! (.resolve image "lib/modules.link") (path-of "modules"))
        ;; under an already-mounted runtime root: no duplicate mount
        (link! (.resolve image "lib/libz.so") (.resolve mounted "libz.so"))
        ;; dangling on the host too: nothing to mount
        (link! (.resolve image "lib/missing") (.resolve etc "missing"))
        (let [mounts (subject/runtime-link-mounts (str image) [(str mounted)])]
          (is (= #{(str (.resolve etc "security/java.security"))
                   (str (.resolve etc "net.properties"))}
                 (set (map :target mounts))))
          (is (every? #(= (:target %) (:source %)) mounts)
              "source is the real path; target is where the link points"))
        (is (= [] (subject/runtime-link-mounts
                   (str (.resolve base "absent")) [])))
        (finally
          (delete-session! session))))))

(deftest ^:integration sandboxed-jvm-initialises-java-security
  (if-not @sandbox-available?
    (skip-without-sandbox "sandboxed-jvm-initialises-java-security")
    (let [session (create-session!)]
      (try
        (let [expression
              (str "(prn {:uuid (string? (str (java.util.UUID/randomUUID)))"
                   " :providers (count (java.security.Security/getProviders))})")
              result (subject/execute! @real-process
                                       (request-for session expression))]
          (is (r/ok? result) (pr-str result))
          (when (r/ok? result)
            (let [observed (edn/read-string (get-in result [:ok :stdout]))]
              (is (true? (:uuid observed)))
              (is (pos? (:providers observed))))))
        (finally
          (delete-session! session))))))

;; ── hard containment (cgroup scope) ──────────────────────────────────────
;;
;; Same two-tier discipline as above. The CONTRACT tier pins the capability gate
;; and the shape of the evidence with stub adapters and needs no systemd. The
;; CONFORMANCE tier runs a real contained process and self-skips on a host
;; without a user manager.

(deftest containment-is-a-requestable-capability
  (testing "a request may ask for :sandbox/cgroup on top of :sandbox/os"
    (let [session (create-session!)]
      (try
        (let [request (request-for session "(println :unused)"
                                   {:required-capabilities
                                    #{:sandbox/os :sandbox/cgroup}})]
          (is (r/ok? (subject/validate-request request))))
        (finally (delete-session! session)))))
  (testing ":sandbox/os cannot be traded away for the cage"
    (let [session (create-session!)]
      (try
        (let [request (request-for session "(println :unused)"
                                   {:required-capabilities
                                    #{:sandbox/cgroup}})]
          (is (= :formula/verification-request-invalid
                 (:error (subject/validate-request request)))))
        (finally (delete-session! session)))))
  (testing "an unrecognised capability is still refused"
    (let [session (create-session!)]
      (try
        (let [request (request-for session "(println :unused)"
                                   {:required-capabilities
                                    #{:sandbox/os :sandbox/teleport}})]
          (is (= :formula/verification-request-invalid
                 (:error (subject/validate-request request)))))
        (finally (delete-session! session))))))

(deftest requested-containment-shortfalls-fail-closed
  (testing "asking for :sandbox/cgroup without an adapter is a shortfall, not a downgrade"
    (let [session (create-session!)]
      (try
        (let [result (subject/execute!
                      (subject/bubblewrap-process {:containment false})
                      (request-for session "(println :unreachable)"
                                   {:required-capabilities
                                    #{:sandbox/os :sandbox/cgroup}}))]
          (is (= :formula/verification-capability-shortfall (:error result)))
          (is (= :sandbox/cgroup (:shortfall result))
              "the shortfall names containment, not the OS sandbox")
          ;; A host without bubblewrap (CI) lacks the OS sandbox too, and the
          ;; missing set must say so rather than hide it.
          (is (= (if @sandbox-available?
                   #{:sandbox/cgroup}
                   #{:sandbox/os :sandbox/cgroup})
                 (:missing-capabilities result))))
        (finally (delete-session! session)))))
  (testing "the same host still serves an uncontained request when it is not asked for"
    ;; executes a real sandboxed JVM, so it is conformance-tier work
    (let [session (create-session!)]
      (try
        ;; containment false ⇒ :sandbox/os only is still satisfiable, so the gate
        ;; must let it through rather than refusing every run. :integration
        ;; because it actually executes a sandboxed JVM.
        (let [result (subject/execute!
                      (subject/bubblewrap-process {:containment false})
                      (request-for session "(println :ok)"))]
          (if @sandbox-available?
            (is (r/ok? result) (pr-str result))
            (is (= :formula/verification-capability-shortfall (:error result)))))
        (finally (delete-session! session))))))

(deftest containment-evidence-never-claims-what-it-did-not-enforce
  (testing "an absent adapter reports :enforced nil with a reason, not silence"
    (let [process (subject/bubblewrap-process {:containment false})
          report (subject/process-capabilities process)]
      (is (not (contains? (:provided report) :sandbox/cgroup)))
      (is (false? (get-in report [:containment :available?])))
      (is (= :no-containment-adapter (get-in report [:containment :reason])))))
  (testing "a probe that throws is reported unavailable, never propagated"
    (let [out (subject/containment-report
               (reify hive-carto.cartography.formulas.verification-containment/IContainment
                 (probe [_] (throw (ex-info "boom" {})))
                 (contain-command [_ _ _ _] nil)
                 (reap! [_ _] nil)))]
      (is (false? (:available? out)))
      (is (= :probe-exception (:reason out)))))
  (testing "a nil adapter is reported, not thrown"
    (is (= :no-containment-adapter
           (:reason (subject/containment-report nil))))))

(deftest ^:integration contained-run-reports-enforced-limits
  (if-not @sandbox-available?
    (skip-without-sandbox "contained-run-reports-enforced-limits")
    (let [session (create-session!)
          process (subject/bubblewrap-process)]
      (try
        (if-not (contains? (:provided (subject/process-capabilities process))
                           :sandbox/cgroup)
          (println (str "SKIP [verification-process] contained-run-reports-"
                        "enforced-limits — host user manager cannot delegate "
                        "cgroup memory/pids; the gate above still pins the "
                        "fail-closed path against a stub."))
          (let [result (subject/execute!
                        process
                        (request-for session "(prn {:ran true})"
                                     {:required-capabilities
                                      #{:sandbox/os :sandbox/cgroup}}))]
            (is (r/ok? result) (pr-str result))
            (when (r/ok? result)
              (let [sandbox (get-in result [:ok :sandbox])
                    containment (:containment sandbox)]
                (is (= "{:ran true}\n" (get-in result [:ok :stdout])))
                (is (= :systemd-user-scope (:backend containment)))
                (is (re-matches #"hive-verify-run-[a-z0-9-]+\.scope"
                                (str (:unit containment))))
                (is (= {:memory-max 1073741824
                        :memory-swap-max 0
                        :tasks-max 512}
                       (:enforced containment))
                    "the evidence names the ceilings that were actually applied")
                (is (= :hard-descendant-bound
                       (get-in sandbox [:limits :containment-strength])))
                (is (= #{:sandbox/os :sandbox/cgroup}
                       (:capabilities sandbox)))))))
        (finally
          (delete-session! session))))))

;; ── memory bomb (conformance) ────────────────────────────────────────────────
;;
;; The worker allocates OFF-HEAP memory (a foreign Arena), which neither -Xmx,
;; MaxDirectMemorySize nor any prlimit ceiling bounds; only the cgroup's
;; MemoryMax does. A discriminating pair: the same bomb run uncontained reaches
;; its 2 GiB target, while inside the scope it dies below the 1 GiB production
;; ceiling and the scope is gone afterwards. Production limits are NOT lowered
;; to make this observable; a host without the headroom to show it self-skips.

(def ^:private bomb-target-mb 2048)

(def ^:private memory-bomb
  (str "(let [arena (java.lang.foreign.Arena/ofAuto) chunk (* 64 1024 1024)]"
       " (loop [held [] mb 0]"
       "  (if (>= mb " bomb-target-mb ") (do (println :done mb) (flush))"
       "   (let [seg (.allocate arena (long chunk))]"
       "     (.fill seg (byte 1)) (println :allocated-mb (+ mb 64)) (flush)"
       "     (recur (conj held seg) (+ mb 64))))))"))

(defn- host-memory-available-mb
  "MemAvailable from /proc/meminfo in MiB, or nil when it cannot be read.
   Read line-wise through NIO: slurp's buffered reader fails on procfs here
   with 'Invalid argument'."
  []
  (try
    (some->> (Files/readAllLines (path-of "/proc/meminfo"))
             (some #(second (re-find #"^MemAvailable:\s+(\d+) kB" %)))
             parse-long
             (#(quot % 1024)))
    (catch Throwable _ nil)))

(defn- last-allocated-mb
  [stdout]
  (or (some->> (re-seq #":allocated-mb (\d+)" (str stdout)) last second parse-long)
      0))

(defn- scope-active?
  [unit]
  (let [process (.start (ProcessBuilder.
                         ^java.util.List
                         [containment/default-systemctl-binary
                          "--user" "is-active" "--quiet" (str unit)]))]
    (.waitFor process)
    (zero? (.exitValue process))))

(deftest ^:integration memory-bomb-is-bounded-by-the-scope
  (let [process (subject/bubblewrap-process)
        available-mb (host-memory-available-mb)
        needed-mb (* 2 bomb-target-mb)
        jdk-feature (.feature (Runtime/version))]
    (cond
      (not @sandbox-available?)
      (skip-without-sandbox "memory-bomb-is-bounded-by-the-scope")

      ;; the worker runs on this same java.home; java.lang.foreign is final
      ;; only from JDK 22, before that it needs --enable-preview
      (< jdk-feature 22)
      (println (str "SKIP [verification-process] memory-bomb-is-bounded-by-"
                    "the-scope: containment cannot be shown, the off-heap bomb "
                    "needs java.lang.foreign (JDK 22+) and this JDK is "
                    jdk-feature "."))

      (not (contains? (:provided (subject/process-capabilities process))
                      :sandbox/cgroup))
      (println (str "SKIP [verification-process] memory-bomb-is-bounded-by-"
                    "the-scope: containment cannot be shown, the host user "
                    "manager does not delegate cgroup memory/pids."))

      (not (and available-mb (>= available-mb needed-mb)))
      (println (str "SKIP [verification-process] memory-bomb-is-bounded-by-"
                    "the-scope: containment cannot be shown, the uncontained "
                    "control needs " needed-mb " MiB available and the host has "
                    (or available-mb "unknown") " MiB. Production limits are "
                    "deliberately not lowered to fit."))

      :else
      (let [uncontained-session (create-session!)
            contained-session (create-session!)]
        (try
          (testing "control: uncontained, the bomb reaches its target"
            (let [result (subject/execute!
                          (subject/bubblewrap-process {:containment false})
                          (request-for uncontained-session memory-bomb))]
              (is (r/ok? result) (pr-str (dissoc result :capability-evidence)))
              (is (= bomb-target-mb
                     (last-allocated-mb (get-in result [:ok :stdout])))
                  "prlimit and JVM flags alone do not bound off-heap memory")))
          (testing "contained, the scope kills it below MemoryMax"
            (let [result (subject/execute!
                          process
                          (request-for contained-session memory-bomb
                                       {:required-capabilities
                                        #{:sandbox/os :sandbox/cgroup}}))
                  run (:ok result)
                  memory-max-mb (quot (:memory-max-bytes
                                       containment/containment-limits)
                                      (* 1024 1024))
                  unit (get-in run [:sandbox :containment :unit])]
              (is (r/ok? result) (pr-str (dissoc result :capability-evidence)))
              (is (not= 0 (:exit run)) "the worker was killed, not finished")
              (is (not (str/includes? (str (:stdout run)) ":done")))
              (is (< (last-allocated-mb (:stdout run)) memory-max-mb)
                  "no allocation was acknowledged at or past MemoryMax")
              (is (= (:memory-max-bytes containment/containment-limits)
                     (get-in run [:sandbox :containment :enforced :memory-max])))
              (is (some? unit))
              (is (not (scope-active? unit))
                  "the scope, and every descendant in it, is gone")))
          (finally
            (delete-session! uncontained-session)
            (delete-session! contained-session)))))))
