(ns hive-carto.cartography.formulas.verification-invocation-test
  "The wiring: `verification/target-java-command` and `verification/java-command`
   build a closed JavaInvocation and compile the worker launch from it, so the
   process request's mount manifest is derived from the SAME projection as the
   argv instead of being scanned back out of it.

   The argv is asserted by SHAPE, never by hardcoded indices: the option count
   is read from `sandbox-jvm-options`, so adding an option cannot silently
   invalidate the test."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.formulas.invocation :as invocation]
            [hive-carto.cartography.formulas.verification :as subject]
            [hive-dsl.result :as r]
            [malli.core :as m])
  (:import [java.nio.file Files LinkOption Paths]
           [java.nio.file.attribute FileAttribute]))

(def target-worker "hive-carto.cartography.formulas.verification-target-worker")
(def tool-worker "hive-carto.cartography.formulas.verification-worker")

(defn- tmp-root []
  (.toRealPath
   (Files/createTempDirectory "hive-formula-verify-swr1114-"
                              (make-array FileAttribute 0))
   (make-array LinkOption 0)))

(defn- mkdirs [^java.nio.file.Path p]
  (Files/createDirectories p (make-array FileAttribute 0))
  (str p))

(defn- session
  "A session whose owned files exist on this host: the temp root is real, its
   name carries the verification prefix the boundary requires, and the output
   channels are its direct children."
  []
  (let [root (tmp-root)]
    {:root (str root)
     :output-roots {:target-verification (mkdirs (.resolve root "target-output"))
                    :tool-verification (mkdirs (.resolve root "tool-output"))}
     :files [{:path (str (.resolve root "sample/core.clj"))
              :relative "sample/core.clj"}]
     :classpath-roots [(str root)]}))

(defn- evidence
  "Classpath evidence as `resolve-target-classpath!` returns it. `entries` may
   be given as [path provenance] pairs; `nil` entries means the evidence carries
   no entry list at all, which is the un-provenanced shape."
  ([project-root] (evidence project-root []))
  ([project-root entries]
   (cond-> {:source :trusted-resolver
            :status :resolved
            :project-root project-root}
     (some? entries)
     (assoc :entries (mapv (fn [[path provenance]]
                             {:path path :provenance provenance})
                           entries)))))

(def ^:private verification-process-mount
  [:map {:closed true}
   [:path :string]
   [:provenance [:enum :java-runtime :materialized-source :worker-control
                 :target-classpath :tool-classpath]]])

(defn- option-count []
  (count subject/sandbox-jvm-options))

(defn- argv-shape
  "The argv split into its modelled slots, computed from the option count."
  [{:keys [command]}]
  (let [n (option-count)
        cp (inc n)]
    {:java (nth command 0)
     :opts (subvec (vec command) 1 cp)
     :cp-flag (nth command cp)
     :classpath (str/split (nth command (inc cp)) #":")
     :launcher (nth command (+ cp 2))
     :main-flag (nth command (+ cp 3))
     :main (nth command (+ cp 4))
     :request (nth command (+ cp 5))
     :response (nth command (+ cp 6))
     :length (count command)}))

(defn- mount-paths [compiled]
  (set (map :path (:read-only-mounts compiled))))

(defn- argv-path-tokens
  "Every path-bearing token the manifest must account for: the executable and
   the classpath entries. Request/response are LOGICAL paths resolved inside the
   session mount."
  [compiled]
  (let [{:keys [classpath java]} (argv-shape compiled)]
    (into #{java} classpath)))

(defn- owned-root [compiled]
  (some #(when (contains? (:roles %) :session) (:host %))
        (get-in compiled [:plan :mounts])))

(defn- paths-agree?
  "The manifest covers exactly the argv's path-bearing tokens EXCEPT the owned
   session root, which the boundary mounts itself (and refuses as a read-only
   row), and no mount is dead weight. The argv and the manifest come from one
   projection, so they cannot disagree."
  [compiled]
  (= (disj (argv-path-tokens compiled) (owned-root compiled))
     (mount-paths compiled)))

(deftest target-command-derives-one-mount-per-host-path
  (let [s (session)
        worker-root (mkdirs (.resolve (Paths/get (:root s) (make-array String 0))
                                      "target-worker"))
        compiled (subject/target-java-command
                  s (evidence (:root s) [[(:root s) :materialized-root]])
                  worker-root)]
    (is (r/ok? compiled) (pr-str (when (r/err? compiled) (:error compiled))))
    (let [compiled (:ok compiled)]
      (testing "the manifest is derived from the projection, not scanned from argv"
        (is (paths-agree? compiled))
        (is (seq (:read-only-mounts compiled)))
        (is (m/validate [:vector verification-process-mount]
                        (:read-only-mounts compiled))))
      (testing "every mount the boundary sees is a provenance it can validate"
        (is (= #{:java-runtime :worker-control}
               (set (map :provenance (:read-only-mounts compiled)))))
        (testing "and the owned root is never a read-only row: the boundary mounts it"
          (is (not-any? #(= (:root s) (:path %)) (:read-only-mounts compiled)))))
      (testing "the argv is the modelled launch form and nothing else"
        (let [shape (argv-shape compiled)]
          (is (= (option-count) (count (:opts shape))))
          (is (= "-cp" (:cp-flag shape)))
          (is (= "clojure.main" (:launcher shape)))
          (is (= "-m" (:main-flag shape)))
          (is (= target-worker (:main shape)))
          (is (= (+ 8 (option-count)) (:length shape)))))
      (testing "the request and response are LOGICAL, resolved in the session"
        (let [{:keys [request response]} (argv-shape compiled)]
          (is (= (str (:root s) "/target-request.edn") request))
          (is (= (str (get-in s [:output-roots :target-verification])
                      "/target-response.edn")
                 response))))
      (testing "the plan's cwd is the session root, and it is ONE mount"
        (let [plan (:plan compiled)]
          (is (= (:root s) (:cwd plan)))
          (is (= #{:classpath :cwd :session}
                 (:roles (first (filter #(= (:root s) (:host %))
                                        (:mounts plan)))))))))))

(deftest tool-command-marks-the-host-classpath-as-host-runtime
  (let [s (session)
        compiled (subject/java-command s (evidence (:root s) []) nil)]
    (is (r/ok? compiled) (pr-str (when (r/err? compiled) (:error compiled))))
    (let [compiled (:ok compiled)]
      (is (paths-agree? compiled))
      (testing "the projection knows which host is the executable, BY ROLE"
        (is (some #(contains? (:roles %) :java)
                  (get-in compiled [:plan :mounts])))
        (testing "and the boundary row for it is :java-runtime (roles stay on the plan)"
          (is (some #(= :java-runtime (:provenance %))
                    (:read-only-mounts compiled)))))
      (testing "the tool classpath is mounted as tool-classpath, not as source"
        (is (some #(= :tool-classpath (:provenance %))
                  (:read-only-mounts compiled))))
      (testing "the worker's own module is the tool worker"
        (is (= tool-worker (:main (argv-shape compiled))))))))

(defn- with-evidence
  "Target classpath evidence whose entries are given."
  [s entries]
  (evidence (:root s) entries))

(deftest an-absent-status-is-positional-not-resolved
  (testing "an entry list with no :status must NOT be treated as trusted"
    (let [s (session)
          absent (dissoc (with-evidence s []) :status)
          compiled (:ok (subject/target-java-command s absent (:root s)))]
      (is (= :positional (get-in compiled [:plan :source]))))))

(deftest a-resolved-status-is-marked-as-evidence
  (let [s (session)
        compiled (:ok (subject/target-java-command
                       s (with-evidence s [[(:root s) :materialized-root]])
                       (:root s)))]
    (is (= :evidence (get-in compiled [:plan :source])))))

(deftest an-unmappable-provenance-class-fails-closed
  (let [s (session)
        compiled (subject/target-java-command
                  s (with-evidence s [[(:root s) :guessed-by-vibes]]) (:root s))]
    (is (r/err? compiled))
    (is (= :formula/classpath-provenance-unmapped (:error compiled)))
    (testing "the shortfall is named, not dropped"
      (is (= [:unmapped-provenance] (map :reason (:reasons compiled)))))))

(deftest an-unclean-evidence-path-fails-closed
  (let [s (session)
        compiled (subject/target-java-command
                  s (with-evidence s [["relative/path" :maven-artifact]]) (:root s))]
    (is (r/err? compiled))
    (is (= :formula/classpath-provenance-unmapped (:error compiled)))
    (is (= [:unclean-path] (map :reason (:reasons compiled))))))

(deftest no-target-classpath-is-still-a-launch
  (testing "an empty classpath is not a refusal: the owned session root is still projected"
    (let [s (session)
          compiled (:ok (subject/target-java-command
                         s (with-evidence s []) (:root s)))]
      (is (some #(= (:root s) (:host %)) (get-in compiled [:plan :mounts])))
      (is (not-any? #(= (:root s) (:path %)) (:read-only-mounts compiled))
          "the boundary mounts the owned root itself, never as a read-only row")
      (testing "and its guest slot carries the session roles, not a classpath slot"
        (is (= #{:classpath :cwd :session}
               (:roles (first (filter #(= (:root s) (:host %))
                                      (get-in compiled [:plan :mounts]))))))))))

(deftest a-network-capability-is-refused-where-the-boundary-cannot-grant-it
  (testing "the boundary models only :sandbox/os, so a :network plan is refused"
    (let [s (session)]
      (is (thrown-with-msg?
           clojure.lang.ExceptionInfo
           #"capabilities the process boundary cannot grant"
           ((var-get #'subject/request-capabilities)
            s {:capabilities #{:network}})))
      (testing "and a plan with no extra capability is answered :sandbox/os"
        (is (= #{:sandbox/os}
               ((var-get #'subject/request-capabilities)
                s {:capabilities #{}})))))))

(deftest output-channel-outside-the-session-is-refused
  (testing "a logical request/response cannot name a path outside the session"
    (let [s (session)]
      (is (r/err? ((var-get #'subject/logical-output-path)
                   (assoc s :output-roots {:tool-verification "/var/tmp/elsewhere"})
                   :tool-verification "response.edn")))
      (is (= "tool-output/response.edn"
             (:ok ((var-get #'subject/logical-output-path)
                   s :tool-verification "response.edn")))))))

;;; ---------------------------------------------------------------------------
;;; Adapter contract: ONE table of conformance cases, executed against every
;;; adapter. A double that does not run the same cases as the real adapter does
;;; not count, so the cases live here and both adapters run them.

(def ^:private contract-cases
  {:cwd-is-session
   (fn [base session]
     {:spec (assoc base :cwd {:path session :provenance :session})
      :expect-roles #{:cwd :session}})

   :session-as-classpath
   (fn [base session]
     {:spec (assoc base :classpath [{:path session :provenance :host-runtime}])
      :expect-refused? true})

   :conflicting-provenance
   (fn [base _]
     {:spec (assoc base :classpath [{:path "/work/project"
                                     :provenance :host-runtime}])
      :expect-refused? true})})

(defn- contract-run
  "Run every contract case for `adapter`; a map of case -> facts."
  [adapter base session]
  (into {}
        (map (fn [[k f]]
               (let [{:keys [spec expect-roles]}
                     (f base session)
                     res (invocation/project spec adapter session)]
                 [k
                  (if (r/err? res)
                    {:refused? true}
                    (let [plan (:ok res)
                          session-mount (first (filter #(= session (:host %))
                                                       (:mounts plan)))]
                      {:refused? false
                       :hosts-unique? (= (count (map :host (:mounts plan)))
                                         (count (set (map :host (:mounts plan)))))
                       :guests-unique? (= (count (map :guest (:mounts plan)))
                                          (count (set (map :guest (:mounts plan)))))
                       :mounts-valid? (every? #(m/validate invocation/MountProjection %)
                                              (:mounts plan))
                       :session-host-in-argv?
                       (boolean (some #(str/includes? % session) (:argv plan)))
                       :cwd-is-the-mount-cwd? (= (:cwd plan) (:cwd session-mount))
                       :roles-agree? (or (nil? expect-roles)
                                         (= expect-roles (:roles session-mount)))}))])))
        contract-cases))

(def ^:private base-invocation
  {:java "/usr/lib/jvm/jdk/bin/java"
   :jvm-opts ["-Xmx256m"]
   :classpath [{:path "/opt/hive/src" :provenance :host-runtime}
               {:path "/work/project/src" :provenance :target-project}]
   :main {:mode :clojure-main :ns 'x.y}
   :request "request.edn"
   :response "response.edn"
   :cwd {:path "/work/project" :provenance :target-project}
   :capabilities #{}})

(def ^:private contract-session "/tmp/hive-session-swr1114")

(defn- assert-contract-laws [facts]
  (testing "one host, one mount; every projection is a valid MountProjection"
    (doseq [[k v] facts :when (not (:refused? v))]
      (is (:hosts-unique? v) (str k " hosts unique"))
      (is (:guests-unique? v) (str k " guests unique"))
      (is (:mounts-valid? v) (str k " mounts valid"))
      (is (:roles-agree? v) (str k " roles agree")))))

(deftest adapter-contract-identity
  (let [facts (contract-run :identity base-invocation contract-session)]
    (testing "identity keeps host paths, so the session path IS in the argv"
      (is (true? (get-in facts [:cwd-is-session :session-host-in-argv?]))))
    (testing "the ambiguous forms are refused"
      (is (true? (get-in facts [:session-as-classpath :refused?])))
      (is (true? (get-in facts [:conflicting-provenance :refused?]))))
    (assert-contract-laws facts)))

(deftest adapter-contract-bubblewrap
  (let [facts (contract-run :bubblewrap base-invocation contract-session)]
    (testing "under bubblewrap NO host session path reaches the argv"
      (is (false? (get-in facts [:cwd-is-session :session-host-in-argv?]))))
    (testing "the same refusals hold"
      (is (true? (get-in facts [:session-as-classpath :refused?])))
      (is (true? (get-in facts [:conflicting-provenance :refused?]))))
    (assert-contract-laws facts)))

(deftest the-two-adapters-agree-on-what-they-refuse
  (let [identity (contract-run :identity base-invocation contract-session)
        bubble (contract-run :bubblewrap base-invocation contract-session)]
    (is (= (set (for [[k v] identity :when (:refused? v)] k))
           (set (for [[k v] bubble :when (:refused? v)] k)))
        "a refusal only one adapter makes means the adapters disagree")))
