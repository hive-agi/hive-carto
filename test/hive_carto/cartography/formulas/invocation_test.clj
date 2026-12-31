(ns hive-carto.cartography.formulas.invocation-test
  "JavaInvocation and MountProjection: the constructor fails closed on every
   launch form it does not model, and the compiled plan gives every host path
   exactly one MountProjection while no host session path reaches the argv."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.formulas.invocation :as inv]
            [hive-dsl.result :as r]
            [hive-test.trifecta :refer [deftrifecta]]
            [malli.core :as m]))

(def base
  "A valid invocation spec."
  {:java "/usr/lib/jvm/jdk/bin/java"
   :jvm-opts ["-Xmx256m" "-XX:MaxMetaspaceSize=128m" "-Xss512k"
              "-XX:ActiveProcessorCount=2" "-XX:+ExitOnOutOfMemoryError"]
   :classpath [{:path "/opt/hive/src" :provenance :host-runtime}
               {:path "/work/project/src" :provenance :target-project}]
   :main {:mode :clojure-main :ns 'hive-carto.cartography.formulas.verification-worker}
   :request "request.edn"
   :response "response.edn"
   :cwd {:path "/work/project" :provenance :target-project}
   :capabilities #{}})

(def session "/tmp/hive-session-4f2a")

(defn construct-verdict
  "Collapse the constructor result of `spec` to :ok or its refusal reasons."
  [spec]
  (let [res (inv/java-invocation spec)]
    (if (r/err? res)
      [:invalid (vec (sort-by pr-str (distinct (map #(or (:reason %) :schema)
                                                    (:reasons res)))))]
      [:ok])))

(def with-opts (fn [opts] (assoc base :jvm-opts opts)))

(def construct-cases
  {:valid base
   :no-opts (with-opts [])
   :argfile (with-opts ["@/tmp/args"])
   :javaagent (with-opts ["-javaagent:/tmp/a.jar"])
   :agentlib (with-opts ["-agentlib:jdwp=transport=dt_socket"])
   :agentpath (with-opts ["-agentpath:/tmp/lib.so"])
   :jar (with-opts ["-jar"])
   :boot-path (with-opts ["-Xbootclasspath/a:/tmp/x.jar"])
   :module-path (with-opts ["--module-path=/tmp/mods"])
   :class-path-opt (with-opts ["-cp"])
   :module-launch (with-opts ["-m"])
   :unknown-opt (with-opts ["-Dfoo=/tmp/bar"])
   :non-string-opt (with-opts [:oops])
   :bad-size (with-opts ["-Xmx256m/../.."])
   :relative-java (assoc base :java "bin/java")
   :traversal-classpath (assoc base :classpath [{:path "/a/../etc" :provenance :host-runtime}])
   :colon-classpath (assoc base :classpath [{:path "/a:/b" :provenance :host-runtime}])
   :empty-classpath (assoc base :classpath [])
   :unknown-provenance (assoc base :classpath [{:path "/a" :provenance :guess}])
   :jar-main (assoc base :main {:mode :jar :ns 'x})
   :extra-key (assoc base :env {"A" "b"})
   :nested-extra (assoc-in base [:cwd :writable] true)
   :host-request (assoc base :request "/tmp/hive-session-4f2a/request.edn")
   :same-file (assoc base :response "request.edn")
   :unknown-capability (assoc base :capabilities #{:root})
   :not-a-map [:java "/x"]})

(deftrifecta java-invocation-fails-closed
  construct-verdict
  {:golden-path "test/golden/formulas/java-invocation-fails-closed.edn"
   :cases construct-cases
   :gen (gen/elements (vals construct-cases))
   :pred (fn [[tag reasons]]
           (or (= :ok tag)
               (and (= :invalid tag) (seq reasons))))
   :num-tests 60
   :mutations [["accepts-everything" (fn [_] [:ok])]
               ["rejects-everything" (fn [_] [:invalid [:schema]])]
               ["options-unchecked"
                (fn [spec]
                  (construct-verdict (cond-> spec (map? spec) (assoc :jvm-opts []))))]]})

(defn plan-facts
  "The facts the provenance law is stated over for `spec` under `adapter`."
  [[spec adapter]]
  (let [res (inv/project spec adapter session)]
    (if (r/err? res)
      {:refused true}
      (let [plan (:ok res)
            hosts (map :host (:mounts plan))
            guests (map :guest (:mounts plan))
            named (concat [(:java spec) (get-in spec [:cwd :path]) session]
                          (map :path (:classpath spec)))]
        {:refused false
         :each-host-once? (= (set named) (set hosts) (set (distinct hosts)))
         :hosts-unique? (= (count hosts) (count (set hosts)))
         :guests-unique? (= (count guests) (count (set guests)))
         :mounts-valid? (every? #(m/validate inv/MountProjection %) (:mounts plan))
         :session-host-in-argv? (boolean (some #(str/includes? % session) (:argv plan)))
         :argv-paths-are-guest?
         (every? (fn [token]
                   (or (not (str/starts-with? token "/"))
                       (some #(= token (:guest %)) (:mounts plan))
                       (some #(str/starts-with? token (str (:guest %) "/")) (:mounts plan))
                       (str/includes? token ":")))
                 (:argv plan))
         :session-rw-only? (= [inv/session-guest-root] (map :guest (filter #(= :rw (:mode %)) (:mounts plan))))}))))

(defn provenance-law?
  "The plan is refused, or every host has one mount and the argv holds guest
   paths only."
  [facts]
  (or (:refused facts)
      (and (:each-host-once? facts)
           (:hosts-unique? facts)
           (:guests-unique? facts)
           (:mounts-valid? facts)
           (:argv-paths-are-guest? facts))))

(def gen-path
  (gen/fmap #(str "/" (str/join "/" %))
            (gen/vector (gen/elements ["opt" "work" "src" "lib" "proj" "a" "b"]) 1 3)))

(def gen-entry
  (gen/hash-map :path gen-path
                :provenance (gen/elements [:host-runtime :target-project :session])))

(def gen-spec
  (gen/fmap (fn [[java cp cwd]]
              (assoc base :java java :classpath cp :cwd cwd))
            (gen/tuple gen-path (gen/vector gen-entry 1 4) gen-entry)))

(def gen-plan-args (gen/tuple gen-spec (gen/elements [:identity :bubblewrap])))

(def plan-cases
  {:identity [base :identity]
   :bubblewrap [base :bubblewrap]
   :shared-host (let [shared {:path "/work/project" :provenance :target-project}]
                  [(assoc base :classpath [shared] :cwd shared) :bubblewrap])
   :conflicting-provenance
   [(assoc base :classpath [{:path "/work/project" :provenance :host-runtime}]) :bubblewrap]
   ;; The genuinely ambiguous form: the session host presented with a DIFFERENT
   ;; provenance, i.e. a read-only external-looking view of the very directory
   ;; the worker writes to. A session-provenance classpath entry is the session
   ;; itself, one meaning, and merges (production names its own root that way).
   :session-as-classpath
   [(assoc base :classpath [{:path session :provenance :host-runtime}]) :bubblewrap]
   :unknown-adapter [base :docker]})

(deftrifecta mount-provenance-contract
  plan-facts
  {:golden-path "test/golden/formulas/mount-provenance-contract.edn"
   :cases plan-cases
   :gen gen-plan-args
   :pred provenance-law?
   :num-tests 200
   :mutations [["host-in-argv"
                (fn [args]
                  (assoc (plan-facts args) :argv-paths-are-guest? false))]
               ["drops-a-mount"
                (fn [args]
                  (assoc (plan-facts args) :each-host-once? false))]
               ["never-refuses" (fn [_] {:refused false})]]})

(deftest bubblewrap-argv-carries-no-host-session-path
  (let [plan (:ok (inv/project base :bubblewrap session))]
    (is (not-any? #(str/includes? % session) (:argv plan)))
    (is (= (str inv/session-guest-root "/request.edn") (:request plan)))
    (is (= ["--ro-bind" "--bind"]
           (->> (inv/bubblewrap-args plan)
                (filter #{"--ro-bind" "--bind"})
                distinct
                (sort-by {"--ro-bind" 0 "--bind" 1}))))
    (is (some #{"--unshare-net"} (inv/bubblewrap-args plan)))))

(deftest identity-adapter-keeps-host-paths
  (let [plan (:ok (inv/project base :identity session))]
    (is (every? #(= (:host %) (:guest %)) (:mounts plan)))
    (is (= (str session "/request.edn") (:request plan)))))

(deftest network-capability-is-explicit
  (let [plan (:ok (inv/project (assoc base :capabilities #{:network}) :bubblewrap session))]
    (is (not-any? #{"--unshare-net"} (inv/bubblewrap-args plan)))))

(deftest session-as-classpath-is-refused-as-ambiguous
  (let [res (inv/project
             (assoc base :classpath [{:path session :provenance :host-runtime}])
             :bubblewrap session)]
    (testing "a session host presented as EXTERNAL read-only tool code is two meanings"
      (is (r/err? res))
      (is (= :invocation/invalid (:error res)))
      (is (= :ambiguous-mount (-> res :reasons first :reason))))))

(deftest a-session-classpath-entry-is-the-session-itself
  (testing "session provenance on the session host is ONE meaning: it merges"
    (let [plan (:ok (inv/project
                     (assoc base :classpath [{:path session :provenance :session}])
                     :bubblewrap session))]
      (is (some? plan))
      (is (= #{:classpath :session}
             (:roles (first (filter #(= session (:host %)) (:mounts plan))))))
      (testing "and it stays read-write, because the session must be"
        (is (= :rw (:mode (first (filter #(= session (:host %)) (:mounts plan))))))))))
