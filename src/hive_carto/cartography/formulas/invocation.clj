;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.invocation
  "Closed JavaInvocation and MountProjection value objects.

   The verification worker used to be launched from an opaque command vector
   whose host paths were rediscovered by scanning argv. This namespace turns
   the launch into DATA the domain declares and the process adapter compiles
   LAST:

   JavaInvocation   an absolute Java executable, an allowlisted set of JVM
                    options, provenance-bound classpath entries, a closed
                    main mode, LOGICAL request/response names, a cwd and the
                    capabilities the run requires.
   MountProjection  one host path made visible to the worker at one guest
                    path, with a mode and the provenance that justified it.

   `java-invocation` is the only constructor and it fails closed: every form
   not modelled here (argfiles, -javaagent, -agentlib/-agentpath, -jar,
   boot/module/class paths, alternate launch modes, any other option, any
   unknown key) is an `:invocation/invalid` error Result, never a pass-through.

   `project` compiles an invocation for an adapter (:identity or :bubblewrap)
   into `{:mounts :argv ...}`. Every host path the invocation names has
   exactly ONE MountProjection, and the argv carries guest paths only, so a
   host session path cannot reach the worker payload. The namespace is pure:
   it touches no filesystem and spawns nothing."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(defn- digit?
  "True when char `c` is an ASCII digit."
  [c]
  (<= 48 (int c) 57))

(defn- size?
  "True for a JVM size literal: ASCII digits with an optional k/m/g suffix."
  [s]
  (let [body (if (contains? #{\k \K \m \M \g \G} (last s)) (butlast s) s)]
    (and (seq body) (every? digit? body))))

(defn- count?
  "True for a non-empty run of ASCII digits."
  [s]
  (and (seq s) (every? digit? s)))

(def ^:private sized-prefixes
  "JVM option prefixes whose remainder must be a size literal."
  ["-Xmx" "-Xss" "-XX:MaxMetaspaceSize=" "-XX:MaxDirectMemorySize="])

(def ^:private flag-opts
  "JVM options accepted verbatim."
  #{"-XX:+ExitOnOutOfMemoryError"})

(defn jvm-opt-verdict
  "Classify one JVM option. nil means ALLOWED. Otherwise a reason keyword:
   :not-a-string, :argfile, :javaagent, :native-agent, :boot-class-path,
   :module-path, :class-path, :jar, :launch-mode or :unknown. Only the
   sandbox's own sizing options are modelled; everything else, whatever it
   looks like, is refused."
  [opt]
  (cond
    (not (string? opt)) :not-a-string
    (contains? flag-opts opt) nil
    (some #(and (str/starts-with? opt %)
                (size? (subs opt (count %))))
          sized-prefixes) nil
    (and (str/starts-with? opt "-XX:ActiveProcessorCount=")
         (count? (subs opt (count "-XX:ActiveProcessorCount=")))) nil
    (str/starts-with? opt "@") :argfile
    (str/starts-with? opt "-javaagent") :javaagent
    (or (str/starts-with? opt "-agentlib") (str/starts-with? opt "-agentpath")) :native-agent
    (str/starts-with? opt "-Xbootclasspath") :boot-class-path
    (or (str/starts-with? opt "--module-path") (str/starts-with? opt "--upgrade-module-path")
        (= opt "-p")) :module-path
    (or (contains? #{"-cp" "-classpath"} opt) (str/starts-with? opt "--class-path")) :class-path
    (= opt "-jar") :jar
    (contains? #{"-m" "--module" "--source"} opt) :launch-mode
    :else :unknown))

(defn clean-absolute-path?
  "True for an absolute path with no empty, `.` or `..` segment and no NUL or
   `:` (the classpath separator), so it can neither escape its mount nor split
   a joined classpath."
  [p]
  (and (string? p)
       (str/starts-with? p "/")
       (not (str/includes? p ":"))
       (not (str/includes? p "\u0000"))
       (let [segments (rest (str/split p #"/" -1))]
         (and (seq segments)
              (not-any? #(or (str/blank? %) (contains? #{"." ".."} %)) segments)))))

(defn clean-logical-path?
  "True for a LOGICAL file path: relative, clean, one or more segments. The
   worker's response is written under its own output channel, so a logical
   path is not always one segment — but it never carries a leading separator,
   a `:` or a NUL, and never a `.`/`..` segment, so joining it onto the session
   directory cannot escape it."
  [s]
  (and (string? s)
       (not (str/blank? s))
       (not (str/starts-with? s "/"))
       (not (str/includes? s ":"))
       (not (str/includes? s "\u0000"))
       (every? #(and (not (str/blank? %)) (not (contains? #{"." ".."} %)))
               (str/split s #"/" -1))))

(def provenances
  "Closed set of reasons a host path may be made visible to the worker."
  #{:session :host-runtime :target-project})

(def AbsolutePath
  "Malli schema: a clean absolute path."
  [:fn {:error/message "clean absolute path"} clean-absolute-path?])

(def LogicalPath
  "Malli schema: a logical file path resolved against the session directory."
  [:fn {:error/message "logical file path"} clean-logical-path?])

(def ProvenancedEntry
  "Malli schema: a host path with the provenance that justifies mounting it."
  [:map {:closed true}
   [:path AbsolutePath]
   [:provenance (into [:enum] (sort provenances))]])

(def JavaInvocation
  "Malli schema: the closed JavaInvocation value object."
  [:map {:closed true}
   [:java AbsolutePath]
   [:jvm-opts [:vector :string]]
   [:classpath [:vector {:min 1} ProvenancedEntry]]
   [:main [:or
           [:map {:closed true}
            [:mode [:= :clojure-main]]
            [:ns [:and :symbol [:fn simple-symbol?]]]]
           ;; `clojure.main -e <expr>`: an expression, never a path. The
           ;; request/response are NOT appended (clojure.main would read a
           ;; trailing token as a script to load).
           [:map {:closed true}
            [:mode [:= :clojure-eval]]
            [:expr [:and :string [:fn #(and (not (str/blank? %))
                                            (not (str/includes? % "\u0000")))]]]]
           ;; `java -version`: the sandbox probe's sentinel. No main class, no
           ;; script, no path beyond the modelled executable and classpath.
           [:map {:closed true}
            [:mode [:= :java-version]]]]]
   [:request LogicalPath]
   [:response LogicalPath]
   [:cwd ProvenancedEntry]
   [:capabilities [:set [:enum :network]]]])

(def MountProjection
  "Malli schema: the closed MountProjection value object. `:roles` says what
   the projection is FOR (the executable, a classpath entry, the working
   directory), so a caller never recovers it by position; one host can serve
   several roles, which is exactly why it is a set."
  [:map {:closed true}
   [:host AbsolutePath]
   [:guest AbsolutePath]
   [:mode [:enum :ro :rw]]
   [:provenance (into [:enum] (sort provenances))]
   [:roles [:set {:min 1} [:enum :java :classpath :cwd :session]]]])

(defn- invalid
  "An `:invocation/invalid` error Result carrying `reasons`."
  [reasons]
  (r/err :invocation/invalid {:reasons (vec reasons)}))

(defn java-invocation
  "Construct a JavaInvocation from `spec`, failing closed. Returns
   `(r/ok invocation)` or an `:invocation/invalid` error carrying `:reasons`:
   schema violations as `{:in path}`, refused JVM options as
   `{:opt o :reason kw}`, and `{:reason :request-equals-response}`."
  [spec]
  (cond
    (not (map? spec))
    (invalid [{:reason :not-a-map}])

    (not (m/validate JavaInvocation spec))
    (invalid (map (fn [e] {:in (vec (:in e)) :reason :schema})
                  (:errors (m/explain JavaInvocation spec))))

    :else
    (let [bad-opts (keep (fn [o] (when-let [why (jvm-opt-verdict o)] {:opt o :reason why}))
                         (:jvm-opts spec))
          clash    (when (= (:request spec) (:response spec))
                     [{:reason :request-equals-response}])
          reasons  (concat bad-opts clash)]
      (if (seq reasons) (invalid reasons) (r/ok spec)))))

(def evidence-provenance
  "How a trusted classpath Evidence provenance class maps onto the reason a
   path may be mounted: the session's own materialized root is :session,
   every target-side class is :target-project."
  {:materialized-root :session
   :scoped-target-source :target-project
   :workspace-local-root :target-project
   :maven-artifact :target-project
   :gitlib-artifact :target-project})

(defn evidence-entries
  "Provenance-bound classpath entries from resolved classpath Evidence
   (`classpath/Evidence`). Returns `(r/ok [ProvenancedEntry])`, or an
   `:invocation/invalid` error when the evidence is not :resolved, admits no
   entry, or carries an entry whose path is not clean or whose provenance
   class has no mapping. Fails closed: nothing is dropped silently."
  [evidence]
  (cond
    (not (map? evidence))
    (invalid [{:reason :not-a-map}])

    (not= :resolved (:status evidence))
    (invalid [{:reason :evidence-not-resolved
               :shortfalls (vec (:shortfalls evidence))}])

    (empty? (:entries evidence))
    (invalid [{:reason :no-entries}])

    :else
    (let [rows (mapv (fn [{:keys [path provenance]}]
                       (let [mapped (get evidence-provenance provenance)]
                         (cond
                           (nil? mapped)
                           {:bad {:path path :provenance provenance
                                  :reason :unmapped-provenance}}

                           (not (clean-absolute-path? path))
                           {:bad {:path path :reason :unclean-path}}

                           :else
                           {:ok {:path path :provenance mapped}})))
                     (:entries evidence))
          bad (keep :bad rows)]
      (if (seq bad)
        (invalid bad)
        (r/ok (mapv :ok rows))))))

(def adapters
  "Closed set of process adapters `project` compiles for."
  #{:identity :bubblewrap})

(def ^:private classpath-separator
  "Classpath separator on the Linux guests both adapters target."
  ":")

(defn- sources
  "Every host path `inv` names, in a stable order, each as
   `{:host :provenance :mode :roles}`; `session-host` is the session directory.

   The session directory is BOTH the read-write mount and, in production, a
   classpath root and the worker's cwd. Those are ONE meaning: the provenance is
   `:session` whichever role names it, and the read-write mode is what the
   session must have regardless. A source whose provenance is already `:session`
   is therefore normalized to the session's own mode, so `add-source` MERGES the
   roles instead of refusing a mount the worker cannot avoid needing.

   A source naming the session host with ANY OTHER provenance is still
   `:ambiguous-mount` — a read-only `:host-runtime` view of the session is a
   different meaning — and so is any other host carrying two provenances."
  [inv session-host]
  (let [cwd (get-in inv [:cwd :path])
        cwd-is-session? (= cwd session-host)
        session-meaning? #(and (= session-host (:host %))
                               (= :session (:provenance %)))
        normalize (fn [source]
                    (if (session-meaning? source)
                      (assoc source :mode :rw)
                      source))]
    (map normalize
         (concat
          [{:host (:java inv) :provenance :host-runtime :mode :ro
            :roles #{:java}}]
          (map-indexed (fn [i e]
                         {:host (:path e) :provenance (:provenance e) :mode :ro
                          :roles #{:classpath} :classpath-index i})
                       (:classpath inv))
          (when-not cwd-is-session?
            [{:host cwd
              :provenance (get-in inv [:cwd :provenance])
              :mode :ro
              :roles #{:cwd}}])
          [{:host session-host
            :provenance :session
            :mode :rw
            :roles (if cwd-is-session? #{:cwd :session} #{:session})}]))))

(def session-guest-root
  "Where the session directory appears inside the sandbox. This is the
   process boundary's own owned-root guest path: ONE layout, shared."
  "/work/session")

(def classpath-guest-root
  "Root under which an external classpath entry is relocated inside the
   sandbox, one numbered directory per classpath position."
  "/opt/hive/cp")

(defn- basename
  "Last segment of a clean absolute path."
  [p]
  (last (str/split p #"/")))

(defn relative-under
  "The relative path of `p` strictly under `root`, or nil when it is not."
  [root p]
  (when (and (string? root) (string? p) (str/starts-with? p (str root "/")))
    (subs p (inc (count root)))))

(defn classpath-guest-path
  "Guest path of the external classpath entry at `index` whose host path is
   `host`: `/opt/hive/cp/<index>/<basename>`. The index keeps entries apart;
   the basename keeps a jar a `.jar`, so the JVM opens it as it would on the
   host. Shared by `project` and the bubblewrap process boundary, so the plan
   and the real sandbox lay the classpath out the same way."
  [index host]
  (str classpath-guest-root "/" index "/" (basename host)))

(defn- guest-path
  "The guest path of one source under `adapter`. The :identity adapter shows
   every path where it is; :bubblewrap uses the process boundary's layout: the
   session at `session-guest-root`, a :session-provenance path under the
   session at its place inside it, a foreign cwd at /opt/hive/cwd, and every
   other classpath entry at `classpath-guest-path`. The Java executable stays
   in place because a JDK finds its home relative to its own path.

   A classpath entry's guest path is numbered by its position IN THE INVOCATION
   (`:classpath-index`), never by where it fell in the source sequence, so
   adding a cwd or session source cannot renumber the classpath."
  [adapter session-host {:keys [host roles provenance classpath-index]}]
  (if (= adapter :identity)
    host
    (let [inside (when (= :session provenance) (relative-under session-host host))]
      (cond
        (contains? roles :java)    host
        (= host session-host)      session-guest-root
        (contains? roles :session) session-guest-root
        inside                     (str session-guest-root "/" inside)
        (contains? roles :cwd)     "/opt/hive/cwd"
        :else                      (classpath-guest-path classpath-index host)))))

(defn- add-source
  "Fold one source into `acc` `{:by-host {host mount} :order [host] :errors []}`.

   A host already projected is reused when provenance and mode agree — that is
   a MERGE of roles, and it is how the session directory can be both the
   read-write mount and the worker's cwd — and it is an `:ambiguous-mount`
   error otherwise, so one host never carries two meanings."
  [adapter session-host acc source]
  (let [existing (get-in acc [:by-host (:host source)])]
    (cond
      (nil? existing)
      (-> acc
          (assoc-in [:by-host (:host source)]
                    {:host (:host source)
                     :guest (guest-path adapter session-host source)
                     :mode (:mode source)
                     :provenance (:provenance source)
                     :roles (set (:roles source))})
          (update :order conj (:host source)))

      (and (= (:mode existing) (:mode source))
           (= (:provenance existing) (:provenance source)))
      (update-in acc [:by-host (:host source) :roles]
                 into (:roles source))

      :else
      (update acc :errors conj {:reason :ambiguous-mount :host (:host source)}))))

(defn project
  "Compile JavaInvocation `inv` for `adapter` (:identity or :bubblewrap) with
   the session directory `session-host`. Returns `(r/ok plan)` or an
   `:invocation/invalid` error. The plan is
   `{:adapter :mounts [MountProjection] :argv [..] :cwd :request :response
     :capabilities}` where every path outside `:mounts` hosts is a GUEST path.
   Fails closed: an unknown adapter, an invalid invocation or session
   directory, a host that would carry two meanings, or two hosts landing on
   one guest path is an error."
  [inv adapter session-host]
  (let [built (java-invocation inv)]
    (cond
      (not (contains? adapters adapter))
      (invalid [{:reason :unknown-adapter :adapter adapter}])

      (not (clean-absolute-path? session-host))
      (invalid [{:reason :bad-session-host}])

      (r/err? built) built

      :else
      (let [inv        (:ok built)
            acc        (reduce #(add-source adapter session-host %1 %2)
                               {:by-host {} :order [] :errors []}
                               (sources inv session-host))
            guest-of   (fn [host] (get-in acc [:by-host host :guest]))
            colliding? (not= (count (:order acc))
                             (count (distinct (map guest-of (:order acc)))))
            session    (guest-of session-host)]
        (cond
          (seq (:errors acc)) (invalid (:errors acc))
          colliding?          (invalid [{:reason :guest-collision}])
          :else
          (r/ok
           {:adapter adapter
            :mounts (mapv (:by-host acc) (:order acc))
            :argv (vec (concat
                        [(guest-of (:java inv))]
                        (:jvm-opts inv)
                        ["-cp" (str/join classpath-separator
                                         (map #(guest-of (:path %)) (:classpath inv)))]
                        (case (get-in inv [:main :mode])
                          :clojure-main
                          ["clojure.main" "-m" (str (get-in inv [:main :ns]))
                           (str session "/" (:request inv))
                           (str session "/" (:response inv))]
                          :clojure-eval
                          ["clojure.main" "-e" (get-in inv [:main :expr])]
                          :java-version
                          ["-version"])))
            :cwd (guest-of (get-in inv [:cwd :path]))
            :request (str session "/" (:request inv))
            :response (str session "/" (:response inv))
            :capabilities (:capabilities inv)}))))))

(defn bubblewrap-args
  "Bubblewrap arguments for a `project` plan, compiled last: one bind per
   MountProjection, the network unshared unless :network was required, and the
   working directory. The caller prepends the bwrap executable and appends
   the plan's `:argv`."
  [plan]
  (vec (concat
        (mapcat (fn [{:keys [host guest mode]}]
                  [(if (= mode :rw) "--bind" "--ro-bind") host guest])
                (:mounts plan))
        (when-not (contains? (:capabilities plan) :network) ["--unshare-net"])
        ["--chdir" (:cwd plan)])))
