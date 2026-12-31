(ns hive-carto.init
  "hive-carto IAddon — packages Cartography + Artisan (AST mappings -> high-level
   Clojure ops) as a second-order addon attached to hive-knowledge across the
   classpath via the IAddon chain (hive-mcp <- hive.knowledge <- hive.carto).

   W0 lifecycle contract — a guarded delegation stub:
     make-addon        reifies hive-addon.protocol/IAddon; id \"hive.carto\",
                       type :native, capabilities #{:tools :health-reporting}.
     initialize!       reachable   -> {:success? true};
                       unreachable -> {:success? false :errors [...]};
                       re-call     -> {:success? true :already-initialized? true}.
     tools             delegates to hive-carto.cartography.tools/tool-defs,
                       [] when hive-knowledge is absent.
     health            :ok when initialized AND reachable, else :degraded.
     schema-extensions {} · excluded-tools #{} · hooks {}.
     init-as-addon!    no-arg self-register entry point for the hive-mcp
                       extensions loader; nil-railway register -> init -> store.

   Every hive-knowledge / hive-mcp touch is a guarded requiring-resolve (DIP:
   this addon compile-depends ONLY on hive-addon.protocol). Absent target ->
   graceful degrade; the addon never throws out of a protocol method."
  (:require [hive-addon.protocol :as proto]
            [hive-carto.resolve :as lazy]
            [taoensso.timbre :as log]
            [malli.core :as m]))

;; ── Cross-classpath delegation targets (names, resolved lazily — DIP) ────────

(def ^:private carto-tool-defs-sym
  'hive-carto.cartography.tools/tool-defs)

(def ^:private host-register-sym 'hive-mcp.addons.core/register-addon!)
(def ^:private host-init-sym     'hive-mcp.addons.core/init-addon!)

(def ^:private try-resolve
  "Re-export of `hive-carto.resolve/try-resolve`."
  #'lazy/try-resolve)

(defn carto-load-probe
  "Resolve carto's entry point through `resolve-fn` (sym -> Var | nil; may
   throw), KEEPING the cause.

   Answers {:reachable? bool}, plus :load-error {:ns :message :class [:cause]}
   when resolving THREW: a cartography namespace that does not compile, or a
   class its requires cannot find. A resolver that answers nil is an absent
   entry point: unreachable, with no cause to report. `try-resolve` would
   collapse both into nil, which is how a compile break used to read as a
   bare 'unreachable'."
  ([] (carto-load-probe requiring-resolve))
  ([resolve-fn]
   (try
     {:reachable? (some? (resolve-fn carto-tool-defs-sym))}
     (catch Throwable t
       {:reachable? false
        :load-error (cond-> {:ns      (namespace carto-tool-defs-sym)
                             :message (or (ex-message t) (str t))
                             :class   (.getName (class t))}
                      (some-> (ex-cause t) ex-message)
                      (assoc :cause (ex-message (ex-cause t))))}))))

(defn carto-reachable?
  "True when hive-knowledge's carto entry points resolve on the classpath.
   Shared reachability seam for the lifecycle and health methods."
  ([] (carto-reachable? requiring-resolve))
  ([resolve-fn] (:reachable? (carto-load-probe resolve-fn))))

(defn- load-error-text
  "One line naming the namespace that failed to load and why."
  [{:keys [ns message cause]}]
  (str "hive-carto: carto entry point " ns " failed to load: " message
       (when cause (str " (cause: " cause ")"))))

(defn- resolve-tool-defs
  "hive-knowledge's carto tool-defs as a vector; [] when unreachable (no throw).
   Handles both a def value (vector) and a 0-arg fn target."
  [resolve-fn]
  (try
    (if-let [v (resolve-fn carto-tool-defs-sym)]
      (let [d (deref v)] (vec (if (fn? d) (d) d)))
      [])
    (catch Throwable _unreachable [])))

;; ── The IAddon instance ──────────────────────────────────────────────────────

(defn make-addon
  "Create the hive-carto IAddon instance (addon-id \"hive.carto\").
   A guarded delegation stub over hive-knowledge's carto surface.

   opts: :resolve-fn — resolves carto's entry-point symbol to its Var (or
   nil, or throws). Defaults to `requiring-resolve`; a test passes a resolver
   that throws to stand in for a compile break."
  ([] (make-addon {}))
  ([{:keys [resolve-fn] :or {resolve-fn requiring-resolve}}]
   (let [state (atom {:initialized? false})]
     (reify
       proto/IAddon

       (addon-id [_] "hive.carto")

       (addon-type [_] :native)

       (capabilities [_] #{:tools :health-reporting})

       (initialize! [_ _config]
         (if (:initialized? @state)
           {:success? true :already-initialized? true}
           (let [probe (carto-load-probe resolve-fn)]
             (if (:reachable? probe)
               (do (swap! state assoc :initialized? true)
                   {:success? true
                    :errors []
                    :metadata {:delegate "hive.knowledge"
                               :tool-count (count (resolve-tool-defs resolve-fn))}})
               {:success? false
                :errors (cond-> ["hive-knowledge carto entry points unreachable on classpath"]
                          (:load-error probe) (conj (load-error-text (:load-error probe))))}))))

       (shutdown! [_]
         (swap! state assoc :initialized? false)
         nil)

       (tools [_] (resolve-tool-defs resolve-fn))

       (excluded-tools [_] #{})

       (schema-extensions [_] {})

       (health [_]
         (let [probe (carto-load-probe resolve-fn)]
           (if (and (:initialized? @state) (:reachable? probe))
             {:status :ok :details {:delegate "hive.knowledge"}}
             {:status :degraded
              :details (cond-> {:reason (if (:reachable? probe)
                                          "not initialized"
                                          "hive-knowledge carto entry points unreachable")}
                         (:load-error probe) (assoc :load-error (:load-error probe)))})))

       (hooks [_] {})))))

;; ── Self-registration pipeline (nil-railway; hive-mcp loader entry point) ────

(defonce ^:private addon-instance (atom nil))

(defn- step-register [{:keys [addon] :as ctx}]
  (when-let [register! (try-resolve host-register-sym)]
    (register! addon)
    ctx))

(defn- step-init [{:keys [addon] :as ctx}]
  (when-let [init! (try-resolve host-init-sym)]
    (assoc ctx :init-result (init! (proto/addon-id addon)))))

(defn- step-store [{:keys [addon] :as ctx}]
  (reset! addon-instance addon)
  ctx)

(defn- step-format [{:keys [addon init-result]}]
  {:success? true
   :addon/id (proto/addon-id addon)
   :total (count (proto/tools addon))
   :init-result init-result})

(defn- run-addon-pipeline!
  "Nil-railway: resolve-host-registry -> register -> init -> store -> format.
   Halts (nil) at the first absent host seam."
  [ctx]
  (some-> ctx step-register step-init step-store step-format))

(defn init-as-addon!
  "Self-register hive-carto as an IAddon into the hive-mcp host — the no-arg
   entry point the extensions loader invokes. Returns a result map, or nil when
   the host addon registry is absent (graceful; never throws for absence).

   When resolving carto's entry point THROWS, a WARN names the namespace and
   the exception message before registration proceeds, and the addon's health
   carries the same cause as :load-error. opts as `make-addon`."
  ([] (init-as-addon! {}))
  ([{:keys [resolve-fn] :or {resolve-fn requiring-resolve} :as opts}]
   (if @addon-instance
     {:success? true :already-initialized? true}
     (do (when-let [err (:load-error (carto-load-probe resolve-fn))]
           (log/warn (load-error-text err)))
         (some-> (make-addon opts)
                 (as-> a (run-addon-pipeline! {:addon a})))))))

;; ── Contracts ────────────────────────────────────────────────────────────────

(def ResolveFn
  "Resolver opt: symbol -> Var | nil, and it may throw. Generates the three
   behaviours the probe distinguishes: resolves, answers nil, throws."
  [:fn {:gen/elements [(constantly #'clojure.core/identity)
                       (constantly nil)
                       (fn [_] (throw (ex-info "stand-in compile break" {})))]}
   ifn?])

(def LoadProbe
  "`carto-load-probe`'s answer."
  [:map
   [:reachable? :boolean]
   [:load-error {:optional true}
    [:map [:ns :string] [:message :string] [:class :string]
     [:cause {:optional true} :string]]]])

(def AddonOpts
  "Options `make-addon` and `init-as-addon!` read."
  [:map [:resolve-fn {:optional true} ResolveFn]])

(def Addon
  "An IAddon instance. Generates real `make-addon` values over a resolver
   that answers nil, so a generated addon never reaches the classpath."
  [:fn {:gen/schema :nil
        :gen/fmap   (fn [_] (make-addon {:resolve-fn (constantly nil)}))}
   #(satisfies? proto/IAddon %)])

(m/=> carto-load-probe [:function [:=> :cat LoadProbe] [:=> [:cat ResolveFn] LoadProbe]])
(m/=> carto-reachable? [:function [:=> :cat :boolean] [:=> [:cat ResolveFn] :boolean]])
(m/=> make-addon [:function [:=> :cat Addon] [:=> [:cat AddonOpts] Addon]])
(m/=> init-as-addon! [:function
                      [:=> :cat [:maybe :map]]
                      [:=> [:cat AddonOpts] [:maybe :map]]])

