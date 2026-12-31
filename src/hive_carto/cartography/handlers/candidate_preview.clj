(ns hive-carto.cartography.handlers.candidate-preview
  "MCP boundary for proof-carrying, preview-only candidate search."
  (:require [hive-carto.candidate.preview :as preview]
            [hive-carto.cartography.handlers.common :as common]
            [hive-dsl.result :as r]
            [hive-spi.wire.edn :as wire]
            [malli.core :as m]
            [hive-carto.candidate.partition-carto :as partition-carto]))

(def CandidatePreviewCommand
  [:map {:closed false}
   [:goal :map]
   [:config {:optional true} :map]])

(defprotocol ICandidatePreviewRuntime
  (run-preview [runtime goal config]
    "Execute candidate preview through configured cold/isolated ports."))

(defrecord PreviewRuntime [ports]
  ICandidatePreviewRuntime
  (run-preview [_ goal config]
    (preview/preview ports goal config)))

(defn carto-partition-generator
  "Adapt concrete Carto seam/split ports to preview's partition generator port."
  [scope carto-ports]
  (preview/->FnPreviewPartitionGenerator
   (fn [{:preview/keys [graph baseline options]}]
     (partition-carto/generate-from-carto
      carto-ports graph baseline options {:scope scope}))))

(defn preview-runtime
  "Build runtime adapter. When :scope and :partition-carto-ports are supplied,
   the command must use Carto seam/min-cut plus split-recipe previews."
  [ports]
  (let [scope (:scope ports)
        carto-ports (:partition-carto-ports ports)
        effective-ports
        (cond-> ports
          (and (string? scope)
               (not-empty scope)
               (map? carto-ports))
          (assoc :partition-generator
                 (carto-partition-generator scope carto-ports)))]
    (->PreviewRuntime effective-ports)))

(defonce ^:private runtime* (atom nil))

(defn install-runtime!
  "Install production runtime adapter. Returns Result and refuses non-adapters."
  [runtime]
  (if (satisfies? ICandidatePreviewRuntime runtime)
    (do
      (reset! runtime* runtime)
      (r/ok runtime))
    (r/err :candidate-preview/invalid-runtime {:runtime runtime})))

(defn current-runtime
  "Return installed runtime adapter, or nil."
  []
  @runtime*)

(defn- decode-map
  [field value]
  (cond
    (map? value)
    (r/ok value)

    (string? value)
    (let [decoded (wire/read-edn-param value)]
      (if (and (contains? decoded :ok) (map? (:ok decoded)))
        (r/ok (:ok decoded))
        (r/err :candidate-preview/invalid-edn
               {:field field :cause decoded})))

    :else
    (r/err :candidate-preview/invalid-input
           {:field field :value value})))

(defn- content-request
  [params]
  (if (contains? params :content)
    (decode-map :content (:content params))
    (r/ok {})))

(defn- production-move-request?
  [params]
  (or (true? (:apply? params))
      (true? (:apply_ params))
      (true? (:commit? params))
      (true? (:merge? params))
      (false? (:preview? params))
      (contains? #{:apply :commit :merge "apply" "commit" "merge"}
                 (:mode params))))

(defn- normalize-request
  [params]
  (let [content-result (content-request params)]
    (if (r/err? content-result)
      content-result
      (let [request (merge (:ok content-result)
                           (select-keys params [:goal :config]))
            goal-result (decode-map :goal (:goal request))
            config-result (decode-map :config (get request :config {}))]
        (cond
          (r/err? goal-result) goal-result
          (r/err? config-result) config-result
          :else
          (let [decoded {:goal (:ok goal-result)
                         :config (:ok config-result)}]
            (if (m/validate CandidatePreviewCommand decoded)
              (r/ok decoded)
              (r/err :candidate-preview/invalid-command
                     {:request decoded
                      :explain (m/explain CandidatePreviewCommand decoded)}))))))))

(defn run-candidate-preview
  "Run one preview request. Second arity is deterministic runtime injection seam."
  ([params]
   (run-candidate-preview (current-runtime) params))
  ([runtime params]
   (cond
     (production-move-request? params)
     (r/err :candidate-preview/production-move-gated
            {:preview-only? true :auto-merge? false})

     (not (satisfies? ICandidatePreviewRuntime runtime))
     (r/err :candidate-preview/runtime-unavailable)

     :else
     (let [request-result (normalize-request params)]
       (if (r/err? request-result)
         request-result
         (let [{:keys [goal config]} (:ok request-result)
               result
               (try
                 (run-preview runtime goal config)
                 (catch Throwable t
                   (r/err :candidate-preview/runtime-threw
                          {:exception-class (.getName (class t))
                           :message (.getMessage t)})))]
           (cond
             (r/ok? result) result
             (r/err? result) result
             :else
             (r/err :candidate-preview/non-result-runtime
                    {:returned result}))))))))

(defn report->wire
  "Project a preview report onto wire-safe data.

   The hydrated form carries `:form/cst`, an in-process rewrite-clj node that no
   serializer can write. Its content already crosses the wire as `:form/source`,
   `:form/rendered` and `:form/content-hash`, so the node is replaced by an
   explicit marker — a silent drop would let a caller conclude the form was
   never hydrated."
  [report]
  (cond-> report
    (map? (:preview/hydrated report))
    (update :preview/hydrated assoc :form/cst :wire/omitted)))

(defn handle-candidate-preview
  "MCP text envelope. Never exposes a mutation/merge mode."
  ([params]
   (handle-candidate-preview (current-runtime) params))
  ([runtime params]
   (let [result (run-candidate-preview runtime params)]
     (common/text-result
      (if (r/ok? result)
        {:command "candidate-preview"
         :success true
         :status :preview
         :preview (report->wire (:ok result))}
        {:command "candidate-preview"
         :success false
         :status :refused
         :error (:error result)
         :detail (dissoc result :error)})))))
