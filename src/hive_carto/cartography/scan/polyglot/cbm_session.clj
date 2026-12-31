;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.cbm-session
  "codebase-memory-mcp over ONE persistent stdio session - the sibling of
   `cbm/CbmAnalyzer`, which spawns `<bin> cli <tool>` once per engine call.

   Measured 2026-10-16 against 0.10.8: every `cli` invocation costs 3.8-6.9 s,
   even `list_projects`, because the engine boots its memory arena per
   process. One stdio session pays that once (~4.2 s to open) and then answers
   `list_projects` in 0.14-0.2 s and a graph query in 0.75-1.1 s. A polyglot
   scan makes at least four engine calls, so the saving is the per-call boot
   times (calls - 1).

   The engine is not linked into the JVM: the binary is statically linked and
   exports no C ABI, so Panama has nothing to bind. A held stdio session is the
   in-process equivalent the engine does offer. Everything else about the
   engine - queries, projections, row-spec - is `cbm`'s, reused unchanged:
   this namespace owns the TRANSPORT only.

   The transport is a map `{:write-line! (fn [s]) :read-line! (fn [] s|nil)
   :close! (fn [])}`, so the framing and the analyzer are exercisable without
   the binary."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-carto.cartography.scan.polyglot.cbm :as cbm]
            [hive-carto.cartography.scan.polyglot.ports :as ports]))

(def protocol-version "2024-11-05")

(defn request-line
  "One JSON-RPC message as a single line. A nil `id` makes it a notification
   (no id member). Pure apart from the injected `write` (value -> JSON string)."
  [write id method params]
  (write (cond-> {"jsonrpc" "2.0" "method" method}
           (some? id)     (assoc "id" id)
           (some? params) (assoc "params" params))))

(defn tool-call-params
  "MCP `tools/call` params for `tool` with `args`. Pure."
  [tool args]
  {"name" tool "arguments" args})

(defn await-response
  "Read lines through `read-line!` until the JSON-RPC response carrying `id`
   arrives, ignoring anything else (notifications, log lines). -> parsed
   response map | {:error ...}. Effects only through `read-line!`."
  [read-line! read id]
  (loop []
    (let [line (read-line!)]
      (cond
        (nil? line)
        {:error :cbm/session-closed
         :message "engine session closed before answering"}

        (str/blank? line) (recur)

        :else
        (let [parsed (try (read line) (catch Throwable _ ::not-json))]
          (if (and (map? parsed) (= id (get parsed "id")))
            parsed
            (recur)))))))

(defn response->payload
  "A JSON-RPC response -> the engine's payload, through `cbm/unwrap-payload`,
   so a session answer is normalized exactly as a `cli` answer is. A JSON-RPC
   `error` member becomes an error map. Pure apart from `read`."
  [read response]
  (cond
    (ports/error? response) response

    (get response "error")
    {:error   :cbm/rpc-error
     :message (pr-str (get response "error"))}

    :else
    (cbm/unwrap-payload read (get response "result"))))

(defn session-call
  "Invoke one engine `tool` over `transport`. -> payload map | {:error ...}.
   `ids` is an atom counter. Calls are serialized by the caller."
  [{:keys [write-line! read-line!]} ids read write tool args]
  (let [id (swap! ids inc)]
    (write-line! (request-line write id "tools/call" (tool-call-params tool args)))
    (response->payload read (await-response read-line! read id))))

(defn handshake!
  "Complete the MCP initialize handshake over `transport`. -> true | error map."
  [{:keys [write-line! read-line!]} ids read write]
  (let [id   (swap! ids inc)
        _    (write-line! (request-line write id "initialize"
                                        {"protocolVersion" protocol-version
                                         "capabilities"    {}
                                         "clientInfo"      {"name" "hive-carto"
                                                            "version" "1"}}))
        resp (await-response read-line! read id)]
    (cond
      (ports/error? resp) resp
      (get resp "error")  {:error :cbm/handshake-failed :message (pr-str (get resp "error"))}
      :else (do (write-line! (request-line write nil "notifications/initialized" nil))
                true))))

(defn open-process-transport!
  "Start `<binary>` as a stdio server. -> transport map. Effectful."
  [binary]
  (let [pb (doto (ProcessBuilder. ^java.util.List [(or binary cbm/default-binary)])
             (.redirectError java.lang.ProcessBuilder$Redirect/DISCARD))
        p  (.start pb)
        w  (io/writer (.getOutputStream p))
        r  (io/reader (.getInputStream p))]
    {:write-line! (fn [s] (.write w ^String s) (.write w "\n") (.flush w))
     :read-line!  (fn [] (.readLine r))
     :close!      (fn [] (try (.close w) (catch Throwable _ nil))
                    (.destroy p))}))

(def ^:private fatal-errors
  "Call errors after which the session cannot carry another request."
  #{:cbm/session-closed :cbm/session-io :cbm/session-timeout})

(defn make-caller
  "-> {:call (fn [tool args] payload|error) :close! (fn []) :closed? (fn [])}.

   `call` is what the transport-free `cbm` readers take. The session is opened
   LAZILY on the first call and held; a failed open is reported as data on
   every call. Calls are serialized: a stdio session carries one request at a
   time. `close!` closes the transport if one was opened, and is idempotent.

   Each call waits at most `:timeout-ms` (default `cbm/default-timeout-ms`)
   for its answer. A call that times out, hits EOF or fails on I/O closes the
   session, because a late answer would desynchronize the next request. A
   call after close answers `{:error :cbm/session-closed}`."
  [{:keys [open! json-read json-write timeout-ms]}]
  (let [ids        (atom 0)
        read       (json-read)
        write      (json-write)
        timeout-ms (or timeout-ms cbm/default-timeout-ms)
        closed?    (atom false)
        session    (delay
                     (let [t  (open!)
                           hs (handshake! t ids read write)]
                       (if (ports/error? hs)
                         (do ((:close! t)) {:error hs})
                         {:transport t})))
        close!     (fn []
                     (when (and (realized? session) (compare-and-set! closed? false true))
                       (when-let [t (:transport @session)] ((:close! t)))))
        closed     {:error   :cbm/session-closed
                    :message "engine session is closed"}]
    {:call    (fn [tool args]
                (if @closed?
                  closed
                  (let [s @session]
                    (or (:error s)
                        (locking session
                          (if @closed?
                            closed
                            (let [f   (future
                                        (try (session-call (:transport s) ids read write tool args)
                                             (catch Throwable e
                                               {:error :cbm/session-io :message (ex-message e)})))
                                  res (deref f timeout-ms ::timeout)
                                  res (if (= ::timeout res)
                                        (do (future-cancel f)
                                            {:error   :cbm/session-timeout
                                             :message (str tool " gave no answer within " timeout-ms " ms")})
                                        res)]
                              (when (contains? fatal-errors (:error res)) (close!))
                              res)))))))
     :close!  close!
     :closed? (fn [] (or @closed? (boolean (and (realized? session) (:error @session)))))}))

(defrecord CbmSessionAnalyzer [binary call close! exec-fn exclude-exts]
  ports/IPolyglotAnalyzer
  (-provider-id [_] cbm/provider-id)

  (-available? [_this]
    (cbm/binary-available? exec-fn binary))

  (-row-spec [_]
    (cbm/spec-for exclude-exts))

  (-ensure-index! [_ project-dir opts]
    (cbm/index-repository call project-dir opts))

  (-nodes [_ handle]
    (cbm/read-nodes call handle))

  (-edges [_ handle]
    (cbm/read-edges call handle)))

(defn make-session-analyzer
  "Build a CbmSessionAnalyzer over one held engine session. Every effect is
   overridable:
     :binary        engine executable (default \"codebase-memory-mcp\")
     :open!         (fn [] -> transport) - default spawns the binary
     :exec-fn       (fn [cmd opts] -> Result|map) for the availability probe
     :json-read     (fn [] -> (fn [str] -> parsed))
     :json-write    (fn [] -> (fn [value] -> str))
     :timeout-ms    per-call answer cap (default `cbm/default-timeout-ms`)
     :exclude-exts  as `cbm/make-analyzer`
   The record's `:close!` releases the engine process; call it when the scan
   is done, or use `release!`."
  ([] (make-session-analyzer {}))
  ([{:keys [binary open! exec-fn json-read json-write timeout-ms exclude-exts]}]
   (let [binary (or binary cbm/default-binary)
         {:keys [call close!]}
         (make-caller {:open!       (or open! #(open-process-transport! binary))
                       :json-read   (or json-read @#'cbm/json-reader)
                       :json-write  (or json-write @#'cbm/json-writer)
                       :timeout-ms  timeout-ms})]
     (->CbmSessionAnalyzer binary call close!
                           (or exec-fn cbm/default-exec!)
                           (when (seq exclude-exts) (set exclude-exts))))))

(defn release!
  "Close `analyzer`'s held engine session when it has one; a no-op for any
   other analyzer. -> nil. Idempotent."
  [analyzer]
  (when-let [close! (and (map? analyzer) (:close! analyzer))]
    (close!))
  nil)
