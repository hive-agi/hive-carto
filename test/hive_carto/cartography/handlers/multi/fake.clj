(ns hive-carto.cartography.handlers.multi.fake
  "A recording ICommandDispatcher for the batch tests.

   It RECORDS every dispatch, so an assertion about a batch is simultaneously
   an assertion that the batch actually dispatched — a green run here cannot
   mean the ops were skipped."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-carto.cartography.handlers.multi.ports :as ports]))

(def known
  "The commands the fake resolver knows."
  #{"read-form" "carto_search" "patterns-list" "write-form" "scan" "multi" "help"})

(def mutating
  "The subset the fake treats as writes."
  #{"write-form" "scan"})

(defrecord RecordingDispatcher [log reply throw-on]
  ports/ICommandDispatcher
  (dispatch [_ params]
    (swap! log conj params)
    (let [cmd (:command params)]
      (when (contains? throw-on cmd)
        (throw (ex-info (str "kaboom in " cmd) {:command cmd})))
      {:type "text"
       :text (json/write-str (get reply cmd {:echo (dissoc params :command)}))}))
  (canonical [_ command]
    (known (some-> command str str/trim str/lower-case)))
  (mutating? [_ command]
    (boolean (mutating command))))

(defn dispatcher
  "Build a recording dispatcher.

   :reply     {command-string data}  what a command answers with (default: an
                                     echo of the params it received)
   :throw-on  #{command-string}      commands whose handler throws"
  ([log] (dispatcher log {}))
  ([log {:keys [reply throw-on]}]
   (->RecordingDispatcher log (or reply {}) (or throw-on #{}))))

(defn payload
  "Decode a boundary response envelope back to data."
  [resp]
  (json/read-str (:text resp) :key-fn keyword))

(defn ops
  "The commands the fake was actually asked to run, in dispatch order."
  [log]
  (mapv :command @log))
