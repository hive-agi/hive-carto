;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.tidy
  "Handler for `carto tidy` — goimports-style require cleanup for one file:
   remove clj-kondo :unused-namespace requires, prune :unused-referred-var
   symbols, and sort the :require vector. preview? renders the result without
   writing; the apply path routes through :file/write (requester :carto-tidy)."
  (:require [clojure.string :as str]
            [hive-carto.artisan.carto.recipes.tidy :as tidy]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.common
             :refer [text-result error-result coerce-string-vec]]))

(defn handle-tidy
  "Tidy the requires of one file.

   Params:
     file     — absolute file path (.clj/.cljc/.cljs), required
     scope    — project scope (default resolved from cwd)
     keep     — vector of namespace strings never removed (dynamic-dispatch
                waiver, e.g. requiring-resolve targets)
     preview? — dry-run: return the patch without writing

   Returns a text-result summarizing removed requires/refers, sort status, and
   (non-preview) the write mode."
  [{:keys [file scope keep preview?]}]
  (cond
    (str/blank? file)
    (error-result "Provide 'file' — absolute path to a .clj/.cljc/.cljs file")

    :else
    (let [pid  (config/resolve-scope-or-pwd scope)
          keepv (coerce-string-vec keep)
          plan (tidy/tidy-plan {:file file :keep keepv})]
      (cond
        (:error plan)
        (error-result (:error plan))

        (not (:changed? plan))
        (text-result {:command "tidy" :file file :ok true :changed? false
                      :message "Nothing to tidy"})

        preview?
        (text-result {:command          "tidy"
                      :file             file
                      :preview?         true
                      :changed?         true
                      :removed-requires (:removed-requires plan)
                      :removed-refers   (:removed-refers plan)
                      :sorted?          (:sorted? plan)
                      :new-content      (:new-content plan)})

        :else
        (let [{:keys [ok? mode]} (tidy/write-tidy!
                                  {:file file :scope pid
                                   :new-content (:new-content plan)})]
          (text-result {:command          "tidy"
                        :file             file
                        :scope            pid
                        :preview?         false
                        :ok?              (boolean ok?)
                        :changed?         true
                        :mode             mode
                        :removed-requires (:removed-requires plan)
                        :removed-refers   (:removed-refers plan)
                        :sorted?          (:sorted? plan)}))))))
