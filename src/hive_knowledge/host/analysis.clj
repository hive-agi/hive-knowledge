(ns hive-knowledge.host.analysis
  "Commands of the host's `analysis` composite tool, called in-process.

   The composite is assembled from addon contributions in
   hive-addon.registry.commands (clj-kondo-mcp contributes `callers` and
   `calls`, lsp-mcp `definitions`, `references`, ...). A command answers an MCP
   response whose text is the EDN of its result. `run` answers that result as
   data, or nil; a nil is always counted as a degradation
   (hive-knowledge.host.degrade): :analysis/<command> when no addon
   contributes the command, :analysis/<command>-failed when it answered an
   error or text that does not read."
  (:require [clojure.edn :as edn]
            [hive-addon.registry.commands :as addon-cmds]
            [hive-knowledge.host.degrade :as degrade]
            [malli.core :as m]
            [taoensso.timbre :as log]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private tool "analysis")

(defn- handler-of [command]
  (let [entry (get (addon-cmds/get-commands tool) command)]
    (cond
      (fn? entry)  entry
      (map? entry) (:handler entry)
      :else        nil)))

(defn- response-text [response]
  (or (some-> response :content first :text)
      (:text response)))

(defn- read-result [text]
  (try (edn/read-string {:default tagged-literal} text)
       (catch Exception _ ::unreadable)))

(defn run
  "Run `command` of the analysis composite with `params`. Answers the
   command's result as data, or nil (counted) when the command is not
   contributed, failed, or answered text that does not read."
  [command params]
  (if-let [handler (handler-of command)]
    (let [failed  (keyword "analysis" (str command "-failed"))
          response (try (handler params)
                        (catch Exception e
                          (log/debug "analysis" command "threw:" (ex-message e))
                          {:isError true :text (ex-message e)}))
          result  (some-> (response-text response) read-result)]
      (cond
        (:isError response)
        (do (degrade/record! failed {:text (response-text response)}) nil)

        (or (nil? result) (= ::unreadable result))
        (do (degrade/record! failed {:text (response-text response)}) nil)

        (and (map? result) (:error result))
        (do (degrade/record! failed {:error (:error result)}) nil)

        :else result))
    (do (degrade/record! (keyword "analysis" command)) nil)))

(defn available?
  "True when an addon contributes `command` to the analysis composite."
  [command]
  (some? (handler-of command)))

(m/=> run [:=> [:cat :string [:maybe :map]] :any])
(m/=> available? [:=> [:cat :string] :boolean])
