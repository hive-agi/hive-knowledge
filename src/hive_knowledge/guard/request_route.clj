;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.request-route
  "WHERE an agent asks the operator for a guard waiver or a project
   permission: one route every session can call. Pure.

   The guard's own `guard` tool is not in the visible tool roots
   ([:tool-roots :visible]), so tools/list hides it, a Claude Code session
   never loads it, and the `guard command=waiver ...` a refusal used to name
   could not be called. The guard addon
   therefore contributes its REQUEST verbs as the `subdomain` of `root`, a
   kernel root every session sees, child lings included. Every refusal and
   ask footer spells the call through `call`, so the text a refusal prints
   and the route the addon registers are the same data and cannot drift.

   Asking grants nothing. A request verb puts the question to the operator
   through the guard's IConsent channel (hive-knowledge.host.cloak); only an
   explicit yes grants, and only for the session and the rule or project it
   names."
  (:require [malli.core :as m]))

(def root
  "The visible tool root the request verbs are contributed to."
  "project")

(def subdomain
  "The subdomain of `root` the request verbs live under."
  "guard")

(def verbs
  "The request verbs, in the order help lists them. Each only ASKS."
  ["waiver" "permission"])

(defn command
  "The `command` value that reaches request verb `verb` on `root`."
  [verb]
  (str subdomain " " verb))

(m/=> command [:=> [:cat :string] :string])

(defn call
  "The call that reaches request verb `verb` with `args`, a sequence of
   [param text] pairs written param=text in order, as a refusal prints it."
  [verb args]
  (apply str root " command=\"" (command verb) "\""
         (map (fn [[k v]] (str " " (name k) "=" v)) args)))

(m/=> call [:=> [:cat :string [:sequential [:tuple [:or :keyword :string] :any]]] :string])
