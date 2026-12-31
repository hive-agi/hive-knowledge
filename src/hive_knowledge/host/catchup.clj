(ns hive-knowledge.host.catchup
  "The host's catchup relevance and hierarchy helpers, soft-resolved.

   Both are pure computations the host happens to own. With no host on the
   classpath they answer nil, which the lens call sites already treat as \"no
   topic tags\" and \"no hierarchy\"; the lens then degrades to an unfiltered
   view rather than failing to load."
  (:require [hive-addon.host :as host]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(host/defsoft topic-tags 'hive-mcp.tools.catchup.relevance/topic-tags
  :absent (constantly #{}))

(host/defsoft compute-hierarchy-project-ids
  'hive-mcp.tools.catchup.hierarchy/compute-hierarchy-project-ids
  :absent (constantly nil))

(defn available?
  "True when the host's catchup helpers are on the classpath right now."
  []
  (host/available? 'hive-mcp.tools.catchup.relevance/topic-tags))
