;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.working-memory.params
  "Which params a workspace write verb takes. A param outside the list is
   refused by name instead of dropped: a dropped `content` lost two handovers
."
  (:require [clojure.string :as str]
            [malli.core :as m]))

(def verb-params
  "Params each write verb reads."
  {:put     #{:workspace :key :claim :status :expected_revision :sha :branch
              :supersedes :run :owner}
   :settle  #{:workspace :key :expected_revision :claim :run}
   :abandon #{:workspace :key :expected_revision :reason :run}})

(def envelope-params
  "Routing and transport params any call may carry. Keys starting with `_`
   are injected by the transport and pass as well."
  #{:command :tool :directory :agent_id :project_id :project-id :id :entity_id
    :async :async-timeout-ms :timeout_ms :compact :depends_on :extra_params})

(defn unknown
  "Sorted names of the non-nil params in PARAMS that VERB does not take and no
   transport adds. Empty when every one is known."
  [verb params]
  (->> params
       (remove (fn [[k v]]
                 (or (nil? v)
                     (contains? (verb-params verb) k)
                     (contains? envelope-params k)
                     (str/starts-with? (name k) "_"))))
       (map (comp name key))
       sort
       vec))

(defn unknown-message
  "The refusal text for the param NAMES that VERB does not take."
  [verb names]
  (str "workspace " (name verb) " does not take " (str/join ", " names)
       "; nothing was written. It takes: "
       (str/join ", " (sort (map name (verb-params verb))))
       (if (= :abandon verb)
         ". Put the text into `reason`."
         ". Put the whole text into `claim`.")))

(m/=> unknown [:=> [:cat :keyword [:maybe :map]] [:vector :string]])
(m/=> unknown-message [:=> [:cat :keyword [:sequential :string]] :string])
