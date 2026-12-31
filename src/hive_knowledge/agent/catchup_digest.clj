;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.agent.catchup-digest
  "Extends catchup with KG digest briefing and emergence detection.
   Applied via alter-var-root at addon init time (same pattern as catchup_enrichment.clj).

   Appends a dedicated content block to the catchup response with:
   - :top-nodes — top ranked nodes (PageRank-inspired)
   - :clusters — theme clusters (label propagation)
   - :bridges — cross-cluster bridge nodes
   - :narrative — human-readable digest summary
   - :emergent-clusters — detected emergent L3 clusters (if available)"
  (:require [clojure.data.json :as json]
            [hive-dsl.result :refer [rescue]]
            [taoensso.timbre :as log]
            [hive-knowledge.lifecycle.wrap-var :as wrap]
            [malli.core :as m]
            [hive-dsl.resolve :refer [try-resolve]]))

;; --- Infrastructure -----------------------------------------------------------

(defn- wrap-var!
  "Install a wrapper on `sym` through hive-knowledge.lifecycle.wrap-var, which
   stashes the unwrapped root so a hot reload re-wraps instead of skipping.
   wrapper-fn: (fn [original-fn] -> replacement-fn)."
  [sym meta-key wrapper-fn log-msg]
  (wrap/wrap-var! sym meta-key wrapper-fn log-msg))

;; --- Domain: digest enrichment ------------------------------------------------

(defn- resolve-project-id
  "Resolve project-id from directory, same as catchup handler does."
  [directory]
  (when-let [f (try-resolve 'hive-mcp.tools.memory.scope/get-current-project-id)]
    (f directory)))

(defn- resolve-descendants
  "Descendant project-ids via HCR tree cache. [] if none."
  [project-id]
  (or (rescue nil
              (when-let [f (try-resolve 'hive-mcp.project.tree/get-descendant-scopes)]
                (f project-id)))
      []))

(def ^:private ^:const digest-timeout 10000)

(defn- run-digest
  "Call full-digest with scope-set (project-id + descendants) so a single
   edge walk covers parent + children. Without HCR, parents like 'hive'
   (0 direct edges, all 3240 under children) yield empty digests."
  [project-id]
  (when-let [digest-fn (try-resolve 'hive-knowledge.graph.digest/full-digest)]
    (let [descendants (resolve-descendants project-id)
          n-desc      (count descendants)
          scope       (if (pos? n-desc)
                        (set (cons project-id descendants))
                        project-id)
          digest      (digest-fn {:scope scope :limit 30 :format "full"})]
      (cond-> digest
        (and digest (pos? n-desc))
        (assoc :title (str "KG Digest: " project-id " (+" n-desc " descendants)")
               :narrative (format "KG Digest for scope '%s' (+%d descendants) — %d top nodes, %d clusters, %d bridges."
                                  project-id n-desc
                                  (count (:top-nodes digest))
                                  (count (:clusters digest))
                                  (count (:bridges digest))))))))

(defn- run-emergence
  "Detect emergent clusters for project. Returns cluster vector or nil."
  [project-id]
  (when-let [detect-fn (try-resolve 'hive-knowledge.graph.emergence/detect-emergent-clusters)]
    (detect-fn {:scope project-id})))

(defn- enrich-catchup-with-digest
  "Append KG digest block to catchup response.
   Response is a vector of content blocks; we append one more.
   Non-fatal: returns original response on any failure.
   Runs digest and emergence in parallel with timeout guard."
  [response args]
  (rescue response
          (let [directory  (:directory args)
                project-id (resolve-project-id directory)
                fd (future (run-digest project-id))
                fe (future (rescue nil (run-emergence project-id)))
                digest (deref fd digest-timeout nil)]
            (if-not digest
              (do (future-cancel fd) (future-cancel fe) response)
              (let [emergence (deref fe digest-timeout nil)
                    digest-data (cond-> {:_block "kg-digest"
                                         :top-nodes  (:top-nodes digest)
                                         :clusters   (:clusters digest)
                                         :bridges    (:bridges digest)
                                         :narrative  (:narrative digest)
                                         :stats      (:stats digest)}
                                  emergence (assoc :emergent-clusters emergence))]
                (if (vector? response)
                  (conj response {:type "text" :text (json/write-str digest-data)})
                  response))))))

;; --- Wiring -------------------------------------------------------------------

(defn wrap-catchup-with-digest!
  "Wrap handle-native-catchup to append KG digest content block.
   Idempotent — tracks wrapping via metadata to prevent double-wrap."
  []
  (wrap-var!
   'hive-mcp.tools.catchup/handle-native-catchup
   ::digest-wrapped?
   (fn [original-fn]
     (fn [args]
       (let [response (original-fn args)]
         (enrich-catchup-with-digest response args))))
   "catchup-digest: wrapped handle-native-catchup for KG digest briefing"))

;; true when the wrapper was installed, nil when the host var is absent or
;; already wrapped (wrap-var/wrap-var!'s answer)
(m/=> wrap-catchup-with-digest! [:=> [:cat] [:maybe :boolean]])
