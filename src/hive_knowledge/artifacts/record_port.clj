;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.artifacts.record-port
  "The one door to `hive-spi.artifact.record` (ArtifactRecord, record->tags).

   That namespace ships in hive-spi after 1.4.18 (PR hive-agi/hive-spi#3, not
   merged or released when this was written), and deps.edn here pins hive-spi to
   a released coordinate. The repository's form for an unreleased sibling is
   the gitignored `local.deps.edn` overlay, which never ships, so deps.edn is
   not touched. Every use of the schema goes through this namespace and
   resolves it softly at call time: on a hive-spi without it, `available?` is
   false and every verb answers :schema-absent with the fix, instead of the
   addon failing to load.

   The verbs take the schema as a PORT value (`port`, a map of fns) in their
   ctx under :schema, so a test hands in its own and needs no unreleased
   classpath. Delete the soft resolve once a released hive-spi carries the
   namespace."
  (:require [hive-addon.host :as host]
            [malli.core :as m]))

(def record-ns
  "The namespace this port stands for."
  'hive-spi.artifact.record)

(def ^:private needed
  "Every var of the namespace the verbs use. All must resolve: a partial build
   would write records with no lane tag."
  '[hive-spi.artifact.record/valid?
    hive-spi.artifact.record/explain
    hive-spi.artifact.record/record->tags
    hive-spi.artifact.record/kinds])

(defn available?
  "True when every var the verbs need of `hive-spi.artifact.record` resolves."
  []
  (every? host/available? needed))

(defn- soft-call
  "Call hive-spi.artifact.record/NAME with ARGS, or nil when it is absent."
  [name args]
  (when-let [v (host/resolve-var (symbol "hive-spi.artifact.record" name))]
    (apply v args)))

(defn valid?
  "True when X conforms to ArtifactRecord. False when the schema is absent."
  [x]
  (boolean (soft-call "valid?" [x])))

(defn explain
  "The malli explanation of X against ArtifactRecord; nil when X conforms or
   the schema is absent."
  [x]
  (soft-call "explain" [x]))

(defn record->tags
  "The tags a registry stores beside RECORD. [] when the schema is absent."
  [record]
  (vec (or (soft-call "record->tags" [record]) [])))

(defn sha12
  "The first 12 hex characters of SHA256."
  [sha256]
  (subs sha256 0 12))

(defn kinds
  "The closed set of artifact kinds, as keywords. [] when the schema is absent."
  []
  (if-let [v (host/resolve-var 'hive-spi.artifact.record/kinds)]
    (vec @v)
    []))

(defn port
  "The live schema port: a map of the fns the verbs call."
  []
  {:available?   available?
   :valid?       valid?
   :explain      explain
   :record->tags record->tags
   :kinds        kinds})

(m/=> available? [:=> [:cat] :boolean])
(m/=> valid? [:=> [:cat :any] :boolean])
(m/=> record->tags [:=> [:cat :any] [:vector :string]])
(m/=> kinds [:=> [:cat] [:vector :keyword]])
