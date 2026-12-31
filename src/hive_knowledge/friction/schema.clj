;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.friction.schema
  "Value objects of the tool-friction domain.

   A FrictionReport is one agent's account of one tool getting in its way (or,
   as :praise, of one tool doing exactly the right thing). It is the unit every
   intake path produces: an explicit call, a ling's end-of-run retro, or the
   host's automatic observation of a failed call.

   Pure data. No I/O. The store and the addon read these defs; the trifecta
   tests synthesize generators and mutants from them.")

(def Kind
  "What kind of friction. :praise is the counterweight: evidence that a
   behaviour is relied upon and must not be 'fixed' away."
  [:enum :bug :wrong-doc :missing-capability :unclear-error :param-shape
   :slow :discoverability :praise])

(def Cost
  "What the friction cost the reporting agent, worst first."
  [:enum :blocked :detour :papercut :none])

(def Origin
  "Which intake path produced the report."
  [:enum :explicit :retro :auto])

(def AgentKind
  [:enum :ling :swarm :hivemind :coordinator :human])

(def Status
  "Lifecycle status tags. Legacy intermediate statuses remain readable, while
   new closures use resolved/<reason>."
  [:enum :open :clustered :fixing :fixed :wontfix
   :resolved/fixed :resolved/wontfix :resolved/duplicate
   :resolved/stale :resolved/not-reproducible])

(def Resolution
  "The closed set of reasons an open friction can be resolved."
  [:enum :fixed :wontfix :duplicate :stale :not-reproducible])

(def Text
  "A non-empty line of text."
  [:string {:min 1 :max 2000}])

(def FrictionReport
  [:map
   [:tool Text]
   [:command {:optional true} [:maybe Text]]
   [:kind Kind]
   [:cost Cost]
   [:observed Text]
   [:expected {:optional true} [:maybe Text]]
   [:workaround {:optional true} [:maybe Text]]
   [:repro {:optional true} [:maybe Text]]
   [:origin Origin]
   [:agent-id {:optional true} [:maybe Text]]
   [:agent-kind {:optional true} [:maybe AgentKind]]
   [:model {:optional true} [:maybe Text]]
   [:owner {:optional true} [:maybe Text]]
   ;; Caller labels (e.g. a campaign or run ledger). Stored as plain tags,
   ;; never part of the identity; contract tag families are filtered out.
   [:tags {:optional true} [:maybe [:vector {:gen/max 4} [:string {:min 1 :max 200}]]]]])

(def Fingerprint
  "Stable identity of 'the same friction': 12 lowercase hex chars."
  [:re #"^[0-9a-f]{12}$"])

(def Tag [:string {:min 1}])

(def Tags [:vector Tag])

(def Summary
  "One open friction as the catchup block and the list command show it."
  [:map
   [:id :string]
   [:tool-cmd :string]
   [:kind :keyword]
   [:cost :keyword]
   [:count pos-int?]
   [:agents [:set :string]]
   [:status :keyword]])

(def SummaryRead
  "A Summary as `entry->summary` reads it back from ANY stored tags. Same keys
   as Summary, but :count is whatever the `friction-count:` tag parses to (a
   hand-written `friction-count:0` reads as 0), so it is an :int, not pos-int?."
  [:map
   [:id :string]
   [:tool-cmd :string]
   [:kind :keyword]
   [:cost :keyword]
   [:count :int]
   [:agents [:set :string]]
   [:status :keyword]])

(def StoredEntry
  "A memory entry as the store port answers it, read by the friction and
   hypothesis code: an id, a type, the content and the tags. Open: a store
   adds its own keys."
  [:map
   [:id {:optional true} [:maybe :string]]
   [:type {:optional true} [:maybe [:or :string :keyword]]]
   [:content {:optional true} [:maybe :string]]
   [:tags {:optional true} [:maybe [:sequential {:gen/max 6} [:or :string :keyword]]]]])

(def ResolveOpts
  "What closes an open friction: a Resolution and its optional evidence.
   A :fixed resolution needs :ref and :branch (core/resolve-tags)."
  [:map
   [:resolution {:optional true} [:maybe :keyword]]
   [:duplicate-of {:optional true} [:maybe :string]]
   [:ref {:optional true} [:maybe :string]]
   [:branch {:optional true} [:maybe :string]]
   [:note {:optional true} [:maybe :string]]])
