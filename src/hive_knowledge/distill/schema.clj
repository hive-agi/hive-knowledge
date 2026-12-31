;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.distill.schema
  "Malli schemas shared by the distill stage (plan KG-LIFECYCLE, decision D3):
   a synthetic cluster is crystallized into ONE pending memory entry, or
   refused.

   Data only: no functions, no side effects.")

(def DistillStatus
  "What the distill stage recorded on a synthetic. nil = never asked."
  [:enum :created :refused])

(def SyntheticView
  "The distill stage's view of a :kg-synthetic/* entity (see
   hive-knowledge.distill.crystallize/synthetic->view)."
  [:map
   [:id :string]
   [:type [:maybe :keyword]]
   [:label [:maybe :string]]
   [:scope [:maybe :string]]
   [:members [:vector :string]]
   [:confidence [:maybe number?]]
   [:distill-status [:maybe DistillStatus]]])

(def Member
  "A member entry as the prompt reads it (see crystallize/entry->member)."
  [:map
   [:id :string]
   [:type [:maybe :string]]
   [:tags [:vector :string]]
   [:text :string]])

(def Message
  "One chat message as crystal.synthesis/run-synthesis takes it."
  [:map [:role [:enum "system" "user"]] [:content :string]])

(def CreateAction
  "The crystallizer found a shared claim: write one entry."
  [:map
   [:action [:= :create]]
   [:type [:enum :principle :learning]]
   [:title :string]
   [:content :string]])

(def RefuseAction
  "The crystallizer found no shared claim, or its answer could not be read.
   :cause :model = the model refused; :malformed = the answer broke the
   format; :unavailable = no answer at all (no provider, gate refusal)."
  [:map
   [:action [:= :refuse]]
   [:reason :string]
   [:cause {:optional true} [:enum :model :malformed :unavailable]]])

(def CrystallizerAnswer
  "What a crystallizer port answers for one synthetic."
  [:or CreateAction RefuseAction])

(def EntryDraft
  "The memory entry the orchestrator writes for a :create answer."
  [:map
   [:type [:enum "principle" "learning"]]
   [:title :string]
   [:content :string]
   [:tags [:vector :string]]
   [:duration :string]
   [:derived-from [:vector :string]]])

(def Ledger
  "Per-UTC-day spend: how many crystallizer calls ran on :day."
  [:map [:day :int] [:count nat-int?]])

(def Caps
  "Cap knobs (a subset of the [:kg-lifecycle :distill] config)."
  [:map
   [:per-wrap-cap {:optional true} nat-int?]
   [:per-day-cap {:optional true} nat-int?]])

(def SelectOpts
  "Candidate selection knobs."
  [:map
   [:limit {:optional true} nat-int?]
   [:min-members {:optional true} pos-int?]
   [:max-members {:optional true} pos-int?]])
