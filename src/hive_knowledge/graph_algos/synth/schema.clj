;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.synth.schema
  "Value objects of the synth loops, for their `m/=>` contracts.

   Pure data. A hive-dsl Result is {:ok v} or {:error kw ...}; the loops'
   lookups and top-n readers answer node ids (strings in the live KG) with
   numeric scores."
  (:require [hive-knowledge.graph-algos.protocols :as p]
            [malli.core :as m]))

(def NodeId
  "A KG node id. The live KG keys nodes by string id."
  [:string {:gen/elements ["a" "b" "c" "d"]}])

(def Err
  "The err arm of a hive-dsl Result."
  [:map [:error :keyword]])

(defn ok-of
  "A hive-dsl Result whose ok value is SCHEMA."
  [schema]
  [:or [:map [:ok schema]] Err])

(def Ranked
  "[[id score] ...], best first."
  [:vector [:tuple NodeId number?]])

(def ^:private Ref
  [:fn {:error/message "should be an atom"} #(instance? clojure.lang.IAtom %)])

(def Scheduler
  "What scheduler/start!, stop!, resume! and status-all read: the scheduler's
   registry and executor atoms. Generates a fresh, empty scheduler."
  [:map {:gen/fmap (fn [_] {:registry (atom {}) :executor (atom nil)}) :gen/schema :nil}
   [:registry Ref]
   [:executor Ref]])

(def SynthLoop
  "An ISynthLoop instance."
  [:fn {:error/message "should satisfy ISynthLoop"} #(satisfies? p/ISynthLoop %)])

(m/=> ok-of [:=> [:cat [:or :keyword vector?]] [:tuple [:= :or] vector? vector?]])
