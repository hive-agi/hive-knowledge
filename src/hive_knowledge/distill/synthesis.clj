;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.distill.synthesis
  "The :synthesis crystallizer adapter: one call through the existing LLM
   boundary, hive-knowledge.crystal.synthesis/run-synthesis, with its deps
   (host-synthesis-deps: enclave gate, backend factory, model chain). No new
   client. The answer is read by crystallize/parse-answer."
  (:require [hive-knowledge.crystal.synthesis :as synth]
            [hive-knowledge.distill.adapters :as adapters]
            [hive-knowledge.distill.crystallize :as cz]
            [hive-knowledge.distill.schema :as ds]
            [malli.core :as m]))

(defn with-model
  "`deps` whose model chain is replaced by the one `model` string (a
   provider:model id, or a bare id on the configured synthesis backend).
   nil `model` keeps the synthesis chain."
  [deps model]
  (if (string? model)
    (assoc deps :models [(synth/provider-model (:btype deps) model)])
    deps))

(m/=> with-model [:=> [:cat :map [:maybe :string]] :map])

(defn answer-from-result
  "Pure: the crystallizer answer for a run-synthesis `result`."
  [result]
  (cond
    (:skipped result) {:action :refuse :cause :unavailable
                       :reason "the enclave LLM gate refused every provider"}
    (string? (:content result)) (cz/parse-answer (:content result))
    :else {:action :refuse :cause :unavailable
           :reason "no synthesis model answered"}))

(m/=> answer-from-result [:=> [:cat [:maybe :map]] ds/CrystallizerAnswer])

(defn synthesis-crystallizer
  "A crystallizer over `deps` (crystal.synthesis/host-synthesis-deps shape;
   tests pass :models, :backend-for and :attempt). The member entries are
   handed to the enclave gate as the entries the prompt carries."
  [deps]
  (fn [view members]
    (answer-from-result
     (synth/run-synthesis deps
                          (cz/build-messages view members)
                          (mapv #(select-keys % [:id :type :tags]) members)))))

(m/=> synthesis-crystallizer [:=> [:cat :map] ifn?])

(defmethod adapters/crystallizer :synthesis
  [cfg ctx]
  (synthesis-crystallizer (with-model (or (:deps ctx) (synth/host-synthesis-deps))
                                      (:model cfg))))
