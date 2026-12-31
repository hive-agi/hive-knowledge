;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.activation.addon
  "Addon glue — registers the activation provider under hive-mcp's
   `:memory/activation` extension at addon-init time.

   hive-mcp.channel.activation looks the key up per tool call and merges the
   answer into the drain ctx. Without this hook the drain ctx is the harvested
   cues alone — a clean degraded mode, byte for byte today's behaviour. DIP:
   hive-mcp never learns what a rule is.

   The key is written as a LITERAL, not read from the host namespace: an addon
   bridges through the registry contract and must not compile-depend on the
   host's internals. Same shape as
   `hive-knowledge.catchup.lens-addon`'s `:catchup/lens`."
  (:require [hive-knowledge.activation.defaults :as defaults]
            [hive-knowledge.activation.engine :as engine]
            [hive-knowledge.host.ext :as ext]
            [taoensso.timbre :as log]
            [hive-knowledge.activation.fleet :as fleet]
            [hive-knowledge.activation.block :as block]
            [malli.core :as m]))

(def extension-key
  "Registry key hive-mcp's drain seam looks up. Mirrors
   `hive-mcp.channel.extension-key`."
  :memory/activation)

(defn provider
  "Registered `:memory/activation` provider: activation ctx -> {:pins #{id}}.

   `engine/activate` produces pins and frontier proposals together, from one
   spread. The pins are this key's business and are returned; the proposals are
   RESPONSE content, which this key is deliberately not a channel for, so they
   are stashed for the `:block/frontier` emitter to drain in the same request.

   Rescue-wrapped here as well as at the seam, so a rule that throws costs the
   pins and nothing else."
  [{:keys [caller-id] :as ctx}]
  (try
    (let [{:keys [pins frontier]} (engine/activate ctx)]
      (block/put! (or caller-id "coordinator") frontier)
      (cond-> {} (seq pins) (assoc :pins pins)))
    (catch Throwable t
      (log/debug t "activation: engine threw; no pins this call")
      {})))

(defn install!
  "Install the default rules plus whatever the fleet routing file yields, and
   register both extensions this addon owns. Idempotent / REPL-safe. Returns
   the provider fn.

   TWO keys, and the split is the point:

     :memory/activation   steers the memory DRAIN (pins, tokens, floor-cap)
     :block/frontier      contributes a delimited BLOCK to the response

   The host renders any `:block/*` emitter and names none of them, so a second
   block from this or any other addon is a `register!` here plus a config entry
   naming the addon, never a commit in hive-mcp.

   The two rule sets also answer different questions: `defaults` is CORRECTIVE
   (you are about to edit a form, here is the convention), `fleet` is
   NAVIGATIONAL (you want to crawl a website, that is hive-crawl). Fleet rules
   are derived from `docs/fleet-routing.edn` and simply do not appear when that
   file is absent."
  []
  (let [n (defaults/install!)
        f (fleet/install!)]
    (ext/register! extension-key provider)
    (ext/register! block/extension-key block/emitter)
    (log/info "activation: registered" extension-key "and" block/extension-key
              "with" n "default rules and" f "fleet rules")
    provider))

;; =============================================================================
;; Contracts
;; =============================================================================

(def PinsAnswer
  "The `:memory/activation` answer: pins only, absent when empty."
  [:map [:pins {:optional true} [:set :any]]])

(m/=> provider [:=> [:cat [:maybe :map]] PinsAnswer])
(m/=> install! [:=> [:cat] [:=> [:cat [:maybe :map]] PinsAnswer]])
