;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.contract-coverage-10-test
  "Contract-coverage gate for batch hive-knowledge-10 (cov-fleet):
   guard/pred, guard/projection, hivemind/digest (+ adapters), host/*.
   Every public defn carries an `m/=>` contract or a reasoned exemption.
   CI keeps the number."
  {:clj-kondo/config '{:lint-as {hive-schemas.coverage/deftest-contract-coverage clojure.core/def}}}
  (:require [hive-schemas.coverage :as cov]))

(cov/deftest-contract-coverage batch-10-is-contracted
  {:paths  ["src/hive_knowledge/guard/pred"
            "src/hive_knowledge/guard/projection"
            "src/hive_knowledge/hivemind/digest.clj"
            "src/hive_knowledge/hivemind/digest"]
   :exempt {}})

(cov/deftest-contract-coverage batch-10-host-is-contracted
  {:paths  ["src/hive_knowledge/host"]
   :exempt {'hive-knowledge.host.catchup/available?
            "Host-presence probe: no arguments, boolean over soft-resolved host vars; the soft-resolution seam (hive-addon.host/defsoft) is the contract's content, a m/=> would only restate [] -> :boolean."
            'hive-knowledge.host.cloak/available?
            "Same host-presence probe shape as host.catchup/available?."
            'hive-knowledge.host.ext/available?
            "Same host-presence probe shape as host.catchup/available?."
            'hive-knowledge.host.kg/available?
            "Same host-presence probe shape as host.catchup/available?."
            'hive-knowledge.host.memory-types/available?
            "Same host-presence probe shape as host.catchup/available?."
            'hive-knowledge.host.role-addon/available?
            "Same host-presence probe shape as host.catchup/available?."
            'hive-knowledge.host.swarm/available?
            "Same host-presence probe shape as host.catchup/available?."
            'hive-knowledge.host.memory-types/register!
            "Effectful registration writer: (type-kw type-def) -> whatever the bound *writer* or the host's registry returns (a soft-resolved host call, shape owned by the host, nil when absent). Its only truthful output schema is :any, an :any-saturated contract."
            'hive-knowledge.host.cloak/seal-intent?
            "Write params arrive as an open JSON-decoded map (any values); the fn only inspects three keys for truthiness. Input :map output :boolean would be honest but adds nothing the one-line body does not say; the seal refusal path is exercised by guard suites."
            'hive-knowledge.host.cloak/permit
            "Thin passthrough to the soft-resolved hive-cloak.api/permit: the verdict map's shape is owned by hive-cloak, not this repo, so a truthful schema cannot be written here without a cross-repo dependency. allowed?, the boolean face callers use, is exempted on the same grounds."
            'hive-knowledge.host.cloak/allowed?
            "Same passthrough shape as host.cloak/permit (gate, entries, provider are hive-cloak's types)."
            'hive-knowledge.host.cloak/local-asker
            "Constructor of an asker map whose :ask! value is a caller-supplied fn of hive-cloak's request type; the request shape lives in hive-cloak, so the honest contract here is (any, ifn?) -> :map, half :any-saturated."
            'hive-knowledge.host.cloak/ask!
            "Dispatch to the asker's fn or the soft-resolved hive-cloak.api/ask!: returns hive-cloak's Result, a shape owned by hive-cloak; see permit."
            'hive-knowledge.host.cloak/channel
            "Reads :channel off a local asker or delegates to hive-cloak: returns a keyword either way, but the asker input is hive-cloak's opaque asker map; see permit."}})
