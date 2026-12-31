(ns hive-knowledge.hivemind.digest.addon
  "Edge layer: the HIVEMIND digest as IAddon contributions.

   Everything with behaviour lives in hive-knowledge.hivemind.digest.service;
   this namespace only holds the one running DigestService and exposes it to
   the host under two literal keys:

     :hivemind.rows/digest    the row transform (ports/IRowTransform)
     :block/hivemind-digest   the emitter for digests that finished after
                              their row was drained (ports/IDigestOutbox)

   Opt-in, from addon-owned config:

     [:addons \"hive.knowledge\" :hivemind-digest]
     {:enabled? true :max-words 60 :error-chars 160 :timeout-ms 20000
      :model nil :backend nil}

   :model nil falls back to [:models :synthesis], :backend nil to
   [:models :synthesis-backend], the same backend crystal synthesis builds.

   Both keys are contributed through the IAddon `hooks` map (called from
   hive-knowledge.init), so the host deregisters them on addon shutdown;
   `install!`/`uninstall!` do the same by hand for the REPL.

   Late digests: delivery is AT MOST ONCE. The emitter takes a digest before
   the host applies its response budget (hive-mcp.channel.blocks/render), so
   a block the host drops loses the digests it carried. The emitted body is
   kept to `max-emit-chars`, a fraction of that budget, to make a drop rare.

   Known limitation: parked digests are keyed by CALLER only (read-ctx
   :session-id, else the reader id without its project suffix, else
   \"coordinator\"). The block ctx carries no project, so a late digest goes
   to the caller's next response in whatever project that response is for.
   Each entry is tagged with its :project so the reader can tell. Host
   follow-up: pass the project-id in the block ctx, then key parked digests
   by [caller project]."
  (:require [hive-knowledge.hivemind.digest.adapters :as adapters]
            [hive-knowledge.hivemind.digest.ports :as ports]
            [hive-knowledge.hivemind.digest.service :as service]
            [hive-knowledge.host.ext :as ext]
            [malli.core :as m]
            [taoensso.timbre :as log]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def extension-key
  "Row-transform key, applied by the host in sorted key order among the
   :hivemind.rows/* transforms."
  :hivemind.rows/digest)

(def block-key
  "Block emitter key; renders as `---HIVEMIND-DIGEST---`."
  :block/hivemind-digest)

(def config-path [:addons "hive.knowledge" :hivemind-digest])

(def max-per-emit
  "Digests one response's block may carry. The rest wait for the next call."
  4)

(def max-emit-chars
  "Printed size one response's block may reach, a fifth of the host's
   6000-char response budget, so the host rarely has to drop the block."
  1200)

(defonce ^{:private true :doc "The running DigestService, or nil."}
  current
  (atom nil))

(defn service
  "The running DigestService, started on first use."
  []
  (or @current
      (swap! current #(or % (service/digest-service {:config-path config-path})))))

(m/=> service [:=> [:cat] :map])

(defn read-config
  "The addon config map, {} when unset or the host is absent."
  []
  (ports/current-config (adapters/->HostConfig config-path)))

(m/=> read-config [:=> [:cat] :map])

(defn enabled?
  ([] (enabled? (read-config)))
  ([cfg] (true? (:enabled? cfg))))

(m/=> enabled? [:function [:=> [:cat] :boolean] [:=> [:cat :any] :boolean]])

(defn transform
  "Registered `:hivemind.rows/digest` transform: (rows read-ctx) -> rows."
  [rows read-ctx]
  (ports/transform-rows (service) rows read-ctx))

(m/=> transform [:=> [:cat [:sequential :map] :map] [:sequential :map]])

(defn emitter
  "Registered `:block/hivemind-digest` emitter: request ctx -> body or nil.
   nil (no block) is the common case."
  [{:keys [caller-id]}]
  (ports/take-digests (service) (or caller-id "coordinator") max-per-emit max-emit-chars))

(m/=> emitter [:=> [:cat :map] [:maybe [:sequential :map]]])

(defn hooks
  "Extensions to contribute through the IAddon `hooks` map: both keys when the
   digest is enabled, {} otherwise. Never throws."
  ([] (hooks (read-config)))
  ([cfg]
   (if (enabled? cfg)
     {extension-key transform
      block-key emitter}
     {})))

(m/=> hooks [:function [:=> [:cat] :map] [:=> [:cat :any] :map]])

(defn stop!
  "Stop the running service, if any, and forget it. Idempotent."
  []
  (let [[old _] (reset-vals! current nil)]
    (some-> old ports/stop!)
    nil))

(m/=> stop! [:=> [:cat] :nil])

(defn install!
  "Register both keys by hand (REPL, or a host without the hooks path) when
   enabled. Returns the registered keys."
  ([] (install! (read-config)))
  ([cfg]
   (let [hs (hooks cfg)]
     (doseq [[k f] hs] (ext/register! k f))
     (when (seq hs)
       (log/info "hivemind digest: registered" (keys hs)))
     (vec (keys hs)))))

(m/=> install! [:function
                [:=> [:cat] [:vector :keyword]]
                [:=> [:cat :any] [:vector :keyword]]])

(defn uninstall!
  "Deregister both keys and stop the service. Idempotent."
  []
  (ext/deregister! extension-key)
  (ext/deregister! block-key)
  (stop!))

(m/=> uninstall! [:=> [:cat] :nil])
