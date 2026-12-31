(ns hive-knowledge.hivemind.digest.ports
  "Ports of the HIVEMIND digest: the protocols its application layer depends
   on (outbound) and offers (inbound). Adapters implement the outbound ones;
   the addon edge calls the inbound ones. Nothing here knows a thread pool,
   a model vendor or the host.")

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; ---------------------------------------------------------------------------
;; Outbound

(defprotocol ITerminalDigester
  (digest-terminal [this agent-id texts max-words]
    "Digest of one ling's terminal report (texts oldest first) in at most
     max-words, or nil."))

(defprotocol IDigesterSource
  (digester-for [this cfg]
    "An ITerminalDigester for digest config `cfg`, or nil when none can be
     built. May be slow (it can build a backend); never throws.")
  (available? [this cfg]
    "Cheap: false while building a digester for `cfg` is known to fail, so no
     job is scheduled for it. Never throws."))

(defprotocol IMemo
  (recall [this key] "The finished digest for `key`, or nil.")
  (remember! [this key text] "Keep `text` as the digest for `key`."))

(defprotocol IScheduler
  (schedule! [this f]
    "Run the no-arg fn `f` in the background. Answers :queued or :rejected;
     never blocks.")
  (call-within [this timeout-ms f]
    "Run the no-arg fn `f` on a bounded call pool and wait at most
     `timeout-ms`. Answers its value, or nil on timeout or when the pool is
     saturated. Throws what `f` throws.")
  (open? [this] "False once shut down; a job must check it before paying for a call.")
  (shutdown! [this] "Stop accepting work and interrupt running jobs."))

(defprotocol IClock
  (now-ms [this] "Current time in milliseconds."))

(defprotocol IConfigSource
  (current-config [this] "The addon's digest config map, {} when unset."))

;; ---------------------------------------------------------------------------
;; Inbound

(defprotocol IRowTransform
  (transform-rows [this rows read-ctx]
    "The host's :hivemind.rows/* contract: rows -> rows, never longer, every
     row keeping string :a and :e. Never throws."))

(defprotocol IDigestOutbox
  (take-digests [this caller n max-chars]
    "Finished digests parked for `caller`, at most `n` fitting `max-chars`,
     each handed out once. nil when there are none."))

(defprotocol ILifecycle
  (stop! [this] "Release background resources. Idempotent."))
