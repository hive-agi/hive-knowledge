(ns hive-knowledge.host.memory-types
  "The host's memory-type registry, soft-resolved.

   An addon that owns a memory type registers it at init so the type carries
   its own description, duration and abstraction instead of the auto-registered
   defaults. With no host on the classpath registration is a no-op: the type
   still works, auto-registered on first write."
  (:require [hive-addon.host :as host]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(host/defsoft register-memory-type!
  'hive-mcp.memory.type-registry/register-memory-type!
  :absent (constantly nil))

(def ^:dynamic *writer*
  "The memory-type writer `register!` calls: (fn [type-kw type-def]).

   nil (the default) means the host's registry, resolved when `register!` is
   called. The host persists every registered type into the user's real
   ~/.config/hive-mcp/config.edn, so a test that installs an addon binds this
   to a writer aimed at a temp file instead.

   DYNAMIC because it is the isolation seam: one binding covers every
   registration the code under test makes, without redefining anything."
  nil)

(defn register!
  "Register memory type TYPE-KW with TYPE-DEF through `*writer*`, or the
   host's registry when unbound. With no host this is a no-op."
  [type-kw type-def]
  ((or *writer* register-memory-type!) type-kw type-def))

(defn available?
  "True when the host's memory-type registry is on the classpath right now."
  []
  (host/available? 'hive-mcp.memory.type-registry/register-memory-type!))
