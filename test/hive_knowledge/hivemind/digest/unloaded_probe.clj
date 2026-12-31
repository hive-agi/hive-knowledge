(ns hive-knowledge.hivemind.digest.unloaded-probe
  "Loadable namespace that no test requires. addon-test resolves a var in it
   to prove that addon shutdown does not load namespaces.")

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn f [] :loaded)
