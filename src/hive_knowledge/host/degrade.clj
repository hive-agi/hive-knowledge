(ns hive-knowledge.host.degrade
  "Counted, logged degradation for a seam that is absent at run time.

   A soft resolve that answers nil must not pass for a feature that ran.
   Every caller that carries on without its seam records it here under a
   keyword naming the seam; the count is readable (`counts`) and the first
   occurrence, then every `warn-every`th, is logged at warn with the detail."
  (:require [malli.core :as m]
            [taoensso.timbre :as log]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def warn-every
  "A degradation is logged on its first occurrence and then every this many."
  100)

(defonce ^:private degradations (atom {}))

(defn record!
  "Count one degradation of `seam` and log it when it is the first or a
   multiple of `warn-every`. Returns the new count."
  ([seam] (record! seam nil))
  ([seam detail]
   (let [n (get (swap! degradations update seam (fnil inc 0)) seam)]
     (when (or (= 1 n) (zero? (mod n warn-every)))
       (log/warn "degraded: seam unavailable" seam {:count n :detail detail}))
     n)))

(defn counts
  "{seam count} of every degradation recorded since the last reset."
  []
  @degradations)

(defn count-of
  "How many times `seam` degraded since the last reset."
  [seam]
  (get @degradations seam 0))

(defn reset-counts!
  "Forget every recorded degradation. Test support."
  []
  (reset! degradations {})
  nil)

(defn absent
  "An :absent fn for hive-addon.host/defsoft: records `seam` and answers
   `value`, whatever the arguments."
  [seam value]
  (fn [& _] (record! seam) value))

(m/=> record! [:function
               [:=> [:cat :keyword] pos-int?]
               [:=> [:cat :keyword :any] pos-int?]])
(m/=> counts [:=> [:cat] [:map-of :keyword pos-int?]])
(m/=> count-of [:=> [:cat :keyword] nat-int?])
(m/=> reset-counts! [:=> [:cat] :nil])
(m/=> absent [:=> [:cat :keyword :any] ifn?])
