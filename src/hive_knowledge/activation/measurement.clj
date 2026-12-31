;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.activation.measurement
  "Pure aggregation of a FROZEN activation measurement window.

   The input is data already captured from the frontier and drain ledgers,
   plus the rendered pin/proposal payloads that actually went on the wire.
   This namespace has no ledger, clock, store, or host dependency: it cannot
   refresh an observation, reset a window, or read memory contents.

   Access-delta conversion is an UPPER BOUND on the frontier's causal
   contribution. A read prompted by anything else also increments access.
   Drain offers are delivery/shelf observations, not frontier conversions.")

(defn- rows
  "The supplied collection as a vector; an omitted group is empty."
  [xs]
  (vec (or xs [])))

(defn- ratio
  "A ratio over an explicitly non-empty population, otherwise nil."
  [numerator denominator]
  (when (pos? denominator)
    (double (/ numerator denominator))))

(defn- sum
  [f xs]
  (reduce + 0 (map f xs)))

(defn frontier-summary
  "Aggregate frozen `activation.telemetry/conversion-report` rows.

   Conversion belongs to MEASURABLE rows only. Unknown rows stay visible and
   never become zeroes in the denominator. No rows, or no measurable rows,
   yields a nil rate. `:offers` is an offer count; the other observations are
   entry counts. The report is an upper bound, never a causal estimate."
  [frontier-rows]
  (let [rs (rows frontier-rows)
        measurable (remove :unknown? rs)
        n (count measurable)]
    {:observations (count rs)
     :offers (sum #(or (:offers %) 0) rs)
     :measurable n
     :unknown (count (filter :unknown? rs))
     :converted (count (filter :converted? measurable))
     :rate (ratio (count (filter :converted? measurable)) n)
     :interpretation :access-delta-upper-bound}))

(defn- mean
  [xs]
  (when (seq xs)
    (double (/ (reduce + 0 xs) (count xs)))))

(defn- extreme-or-nil
  [f xs]
  (when (seq xs)
    (apply f xs)))

(defn commitment-summary
  "Aggregate the retained `drain-telemetry/commitment-log` rows without
   inventing a metric when the corresponding population is empty."
  [commitment-rows]
  (let [rs (rows commitment-rows)]
    {:observations (count rs)
     :worst-critical-atom-recall
     (extreme-or-nil min (keep :critical-atom-recall rs))
     :mean-weighted-atom-recall
     (mean (keep :weighted-atom-recall rs))
     :worst-round-trip-recoverability
     (extreme-or-nil min (keep :round-trip-recoverability rs))
     :mean-commitment-density
     (mean (keep :commitment-density rs))
     :withheld-by-class
     (apply merge-with + {} (map #(or (:withheld-by-class %) {}) rs))}))

(defn drain-summary
  "Aggregate frozen `drain-telemetry/shelf-report` rows and, separately, the
   retained per-drain commitment rows. These rows describe delivery and shelf
   pressure; they are not access-delta conversion observations."
  [drain-rows commitment-rows]
  (let [rs (rows drain-rows)
        offers (sum #(or (:offers %) 0) rs)
        delivered (sum #(or (:delivered %) 0) rs)]
    {:observations (count rs)
     :offers offers
     :delivered delivered
     :offer-per-delivery (ratio offers delivered)
     :commitment (commitment-summary commitment-rows)}))

(defn- wire-chars
  "Count the captured string itself: delimiters and newlines are wire cost too."
  [payload]
  (count (or payload "")))

(defn- wire-summary
  [payloads]
  (let [ps (rows payloads)
        chars (mapv wire-chars ps)]
    {:observations (count ps)
     :wire-chars (reduce + 0 chars)
     :mean-wire-chars (mean chars)
     :max-wire-chars (extreme-or-nil max chars)}))

(defn report
  "Build an aggregate-only report from a supplied, frozen capture.

   Input keys, all optional and defaulting to empty:
     :frontier-rows   conversion-report rows captured at the window's end
     :drain-rows      drain shelf-report rows from the same frozen window
     :commitment-rows retained per-drain metrics
     :rendered        {:pins [...] :proposals [...]}, each item the rendered
                      string for one response, delimiters included

   Rendered strings are counted, never echoed into the result. This function
   deliberately does not accept a lookup function: conversion is measured by
   the frozen rows, not by a hidden store read. Drain observations are kept
   apart from frontier observations, and pin costs apart from proposal costs."
  [{:keys [frontier-rows drain-rows commitment-rows rendered]}]
  {:frontier (frontier-summary frontier-rows)
   :drain (drain-summary drain-rows commitment-rows)
   :wire {:pins (wire-summary (:pins rendered))
          :proposals (wire-summary (:proposals rendered))}
   :interpretation
   {:conversion :access-delta-upper-bound
    :causal-contribution :not-identified
    :note (str "An access increase may have any cause; this conversion rate "
               "upper-bounds the frontier's causal contribution. Drain offers "
               "and deliveries are separate observations. Wire chars count "
               "captured rendered strings, not bytes or estimated tokens.")}})
