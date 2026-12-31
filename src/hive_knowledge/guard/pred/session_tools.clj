;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.session-tools
  "`:pred/session-hive-tools-lost`: THIS session's hive MCP tools are gone.

   Read from the tail of the session's Claude Code transcript. The tools are
   lost when the last LOSS marker comes after the last RECOVERY marker:

     loss      a tool_use_error naming a missing mcp__hive__ tool, or the
               notice that deferred tools are no longer available because
               their MCP server disconnected, listing mcp__hive__ names
     recovery  the reconnect notices, or any later mcp__hive__ tool_use

   The transcript is found from the event's `:session/id` under
   ~/.claude/projects/*/<session-id>.jsonl, cached per session.

   Total: no session id, no transcript and an unreadable file all answer
   false, so a guard composed with `(not lost)` keeps its normal verdict."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-guard.core.match :as gm]
            [malli.core :as m]))

;;; ---------------------------------------------------------------------------
;;; Promote (pure)
;;; ---------------------------------------------------------------------------

(def ^:private hive-prefix (str "mcp__" "hive__"))

(def ^:private q
  "One double quote: the JSON string delimiter the markers are anchored on."
  "\"")

(def loss-markers
  "Text whose occurrence means the session's hive tools went away. Built from
   pieces so that source quoting them never matches.

   Anchored on the transcript's JSON structure: the marker must OPEN a
   `content` string, as a real tool_result does. Text quoted anywhere else (a
   command, a message, a file body) sits inside a JSON string, where every
   double quote is escaped, so the unescaped quote-colon-quote before it can
   never occur. Unanchored, a session that merely quoted the marker read as
   lost, and its read guards degraded to warnings."
  [(str q "content" q ":" q "<tool_use_error>Error: No such tool" " available: " hive-prefix)])

(def disconnect-notice
  "Notice text that a disconnect produces; it counts as a loss only when a
   hive tool name follows within `notice-window` chars."
  (str "deferred tools are no longer" " available (their MCP server disconnected)"))

(def disconnect-notices
  "`disconnect-notice` anchored where the harness writes it: opening a
   system `text` string, or opening a `content` string after its
   system-reminder tag (the JSON-escaped newline is a literal backslash-n).
   Anchored for the reason `loss-markers` gives."
  [(str q "text" q ":" q "The following " disconnect-notice)
   (str q "content" q ":" q "<system-reminder>\\nThe following " disconnect-notice)])

(def recovery-markers
  "Text whose occurrence means the session's hive tools are callable again."
  [(str "Reconnected to " "hive.")
   (str "\",\"name\":\"" hive-prefix)])

(def reconnect-notice
  (str "deferred tools are available" " again (MCP server reconnected"))

(def notice-window 400)

(defn- last-index [^String text ^String needle]
  (let [i (.lastIndexOf text needle)] (when (>= i 0) i)))

(defn- last-notice-naming-hive
  "Last index of `notice` in `text` that has a hive tool name within
   `notice-window` chars after it, or nil."
  [^String text ^String notice]
  (loop [from (.length text)]
    (let [i (.lastIndexOf text notice (int from))]
      (cond
        (neg? i) nil
        (let [end (min (.length text) (+ i (count notice) notice-window))]
          (str/includes? (subs text i end) hive-prefix)) i
        (zero? i) nil
        :else (recur (dec i))))))

(defn tools-lost?
  "True when the last loss marker in `text` comes after the last recovery
   marker. Pure."
  [text]
  (if-not (string? text)
    false
    (let [loss (keep identity (concat (map #(last-notice-naming-hive text %) disconnect-notices)
                                      (map #(last-index text %) loss-markers)))
          back (keep identity (cons (last-notice-naming-hive text reconnect-notice)
                                    (map #(last-index text %) recovery-markers)))
          l    (when (seq loss) (apply max loss))
          r    (when (seq back) (apply max back))]
      (boolean (and l (or (nil? r) (> l r)))))))

(m/=> tools-lost? [:=> [:cat :any] :boolean])

;;; ---------------------------------------------------------------------------
;;; Boundary
;;; ---------------------------------------------------------------------------

(def tail-bytes
  "How much of the transcript's end is read."
  (* 256 1024))

(defn read-tail
  "The last `n` bytes of `file` as UTF-8, or nil when it cannot be read."
  [file n]
  (try
    (with-open [raf (java.io.RandomAccessFile. (io/file file) "r")]
      (let [len   (.length raf)
            start (max 0 (- len n))
            buf   (byte-array (- len start))]
        (.seek raf start)
        (.readFully raf buf)
        (String. buf "UTF-8")))
    (catch java.io.IOException _unreadable-transcript nil)))

(defonce ^:private transcript-paths (atom {}))

(defn- projects-dir []
  (io/file (System/getProperty "user.home") ".claude" "projects"))

(defn locate-transcript
  "The transcript file of Claude Code session `session-id`, or nil. A found
   path is cached; a miss is not, so a transcript created later is found."
  [session-id]
  (when (and (string? session-id) (not (str/blank? session-id))
             (not (str/includes? session-id "/")))
    (or (get @transcript-paths session-id)
        (when-let [f (some (fn [^java.io.File d]
                             (let [f (io/file d (str session-id ".jsonl"))]
                               (when (.isFile f) f)))
                           (or (.listFiles (projects-dir)) []))]
          (let [p (.getPath ^java.io.File f)]
            (swap! transcript-paths assoc session-id p)
            p)))))

(defn pred-session-hive-tools-lost
  "`:pred/session-hive-tools-lost`: see the namespace docstring."
  [event _match-spec]
  (boolean
   (try
     (some-> (locate-transcript (:session/id event))
             (read-tail tail-bytes)
             tools-lost?)
     (catch Exception _could-not-judge-reads-as-connected false))))

(m/=> pred-session-hive-tools-lost [:=> [:cat :map :any] :boolean])

;; read-tail takes a path string (io/file); a missing or unreadable file is an
;; IOException and answers nil. locate-transcript is total over any value.
(m/=> read-tail [:=> [:cat :string nat-int?] [:maybe :string]])
(m/=> locate-transcript [:=> [:cat :any] [:maybe :string]])

(defn register-preds!
  "Install `:pred/session-hive-tools-lost` in the guard registry. Idempotent."
  []
  (gm/register-pred! :pred/session-hive-tools-lost #'pred-session-hive-tools-lost))

(m/=> register-preds! [:=> [:cat] :any])
