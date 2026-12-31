;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.memory-index
  "Names the offending lines when a MEMORY.md write is refused.

   The rules `:guard/memory-index-pointer-lines-edit` / `-write` refuse an Edit or Write of MEMORY.md whose text
   holds a line that is not a pointer citing a hive id. Their reason states the
   format but not WHICH line failed, so an agent rewrote a valid pointer twice
   when the real culprit was a partial anchor line.

   `enrich` attaches `[:guard/details rule-id]` for those rules: each
   non-pointer line, numbered within the written text, and the hint that the
   text is judged line by line, so an Edit must anchor on whole lines. The
   engine appends the detail to the rule's reason. Pure except for nothing:
   it reads only the event."
  (:require [clojure.string :as str]
            [malli.core :as m]))

(def rule-ids
  "Rule id -> the tool input key whose text it judges."
  {:guard/memory-index-pointer-lines-edit  :new_string
   :guard/memory-index-pointer-lines-write :content})

(def ^:private pointer-line
  #"[ \t]*-[^\n]*\bhive [0-9]{14}-[0-9a-f]{8}\b[^\n]*")

(def ^:private memory-md
  #"(?i).*/\.claude/projects/[^/]+/memory/MEMORY\.md")

(defn offending-lines
  "`[[n line] ...]`: the 1-based numbered lines of `text` that are neither
   blank nor a pointer citing a hive id. Pure."
  [text]
  (into []
        (keep-indexed (fn [i line]
                        (when-not (or (str/blank? line) (re-matches pointer-line line))
                          [(inc i) line])))
        (str/split-lines (str text))))

(m/=> offending-lines [:=> [:cat :any] [:vector [:tuple :int :string]]])

(defn detail
  "Human text naming each offending line of `text`, or nil when none. Pure."
  [text]
  (when-let [bad (seq (offending-lines text))]
    (str "Lines that do not cite a hive id (numbered within the text you wrote):\n"
         (str/join "\n" (for [[n line] bad]
                          (str "  line " n ": " (pr-str (if (> (count line) 160)
                                                         (str (subs line 0 160) "...")
                                                         line)))))
         "\nThe text is judged line by line, so an Edit anchored on part of a line is judged "
         "on that fragment: anchor old_string/new_string on whole lines.")))

(m/=> detail [:=> [:cat :any] [:maybe :string]])

(defn- input [event k]
  (let [in (:tool/input event)]
    (when (map? in) (or (get in k) (get in (name k))))))

(defn enrich
  "Guard-seam enricher: for an Edit/Write of MEMORY.md, put `detail` under
   `[:guard/details rule-id]` for the rule judging that tool. Total."
  [event]
  (try
    (let [path (input event :file_path)]
      (if-not (and (string? path) (re-matches memory-md path))
        event
        (reduce (fn [e [rid k]]
                  (if-let [d (some-> (input event k) detail)]
                    (assoc-in e [:guard/details rid] d)
                    e))
                event
                rule-ids)))
    (catch Exception _malformed-event-gets-no-detail event)))

(m/=> enrich [:=> [:cat :any] :any])
