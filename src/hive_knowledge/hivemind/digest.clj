(ns hive-knowledge.hivemind.digest
  "Coalesce a HIVEMIND piggyback drain per ling. Pure.

   Lifecycle rows (started/progress) fold into the ling's terminal row, which
   counts them in :n; an error reduces to `Class status: line`; a long message
   clips at :max-words and says how many words it dropped in :clip.

   A row that hides raw content carries :since, the earliest :ts it hides, so
   a reader can fetch the raw history from that point. :ts itself is the
   host's internal field: it is left alone here and the host strips it after
   the transform chain, so the wire shape never gains it."
  (:require [clojure.string :as str]
            [malli.core :as m]))

(def Row
  "A hivemind piggyback row: open map, string :a (agent) and :e (event name)."
  [:map [:a :string] [:e :string]])

(def StageOpts
  "Stage options, defaults filled in by `settings`."
  [:map [:max-words pos-int?] [:error-chars pos-int?] [:timeout-ms pos-int?]])

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def terminal-events #{"completed" "error" "aborted" "failed" "blocked"})

(def error-events #{"error" "aborted" "failed" "blocked"})

(def foldable-events #{"started" "progress"})

(def defaults
  "Addon config defaults, [:addons \"hive.knowledge\" :hivemind-digest]."
  {:enabled? false :max-words 60 :error-chars 160 :timeout-ms 20000
   :model nil :backend nil})

(defn settings
  "Stage options from the addon config map, defaults filled in. A value that
   is not a positive integer falls back to its default."
  [cfg]
  (let [cfg (if (map? cfg) cfg {})
        pos-int (fn [k] (let [v (get cfg k)]
                          (if (and (integer? v) (pos? v)) v (get defaults k))))]
    {:max-words (pos-int :max-words)
     :error-chars (pos-int :error-chars)
     :timeout-ms (pos-int :timeout-ms)}))

(m/=> settings [:=> [:cat :any] StageOpts])

(defn- event [row] (some-> (:e row) name))

(defn terminal? [row] (contains? terminal-events (event row)))

(m/=> terminal? [:=> [:cat :map] :boolean])

(defn error? [row] (contains? error-events (event row)))

(m/=> error? [:=> [:cat :map] :boolean])

(defn- foldable? [row]
  (and (contains? foldable-events (event row))
       (not (:deliberate? row))))

(defn words [s]
  (remove str/blank? (str/split (str s) #"\s+")))

(m/=> words [:=> [:cat :any] [:sequential :string]])

(defn clip-words
  "{:text :dropped} for `s` capped at `max-words`; an uncut `s` is returned verbatim.
   A negative `max-words` is treated as 0: everything is dropped, never throws."
  [max-words s]
  (let [limit (max 0 max-words)
        ws (vec (words s))
        n (count ws)]
    (if (<= n limit)
      {:text (str s) :dropped 0}
      {:text (str (str/join " " (subvec ws 0 limit)) " …")
       :dropped (- n limit)})))

(m/=> clip-words [:=> [:cat :int :any] [:map [:text :string] [:dropped int?]]])

(defn- cap-chars [n s]
  (if (> (count s) n)
    (str (subs s 0 (max 0 (dec n))) "…")
    s))

(def ^:private class-re
  #"\b(?:[a-z_$][\w$]*\.)*[\w$]*(?:ExceptionInfo|Exception|Error|Throwable)\b")

(def ^:private status-re
  #"(?i)\b(?:status|http)[\s:=\"]*(\d{3})\b")

(def ^:private noise-line-re
  #"(?:at |\.\.\. \d+ more|Caused by|\{).*")

(defn error-line
  "`Class status: first line` for an error message, capped at `max-chars`."
  [max-chars msg]
  (let [s (str msg)
        cls (some-> (re-find class-re s) (str/split #"\.") last)
        status (second (re-find status-re s))
        line (->> (str/split-lines s)
                  (map str/trim)
                  (remove str/blank?)
                  (remove #(re-matches noise-line-re %))
                  first)
        line (some-> line
                     (str/replace (re-pattern (str "^" class-re "[:\\s]*")) "")
                     str/trim)
        head (str/join " " (remove nil? [cls status]))]
    (cap-chars max-chars
               (cond
                 (and (seq head) (seq line)) (str head ": " line)
                 (seq head) head
                 :else (or line "")))))

(m/=> error-line [:=> [:cat :int :any] :string])

(defn- min-ts [rows]
  (when-let [ts (seq (filter number? (map :ts rows)))]
    (apply min ts)))

(defn coalesce
  "Fold each agent's non-deliberate started/progress row into that agent's
   NEXT terminal row: the first terminal of the same agent after it. A ling
   that finishes one task and starts another in one drain keeps both: task
   1's rows fold into task 1's terminal, and rows with no later terminal pass
   through unchanged. Every terminal row carries ::texts, its task's full
   messages oldest first, and ::terminal-ts, its own :ts; one that absorbed
   others gains :n and ::since, the earliest :ts of its group."
  [rows]
  (let [rows (vec rows)
        terms (reduce-kv (fn [acc i r]
                           (if (terminal? r) (update acc (:a r) (fnil conj []) i) acc))
                         {} rows)
        target (fn [i r]
                 (when (foldable? r)
                   (some #(when (< i %) %) (get terms (:a r)))))
        folded (reduce-kv (fn [acc i r]
                            (if-let [t (target i r)] (update acc t (fnil conj []) r) acc))
                          {} rows)]
    (into []
          (keep-indexed
           (fn [i r]
             (cond
               (target i r) nil
               (terminal? r)
               (let [fs (get folded i [])
                     since (min-ts (conj fs r))]
                 (cond-> (assoc r
                                ::texts (conj (mapv #(str (:m %)) fs) (str (:m r)))
                                ::terminal-ts (:ts r))
                   (seq fs) (assoc :n (reduce + (:n r 1) (map #(:n % 1) fs))
                                   ::hidden true)
                   (and (seq fs) since) (assoc ::since since)))
               :else r)))
          rows)))

(m/=> coalesce [:=> [:cat [:sequential Row]] [:sequential :map]])

(defn compact-row
  "Errors to one line; every message clipped at :max-words."
  [{:keys [max-words error-chars]} row]
  (let [m (str (:m row))
        line (if (error? row) (error-line error-chars m) m)
        {:keys [text dropped]} (clip-words max-words line)]
    (cond-> row
      (not= line m) (assoc :m line ::hidden true)
      (pos? dropped) (assoc :m text :clip dropped ::hidden true))))

(m/=> compact-row [:=> [:cat StageOpts Row] :map])

(defn coalesce-rows
  "Stage 1: coalesce then compact. Rows keep stage-private keys until `finalize`."
  [opts rows]
  (let [opts (merge (settings nil) opts)]
    (mapv #(compact-row opts %) (coalesce rows))))

(m/=> coalesce-rows [:=> [:cat [:maybe :map] [:sequential Row]] [:sequential :map]])

(defn texts [row] (::texts row))

(m/=> texts [:=> [:cat :map] [:maybe [:sequential :string]]])

(defn terminal-ts
  "The terminal row's own :ts, before any folding."
  [row]
  (::terminal-ts row))

(m/=> terminal-ts [:=> [:cat :map] :any])

(defn needs-model?
  "A non-error terminal row whose raw texts exceed `max-words`."
  [max-words row]
  (and (terminal? row)
       (not (error? row))
       (> (count (mapcat words (texts row))) max-words)))

(m/=> needs-model? [:=> [:cat :int :map] :boolean])

(defn with-digest
  "Replace a row's message with a model digest."
  [row digest]
  (-> row
      (assoc :m digest :dg true ::hidden true)
      (dissoc :clip)))

(m/=> with-digest [:=> [:cat :map :any] :map])

(defn since
  "Earliest raw :ts a row hides, or nil."
  [row]
  (or (::since row) (when (number? (:ts row)) (:ts row))))

(m/=> since [:=> [:cat :map] :any])

(defn finalize
  "Strip stage-private keys. A row that hides content gains :since; :ts is
   left for the host to strip."
  [row]
  (let [s (when (::hidden row) (since row))]
    (cond-> (dissoc row ::hidden ::texts ::since ::terminal-ts)
      s (assoc :since s))))

(m/=> finalize [:=> [:cat :map] :map])

(defn process
  "Stage 1 end to end: coalesce, compact, finalize."
  [opts rows]
  (mapv finalize (coalesce-rows opts rows)))

(m/=> process [:=> [:cat [:maybe :map] [:sequential Row]] [:sequential :map]])
