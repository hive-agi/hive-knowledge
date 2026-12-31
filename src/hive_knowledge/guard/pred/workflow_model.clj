;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.workflow-model
  "`:pred/workflow-agent-model-not-allowed`: a Claude Code `Workflow` call whose
   script runs an `agent()` without an explicit model from the allowed set.

   An `agent(prompt, opts)` call with no `model` option runs on the SESSION's
   model, so a script written in a top-tier session runs every agent on the top
   tier while naming no model at all. A textual rule cannot see that absence;
   this predicate reads each call. A call is a violation when its opts name no
   model, name one outside the allowed set, or name it in a way the script does
   not resolve to a string literal (opts passed as a variable, a spread with no
   `model` key, a computed value).

   The allowed set is rule data: `:match/allowed-models` in the rule's match
   spec, defaulting to `default-allowed-models`. A model is allowed when it
   equals an entry or is a full id `claude-<entry>...`.

   The script is the file at `scriptPath` (which takes precedence, as in Claude
   Code), read through the `*read-script*` port, else the input's `script`. A
   call by `name` alone resolves inside Claude Code (built-in or
   .claude/workflows/) to a script the guard is not shown: it is not judged.

   No regex: the JavaScript is read by a small lexer that blanks string,
   template and comment bodies (same length, so indexes line up with the
   original text) and then walks brackets."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-guard.core.match :as match]
            [malli.core :as m]))

(def default-allowed-models
  "Model aliases a Workflow agent may run on when the rule names none. opus
   stays allowed until Alice's an earlier bug report says otherwise."
  ["sonnet" "haiku" "opus"])

(def ^:private max-script-bytes (* 512 1024))

(defn- read-script-file
  [path]
  (let [f (io/file path)]
    (when (and (.isFile f) (.canRead f) (<= (.length f) max-script-bytes))
      (slurp f))))

(def ^:dynamic *read-script*
  "Port: (path) -> script text or nil, read per call."
  read-script-file)

;; ---------------------------------------------------------------------------
;; Lexer

(defn- ch [^String s i] (when (< -1 i (count s)) (.charAt s (int i))))

(defn- skip-quoted
  "Index just past the string literal whose quote `q` opens at `i`."
  [^String s i q]
  (loop [j (inc i)]
    (let [c (ch s j)]
      (cond (nil? c) (count s)
            (= c \\) (recur (+ j 2))
            (= c q)  (inc j)
            :else    (recur (inc j))))))

(declare skip-template)

(defn- skip-interpolation
  "Index just past the `}` closing a `${` whose body starts at `i`."
  [^String s i]
  (loop [j i depth 0]
    (let [c (ch s j)]
      (cond (nil? c)                     (count s)
            (#{\' \"} c)                 (recur (skip-quoted s j c) depth)
            (= c \`)                     (recur (skip-template s j) depth)
            (= c \{)                     (recur (inc j) (inc depth))
            (and (= c \}) (zero? depth)) (inc j)
            (= c \})                     (recur (inc j) (dec depth))
            :else                        (recur (inc j) depth)))))

(defn- skip-template
  "Index just past the template literal whose backtick opens at `i`."
  [^String s i]
  (loop [j (inc i)]
    (let [c (ch s j)]
      (cond (nil? c)                             (count s)
            (= c \\)                             (recur (+ j 2))
            (= c \`)                             (inc j)
            (and (= c \$) (= (ch s (inc j)) \{)) (recur (skip-interpolation s (+ j 2)))
            :else                                (recur (inc j))))))

(defn- line-end [^String s i]
  (let [k (.indexOf s "\n" (int i))] (if (neg? k) (count s) k)))

(defn- block-end [^String s i]
  (let [k (.indexOf s "*/" (int (+ i 2)))] (if (neg? k) (count s) (+ k 2))))

(defn mask-js
  "`s` with the bodies of its string, template and comment literals replaced by
   spaces. Quote characters stay, so a literal can be found in the mask and read
   back from `s` at the same indexes."
  [s]
  (let [s      (str s)
        sb     (StringBuilder. s)
        blank! (fn [from to] (doseq [k (range from to)] (.setCharAt sb (int k) \space)))]
    (loop [i 0]
      (let [c (ch s i)]
        (cond
          (nil? c) (str sb)
          (#{\' \" \`} c)
          (let [end (if (= c \`) (skip-template s i) (skip-quoted s i c))]
            (blank! (inc i) (max (inc i) (dec end)))
            (recur end))
          (and (= c \/) (= (ch s (inc i)) \/))
          (let [end (line-end s i)] (blank! i end) (recur end))
          (and (= c \/) (= (ch s (inc i)) \*))
          (let [end (block-end s i)] (blank! i end) (recur end))
          :else (recur (inc i)))))))

(m/=> mask-js [:=> [:cat :any] :string])

;; ---------------------------------------------------------------------------
;; agent() calls

(defn- ident-char? [c] (boolean (and c (Character/isJavaIdentifierPart (char c)))))

(defn- skip-ws [^String s i]
  (loop [j i] (if (and (ch s j) (Character/isWhitespace (char (ch s j)))) (recur (inc j)) j)))

(defn- word-at?
  "True when the identifier `w` stands alone at `i` in `masked`."
  [^String masked i w]
  (and (.startsWith masked (str w) (int i))
       (not (ident-char? (ch masked (dec i))))
       (not= \. (ch masked (dec i)))
       (not (ident-char? (ch masked (+ i (count w)))))))

(defn- occurrences [^String masked w]
  (if (str/blank? w)
    []
    (loop [from 0 acc []]
      (let [k (.indexOf masked (str w) (int from))]
        (if (neg? k) acc (recur (inc k) (if (word-at? masked k w) (conj acc k) acc)))))))

(defn- top-level-args
  "[[start end] ...] of the arguments of the call whose `(` is at `p`, read
   over `masked`, or nil when the parens never close."
  [^String masked p]
  (loop [j (inc p) depth 0 start (inc p) acc []]
    (let [c (ch masked j)]
      (cond (nil? c) nil
            (#{\( \[ \{} c) (recur (inc j) (inc depth) start acc)
            (and (= c \)) (zero? depth))
            (let [acc (conj acc [start j])]
              (if (and (= 1 (count acc)) (str/blank? (subs masked start j))) [] acc))
            (#{\) \] \}} c) (recur (inc j) (dec depth) start acc)
            (and (= c \,) (zero? depth)) (recur (inc j) depth (inc j) (conj acc [start j]))
            :else (recur (inc j) depth start acc)))))

(defn- literal-value
  "The string a JS literal spells, when `text` is a complete string literal
   with no interpolation; else nil."
  [text]
  (let [t (str/trim (str text)) q (first t)]
    (when (and (#{\' \" \`} q) (> (count t) 1) (= q (last t))
               (not (and (= q \`) (str/includes? t "${"))))
      (subs t 1 (dec (count t))))))

(defn- binding-value
  "The string literal `id` is first assigned in `script`, or nil."
  [^String script ^String masked id]
  (some (fn [k]
          (let [e (skip-ws masked (+ k (count id)))]
            (when (and (= \= (ch masked e)) (not (#{\= \>} (ch masked (inc e)))))
              (let [v (skip-ws masked (inc e))
                    q (ch masked v)]
                (when (#{\' \" \`} q)
                  (let [close (.indexOf masked (str q) (int (inc v)))]
                    (when-not (neg? close)
                      (literal-value (subs script v (inc close))))))))))
        (occurrences masked id)))

(defn- object-entries
  "Entries of the object literal spanning [a b) in `masked`, as
   {:key :value} or {:spread? true}. Keys and values read back from `script`."
  [^String script ^String masked a b]
  (let [inner (str "(" (subs masked (inc a) (dec b)) ")")]
    (for [[s e] (top-level-args inner 0)
          :let [s (+ s a) e (+ e a) ; "(" stands where "{" stood
                k (skip-ws masked s)]
          :when (< k e)]
      (if (.startsWith masked "..." (int k))
        {:spread? true}
        (let [quoted? (#{\' \"} (ch masked k))
              kend    (if quoted?
                        (inc (.indexOf masked (str (ch masked k)) (int (inc k))))
                        (loop [j k] (if (ident-char? (ch masked j)) (recur (inc j)) j)))
              key     (if quoted? (subs script (inc k) (dec kend)) (subs script k kend))
              colon   (skip-ws masked kend)]
          (if (and (< colon e) (= \: (ch masked colon)))
            {:key key :value (subs script (inc colon) e)}
            {:key key :value key}))))))

(defn- opts-model
  "{:model string} or {:problem kw} for the opts argument spanning [a b)."
  [^String script ^String masked [a b]]
  (let [a (skip-ws masked a)
        b (loop [j b]
            (if (and (> j a) (Character/isWhitespace (char (ch masked (dec j))))) (recur (dec j)) j))]
    (if-not (and (< a b) (= \{ (ch masked a)) (= \} (ch masked (dec b))))
      {:problem :unresolved}
      (let [entries (object-entries script masked a b)
            entry   (last (filter #(= "model" (:key %)) entries))]
        (cond
          entry
          (let [v (str/trim (:value entry))]
            (if-let [lit (or (literal-value v)
                             (when (and (seq v) (every? ident-char? v))
                               (binding-value script masked v)))]
              {:model lit}
              {:problem :unresolved}))
          (some :spread? entries) {:problem :unresolved}
          :else                   {:problem :missing})))))

(defn agent-calls
  "One map per `agent(...)` call in `script`: {:index i :model m} for a call
   naming a literal model, {:index i :problem :missing|:unresolved} otherwise."
  [script]
  (let [script (str script)
        masked (mask-js script)]
    (vec
     (for [k     (occurrences masked "agent")
           :let  [p (skip-ws masked (+ k 5))]
           :when (= \( (ch masked p))
           :let  [args (top-level-args masked p)]
           :when args]
       (assoc (if (< (count args) 2)
                {:problem :missing}
                (opts-model script masked (second args)))
              :index k)))))

(m/=> agent-calls [:=> [:cat :any] [:vector :map]])

(defn allowed-model?
  "True when `model` is an entry of `allowed` or a full id `claude-<entry>...`."
  [allowed model]
  (let [mdl (str/lower-case (str/trim (str model)))]
    (boolean (some (fn [a]
                     (let [a (str/lower-case (str a))]
                       (and (seq a)
                            (or (= mdl a) (str/starts-with? mdl (str "claude-" a))))))
                   allowed))))

(m/=> allowed-model? [:=> [:cat [:sequential :any] :any] :boolean])

(defn violations
  "The agent() calls of `script` that do not run on an allowed model, each
   carrying :problem :missing, :unresolved or :not-allowed."
  [allowed script]
  (vec (for [c     (agent-calls script)
             :let  [c (if (and (:model c) (not (allowed-model? allowed (:model c))))
                        (assoc c :problem :not-allowed)
                        c)]
             :when (:problem c)]
         c)))

(m/=> violations [:=> [:cat [:sequential :any] :any] [:vector :map]])

;; ---------------------------------------------------------------------------
;; Predicate

(defn- field [m k] (when (map? m) (or (get m k) (get m (name k)))))

(defn workflow-script
  "The script a Workflow tool input runs: the file at `scriptPath` when the
   port reads it, else `script`; nil for a call by `name` alone."
  [input]
  (or (some-> (field input :scriptPath) str not-empty *read-script*)
      (let [s (field input :script)] (when (string? s) s))))

(m/=> workflow-script [:=> [:cat :any] [:maybe :string]])

(defn pred-workflow-agent-model-not-allowed
  "`:match/pred` implementation over the event's tool input."
  [event match-spec]
  (let [allowed (or (not-empty (:match/allowed-models match-spec)) default-allowed-models)]
    (boolean (some->> (workflow-script (:tool/input event))
                      (violations allowed)
                      seq))))

(m/=> pred-workflow-agent-model-not-allowed [:=> [:cat :map :any] :boolean])

(defn register-preds!
  "Install `:pred/workflow-agent-model-not-allowed` in the guard's predicate
   registry."
  []
  (match/register-pred! :pred/workflow-agent-model-not-allowed
                        #'pred-workflow-agent-model-not-allowed))

(m/=> register-preds! [:=> [:cat] :any])
