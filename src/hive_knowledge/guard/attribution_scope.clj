;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.attribution-scope
  "WHAT the attribution guard reads: commit, tag and merge messages and PR,
   issue or release bodies, and the drafts written to become one. Nothing else.

   The grammar (`hive-knowledge.guard.attribution`) says whether a text is AI
   attribution. Until 2026-10-17 its predicate handed it EVERY string in a tool
   input, so any shell command was judged whole: a heredoc writing a ling brief
   that said `the claude session that spawned you` was refused as if it were a
   commit, and the refusal could not say
   which commit it meant, because there was none.

   Here a shell command is lexed just far enough to find the invocations that
   carry a message, and only their message text is judged:

     git commit|tag|merge|commit-tree|notes   -m/--message, -F/--file, --trailer
     gh  pr|issue|release <verb>              --body, --body-file, --title, ...
     gh  api                                  -f/-F/--field/--raw-field
     tea pr|issue|release <verb>              --title, --description,
                                              --description-file, --body

   A message file is judged from the heredoc that writes it in the same
   command, else read through the `:read-file` port; `-F -` reads the
   invocation's own heredoc or here-string, or the stage piped into it. A flag
   value that reads a file by command substitution (`--description \"$(cat F)\"`,
   `$(< F)`, backticks) is judged as that file's content too, resolved the same
   way. The git tools (`mcp__hive__git`, magit) carry the message as a field,
   so their `message`, `body`, `title`, `description` and every
   `operations[].message` are judged.

   A DRAFT is a file whose name says it will become a commit message or a PR
   body (`draft-path?`: `kc-pr.md`, `PR_BODY`, `commit-msg.txt`,
   `COMMIT_EDITMSG`). Its content is judged where it is written, before any
   command uses it: a Write, Edit or MultiEdit of that path, and a shell
   redirect or `tee` into it. Any other file is not judged, so a README or a
   brief that names an agent stays free.

   Two predicates read those texts. `make-pred` (`:pred/ai-attribution`) asks
   the grammar; `make-pattern-pred` (`:pred/ai-attribution-pattern`) applies
   the rule's `:match/message-pattern` regex, else `axiom-pattern`, which is
   how the axiom's regex rule keeps its coverage without reading the whole
   input.

   `finding` and `pattern-finding` name what matched: the TARGET judged
   (`git commit -m`), the matched SPAN (`authored by claude`) and the line.
   `make-enricher` writes that into the event's `:guard/details` under each
   rule's id, which the engine appends to the refusal.

   Every file read goes through the injected port, so the lexing and the
   judging are pure and a test touches no disk. Not a shell parser: it is
   lexing, quote-aware, with heredocs, here-strings, pipes and redirections,
   and nothing more."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.attribution :as at]
            [taoensso.timbre :as log]
            [hive-knowledge.guard.shell-lex :as shell-lex]
            [malli.core :as m]))

(def Event
  "A GuardEvent, judged on data the harness stamped onto it."
  (m/schema [:map {:closed false}]))

(def Ports
  "{:read-file (fn [abs-path] -> string or nil)}, optionally
   {:draft-path? (fn [path] -> boolean)}."
  (m/schema [:map {:closed false}]))

(def Body
  "One judged message text."
  (m/schema [:map {:closed false} [:target :string] [:text [:maybe :string]]]))

(def Finding
  "The first attribution found in a message."
  (m/schema [:maybe [:map {:closed false} [:kind :keyword]]]))

(def rule-id
  "The rule whose refusal the enricher explains."
  :guard/no-ai-attribution-grammar)


;; ── which invocations carry a message ───────────────────────────────────────

(defn- basename [w]
  (subs w (inc (or (str/last-index-of w "/") -1))))

(defn- assignment?
  "True for a leading `NAME=value` environment assignment."
  [w]
  (let [e (str/index-of w "=")]
    (boolean
     (and e (pos? e)
          (let [nm (subs w 0 e)]
            (and (or (Character/isLetter (.charAt ^String nm 0)) (= \_ (.charAt ^String nm 0)))
                 (every? #(or (Character/isLetterOrDigit (char %)) (= \_ %)) nm)))))))

(def ^:private prefix-heads
  "Heads that run the rest of the words as the command."
  #{"sudo" "command" "exec" "nohup" "env" "time" "nice"})

(defn- strip-prefix
  "`words` without leading env assignments and command wrappers, so
   `GIT_EDITOR=true timeout 60 git commit` is judged by `git`."
  [words]
  (loop [ws (seq words)]
    (let [w (first ws)]
      (cond
        (nil? w)                     ws
        (assignment? w)              (recur (next ws))
        (prefix-heads (basename w))  (recur (next ws))
        (= "timeout" (basename w))   (recur (next (drop-while #(not (Character/isDigit (.charAt ^String % 0)))
                                                              (remove str/blank? (next ws)))))
        :else                        ws))))

(def ^:private git-flags
  {:short {\m :text \F :file}
   :long  {"message" :text "file" :file "trailer" :text}})

(def ^:private git-verbs #{"commit" "tag" "merge" "commit-tree" "notes"})

(def ^:private forge-flags
  {"gh"  {:short {\b :text \t :text \F :file \n :text}
          :long  {"body" :text "body-file" :file "title" :text "subject" :text
                  "notes" :text "notes-file" :file}}
   "tea" {:short {\t :text \d :text}
          :long  {"title" :text "description" :text "description-file" :file
                  "body" :text}}})

(def ^:private forge-objects #{"pr" "pulls" "pull" "issue" "issues" "release" "releases"})

(def ^:private forge-verbs #{"create" "edit" "comment" "review" "merge" "close" "new" "c" "e"})

(def ^:private gh-api-flags
  "`gh api` sends a PR, issue or comment body as a field: `-f body=...`,
   `-F body=...`, `--field`, `--raw-field`. Each value is judged whole, key
   included, since a field holds no other text worth separating."
  {:short {\f :text \F :text}
   :long  {"field" :text "raw-field" :text}})

(defn- git-invocation
  "The git message invocation in `args` (the words after `git`), or nil.
   Global options are skipped; `-C DIR` is kept, since it moves where a
   relative `-F` file is read."
  [args]
  (loop [as args dir nil]
    (let [a (first as)]
      (cond
        (nil? a) nil
        (= "-C" a) (recur (drop 2 as) (second as))
        (#{"-c" "--git-dir" "--work-tree" "--namespace" "--config-env"} a) (recur (drop 2 as) dir)
        (str/starts-with? a "-") (recur (rest as) dir)
        (git-verbs a) {:label (str "git " a) :flags git-flags :args (rest as) :dir dir}
        :else nil))))

(defn invocation
  "{:label :flags :args :dir} when `words` invoke a command whose flags carry a
   commit, tag or merge message or a PR, issue or release body; else nil."
  [words]
  (let [[h & args] (strip-prefix words)
        head       (some-> h basename)]
    (case head
      "git"         (git-invocation args)
      ("gh" "tea")  (let [[obj verb & more] args]
                      (cond
                        (and (= "gh" head) (= "api" obj))
                        {:label "gh api" :flags gh-api-flags :args (rest args)}

                        (and (forge-objects obj) (forge-verbs verb))
                        {:label (str head " " obj " " verb) :flags (forge-flags head) :args more}))
      nil)))

(m/=> invocation [:=> [:cat [:sequential :any]] [:maybe [:map {:closed false}]]])

(defn flag-values
  "[[flag kind value] ...] for the flags of `args` that `spec` names, in every
   spelling: `-m V`, `-mV`, `-am V`, `--message V`, `--message=V`. Stops at
   `--`, after which every word is a pathspec."
  [args {:keys [short long]}]
  (loop [as (seq args) out []]
    (if-let [[a & more] as]
      (cond
        (= "--" a) out

        (str/starts-with? a "--")
        (let [body (subs a 2)
              eq   (str/index-of body "=")
              nm   (if eq (subs body 0 eq) body)
              kind (long nm)]
          (cond
            (nil? kind) (recur more out)
            eq          (recur more (conj out [(str "--" nm) kind (subs body (inc eq))]))
            more        (recur (next more) (conj out [(str "--" nm) kind (first more)]))
            :else       out))

        (and (str/starts-with? a "-") (< 1 (count a)))
        (let [cs  (subs a 1)
              idx (first (keep-indexed (fn [i c] (when (short c) i)) cs))]
          (if (nil? idx)
            (recur more out)
            (let [c    (.charAt ^String cs idx)
                  flag (str "-" c)
                  tail (subs cs (inc idx))]
              (cond
                (seq tail) (recur more (conj out [flag (short c) tail]))
                more       (recur (next more) (conj out [flag (short c) (first more)]))
                :else      out))))

        :else (recur more out))
      out)))

(m/=> flag-values [:=> [:cat [:sequential :any] :map] [:vector [:tuple :string :keyword :any]]])

;; ── the texts judged ────────────────────────────────────────────────────────

(defn- event-cwd
  "The directory the event's command runs in, or nil."
  [event]
  (let [in (:tool/input event)
        v  (fn [k] (when (map? in) (or (get in k) (get in (name k)))))]
    (some #(when (and (string? %) (not (str/blank? %))) %)
          [(v :working_directory) (v :_caller_cwd) (:cwd event)])))

(defn- resolve-path [cwd p]
  (cond
    (str/starts-with? p "/")  p
    (str/starts-with? p "~/") (str (System/getProperty "user.home") (subs p 1))
    cwd                       (.getPath (io/file cwd p))
    :else                     p))

(defn- stdin-text
  "What command `i` of `cmds` reads on stdin: its own heredocs or
   here-strings, else the command piped into it."
  [cmds i]
  (let [c       (nth cmds i)
        text-of (fn [c] (if (seq (:heredocs c))
                          (str/join "\n" (:heredocs c))
                          (str/join " " (:words c))))]
    (cond
      (seq (:heredocs c))                    (text-of c)
      (and (= :pipe (:sep c)) (pos? i))      (text-of (nth cmds (dec i)))
      :else                                  nil)))

;; ── drafts: files written to become a commit message or a PR body ──────────

(def ^:private draft-tokens
  "Name tokens that mark a file as a commit or PR draft: `kc-pr.md`,
   `PR_BODY`, `pull-request.md`, `commit-msg.txt`, `msg.txt`,
   `COMMIT_EDITMSG`. A plain `brief.md` or `README.md` carries none."
  #{"pr" "prs" "mr" "pull" "pulls" "pullrequest" "commit" "commitmsg" "editmsg" "msg"})

(def ^:private draft-stems
  "Message files git itself writes that carry no draft token."
  #{"merge_msg" "squash_msg"})

(def ^:private draft-exts
  "Extensions a draft is written with. A source file named `commit.clj` is
   code, not a message."
  #{"" "md" "markdown" "txt" "text" "msg"})

(defn draft-path?
  "True when `path` names a file written to become a commit message or a PR,
   issue or release body: a text file whose name carries a draft token."
  [path]
  (let [base   (str/lower-case (basename (str path)))
        dot    (str/last-index-of base ".")
        [stem ext] (if (and dot (pos? dot))
                     [(subs base 0 dot) (subs base (inc dot))]
                     [base ""])]
    (boolean
     (and (draft-exts ext)
          (or (draft-stems stem)
              (some draft-tokens (re-seq #"[a-z0-9]+" stem)))))))

(m/=> draft-path? [:=> [:cat :any] :boolean])

(defn- draft-pred
  "The draft test of `ports`, else `draft-path?`."
  [ports]
  (or (:draft-path? ports) draft-path?))

(def ^:private substitution-re
  "A command substitution without nested parentheses, `$( ... )` or backticks."
  #"\$\(([^()]*)\)|`([^`]*)`")

(defn substituted-files
  "The files a flag value reads by command substitution: `$(cat F ...)`,
   `$(< F)` and `` `cat F` ``, as written (quotes removed, not resolved)."
  [v]
  (vec
   (for [[_ a b] (re-seq substitution-re (str v))
         :let  [inner (str/trim (or a b ""))
                inner (if (str/starts-with? inner "<") (str "cat " (subs inner 1)) inner)
                [h & args] (strip-prefix (:words (first (shell-lex/lex inner))))]
         :when (= "cat" (some-> h basename))
         p     args
         :when (not (str/starts-with? p "-"))]
     p)))

(m/=> substituted-files [:=> [:cat :any] [:vector :string]])

(defn- draft-writes
  "Bodies for the commit or PR drafts `cmds` write: a redirect or `tee` into a
   draft path, judged from the heredoc, the piped stage, the files `cat`
   copies, or the words of the writing command."
  [{:keys [read-file] :as ports} cmds cwd]
  (let [draft? (draft-pred ports)]
    (for [[i c] (map-indexed vector cmds)
          :let  [ws      (strip-prefix (:words c))
                 head    (some-> (first ws) basename)
                 args    (remove #(str/starts-with? % "-") (rest ws))
                 targets (filter draft? (concat (:outs c) (when (= "tee" head) args)))]
          :when (seq targets)
          :let  [text (cond
                        (seq (:heredocs c)) (str/join "\n" (:heredocs c))
                        (= "tee" head)      (stdin-text cmds i)
                        (= "cat" head)      (some->> (seq (keep #(read-file (resolve-path cwd %)) args))
                                                     (str/join "\n"))
                        :else               (str/join " " ws))]
          :when (string? text)
          p     targets]
      {:target (str "draft " (resolve-path cwd p) " (written by " head ")") :text text})))

(defn- shell-bodies
  [{:keys [read-file] :as ports} event command]
  (let [cmds    (shell-lex/lex command)
        cwd     (event-cwd event)
        written (into {} (for [c cmds :when (seq (:heredocs c))
                               o (:outs c)
                               k [o (resolve-path cwd o)]]
                           [k (last (:heredocs c))]))
        content (fn [cwd p]
                  (let [abs (resolve-path cwd p)]
                    [abs (or (written p) (written abs) (read-file abs))]))]
    (vec
     (concat
      (for [[i c] (map-indexed vector cmds)
            :let  [inv (invocation (:words c))]
            :when inv
            :let  [cwd (if (:dir inv) (resolve-path cwd (:dir inv)) cwd)]
            [flag kind v] (flag-values (:args inv) (:flags inv))
            :let  [label (str (:label inv) " " flag)]
            body  (cond
                    (= :text kind) (cons {:target label :text v}
                                         (for [p (substituted-files v)
                                               :let [[abs text] (content cwd p)]]
                                           {:target (str label " $(cat " abs ")") :text text}))
                    (= "-" v)      [{:target (str label " - (stdin)") :text (stdin-text cmds i)}]
                    :else          (let [[abs text] (content cwd v)]
                                     [{:target (str label " " abs) :text text}]))
            :when (string? (:text body))]
        body)
      (draft-writes ports cmds cwd)))))

(def ^:private message-keys [:message :body :title :description])

(defn- field [m k]
  (when (map? m)
    (let [v (or (get m k) (get m (name k)))]
      (when (string? v) v))))

(defn- tool-bodies
  "The message fields of a git tool's input."
  [event]
  (let [tool (:tool/name event)
        in   (:tool/input event)
        ops  (let [o (when (map? in) (or (get in :operations) (get in "operations")))]
               (when (sequential? o) o))]
    (vec (concat
          (for [k message-keys :let [v (field in k)] :when v]
            {:target (str tool " " (name k)) :text v})
          (for [[i op] (map-indexed vector ops) :let [v (field op :message)] :when v]
            {:target (str tool " operations[" i "].message") :text v})))))

(defn- tool-key
  "Tool name without its `mcp__<server>__` prefix, lower case."
  [n]
  (when-let [s (some-> n name str/trim not-empty)]
    (str/lower-case (if-let [i (str/last-index-of s "__")] (subs s (+ i 2)) s))))

(def ^:private draft-path-keys [:file_path :path :filePath :notebook_path])

(def ^:private draft-content-keys [:content :new_string :new_source])

(defn- draft-tool-bodies
  "The text a file tool (Write, Edit, MultiEdit, an fs write) puts into a
   commit or PR draft: `content`, `new_string`, each `edits[].new_string`.
   Empty when the path it writes is not a draft."
  [ports event]
  (let [tool  (:tool/name event)
        in    (:tool/input event)
        p     (some #(field in %) draft-path-keys)
        edits (let [e (when (map? in) (or (get in :edits) (get in "edits")))]
                (when (sequential? e) e))]
    (if (and p ((draft-pred ports) p))
      (vec (concat
            (for [k draft-content-keys :let [v (field in k)] :when v]
              {:target (str tool " draft " p) :text v})
            (for [[i e] (map-indexed vector edits) :let [v (field e :new_string)] :when v]
              {:target (str tool " draft " p " edits[" i "]") :text v})))
      [])))

(defn bodies
  "Every message or body text `event` would put into a commit, tag, PR, issue
   or release, as [{:target :text}], drafts of one included. `ports` is
   {:read-file (fn [abs-path] -> string or nil)}, optionally with
   `:draft-path?` (fn [path] -> boolean) in place of `draft-path?`. Empty for
   anything else, which is the point."
  [ports event]
  (let [k (tool-key (:tool/name event))]
    (if (and k (str/includes? k "git"))
      (tool-bodies event)
      (into (draft-tool-bodies ports event)
            (when-let [c (gm/command-of event)]
              (shell-bodies ports event c))))))

(m/=> bodies [:=> [:cat Ports Event] [:vector Body]])

(defn finding
  "The first attribution in a message `event` carries, as
   {:kind :span :line :target}, or nil."
  [ports event]
  (some (fn [{:keys [target text]}]
          (when-let [a (at/attribution text)]
            (assoc a :target target)))
        (bodies ports event)))

(m/=> finding [:=> [:cat Ports Event] Finding])

(def ^:private max-line 240)

(defn detail
  "The sentence a refusal appends: what was judged and what matched in it."
  [{:keys [kind span line target]}]
  (str "Judged: " target ". Matched `" span "` (" (name kind) ") on the line: "
       (if (< max-line (count line)) (str (subs line 0 max-line) "...") line)))

(m/=> detail [:=> [:cat [:map {:closed false}]] :string])

(defn make-pred
  "`:pred/ai-attribution` over `ports`: true when a commit, tag, PR, issue or
   release message the event carries holds an attribution."
  [ports]
  (fn [event _match-spec]
    (boolean (finding ports event))))

(m/=> make-pred [:=> [:cat Ports] ifn?])

;; ── the axiom's regex, over the same texts ─────────────────────────────────
;; `:guard/no-ai-attribution` was a `:match/input-pattern`, which the engine
;; runs over the WHOLE serialized tool input, so it refused a brief or a README
;; a heredoc wrote. `:pred/ai-attribution-pattern` runs the same regex over
;; `bodies` instead: only commit, tag and PR or issue message text. The regex
;; is the rule's own `:match/message-pattern`, so editing the axiom is still
;; what changes what fires; `axiom-pattern` stands in when the rule names none
;; or names one that does not compile, so the rule never fails open.

(def pattern-rule-id
  "The regex rule whose refusal the enricher explains."
  :guard/no-ai-attribution)

(def axiom-pattern
  "The regex `:guard/no-ai-attribution` carried as `:match/input-pattern` in
   an earlier design decision on 2026-10-17, byte for byte."
  (str "(?i)Co-?Authored-?By:\\s*\\W?(Claude|AI|Assistant|Anthropic|OpenAI|ChatGPT|GPT|Codex|Copilot|Gemini)"
       "|(Generated|Created|Written|Made|Built|Assisted|Powered) (with|by|using|via)\\W{0,3}"
       "(Claude|ChatGPT|Copilot|Codex|Gemini|an? AI\\b)"
       "|claude\\.ai/(code|chat|share)|claude\\.com/claude-code|Claude-Session:"
       "|noreply@anthropic\\.com|\\x{1F916}"))

(def ^:private compile-pattern
  "Pattern for the string `p`, or nil when it does not compile. Memoized: a
   rule's pattern is one string, judged on every call."
  (memoize
   (fn [p]
     (try
       (re-pattern p)
       (catch Exception e
         (log/warn e "attribution guard: message pattern does not compile; the axiom's regex judges instead"
                   {:pattern p})
         nil)))))

(defn pattern-of
  "The compiled pattern a match spec names in `:match/message-pattern`, else
   the compiled `axiom-pattern`."
  [spec]
  (let [p (:match/message-pattern spec)]
    (or (when (string? p) (compile-pattern p))
        (compile-pattern axiom-pattern))))

(m/=> pattern-of [:=> [:cat [:map {:closed false}]] [:fn (fn [x] (instance? java.util.regex.Pattern x))]])

(defn- line-at
  "The line of `text` holding index `i`, which is not itself a newline."
  [^String text i]
  (let [b (if (pos? i) (inc (or (str/last-index-of text "\n" (dec i)) -1)) 0)
        e (or (str/index-of text "\n" i) (count text))]
    (subs text b e)))

(defn pattern-finding
  "The first match of `pattern` (a string or a Pattern) in a message `event`
   carries, as {:kind :pattern :span :line :target}, or nil."
  [ports pattern event]
  (when-let [^java.util.regex.Pattern re (if (instance? java.util.regex.Pattern pattern)
                                           pattern
                                           (compile-pattern pattern))]
    (some (fn [{:keys [target ^String text]}]
            (let [m (.matcher re text)]
              (when (.find m)
                {:kind   :pattern
                 :span   (.group m)
                 :line   (str/trim (line-at text (.start m)))
                 :target target})))
          (bodies ports event))))

(m/=> pattern-finding [:=> [:cat Ports :any Event] Finding])

(defn make-pattern-pred
  "`:pred/ai-attribution-pattern` over `ports`: true when a commit, tag, PR,
   issue or release message the event carries matches the rule's
   `:match/message-pattern` (else `axiom-pattern`)."
  [ports]
  (fn [event match-spec]
    (boolean (pattern-finding ports (pattern-of match-spec) event))))

(m/=> make-pattern-pred [:=> [:cat Ports] ifn?])

(defn make-enricher
  "An enricher, (fn [event] -> event), that writes `detail` into
   `[:guard/details rule-id]` when the event carries an attribution the grammar
   sees, and into `[:guard/details pattern-rule-id]` when it carries one the
   axiom's regex matches, so either refusal quotes the span and names the
   commit or body it judged."
  [ports]
  (fn [event]
    (let [g (finding ports event)
          p (pattern-finding ports axiom-pattern event)]
      (cond-> event
        g (assoc-in [:guard/details rule-id] (detail g))
        p (assoc-in [:guard/details pattern-rule-id] (detail p))))))

(m/=> make-enricher [:=> [:cat Ports] ifn?])

;; ── the default port ────────────────────────────────────────────────────────

(def ^:private max-file-bytes (* 1024 1024))

(defn- read-file-if-present
  "The content of the regular file at `path`, or nil when there is none."
  [path]
  (let [f (io/file path)]
    (when (and (.isFile f) (.canRead f) (< (.length f) max-file-bytes))
      (try
        (slurp f)
        (catch java.io.IOException e
          (log/warn e "attribution guard: message file unreadable, not judged" {:path path})
          nil)))))

(def default-ports
  "Ports over the real filesystem."
  {:read-file read-file-if-present})
