(ns hive-knowledge.guard.attribution
  "What counts as AI attribution in text headed for a commit or a PR, stated
   once as a core.logic relation.

   The regex this replaces named literal spellings and missed the next one the
   moment it appeared: `🤖 Generated with [Claude Code](https://claude.com/claude-code)`
   passed because the pattern knew `claude.ai/code` and not `claude.com`, and
   knew no robot glyph at all. A spelling list grows by incident. This grammar
   names the PARTS an attribution is made of instead: a marker phrase (\"co
   authored by\", \"generated with\"), an agent (a vendor, product or model), a
   session link, the robot glyph. A line is attribution when those parts occur
   in that order.

   The same facts run both ways. Forwards, `attribution` judges a text.
   Backwards, `canonical-lines` enumerates every attribution the facts spell,
   which is what the property tests draw from, and a test holds the judge to
   accepting all of them.

   Everything the judge depends on is one value, `default-config`: the fact
   database, the gap, the kinds, the normaliser. `judge` takes it as an
   argument, so a mutation test builds a weaker config and asks the suite to
   notice, with no redefinition of anything.

   Text is normalised before it is read (NFKC, zero-width characters dropped,
   case folded), so full-width letters, a zero-width space or a lower-cased
   trailer are the same line to it. Pure and total: `attribution` returns a
   finding map or nil, and never throws on a string."
  (:require [clojure.core.logic :as l]
            [clojure.core.logic.pldb :as pldb]
            [clojure.string :as str]
            [malli.core :as m])
  (:import [java.text Normalizer Normalizer$Form]))

;; ── the vocabulary ────────────────────────────────────────────────────────

(def agents
  "Tokens that name an AI agent, vendor or product. `ai` and `llm` are here
   because `Co-Authored-By: AI` is the generic trailer. Model names that are
   also ordinary words (opus, haiku, cursor, bard) are left out on purpose: a
   real trailer names the vendor too (`Claude Opus`), and `built with cursor
   keys` must stay a sentence about a keyboard."
  #{"claude" "anthropic" "chatgpt" "openai" "gpt" "gpt4" "gpt5" "codex" "copilot"
    "gemini" "aider" "devin" "windsurf" "ai" "llm"})

(def markers
  "Token sequences that introduce an author or a tool.

   `co authored by` is NOT here, and that is deliberate: `authored by` already
   matches inside it. The mutation suite found this: removing it changed no
   verdict, so it was a second spelling of a rule, not a rule. `authoredby`
   and `coauthoredby` are here because a trailer written without its hyphens
   (`CoAuthoredBy:`) is one token to the reader.

   The verb x preposition block is the whole cross product the axiom's regex
   names (generated, created, written, made, built, assisted, powered x with,
   by, using, via). Until 2026-10-17 it held only some of it, so `Built using
   Gemini` passed the grammar while the regex refused it."
  (into [["coauthored" "by"] ["co" "author"] ["authoredby"] ["coauthoredby"]
         ["authored" "by"] ["ai" "assisted"] ["ai" "generated"]]
        (for [verb ["generated" "created" "written" "made" "built" "assisted" "powered"]
              prep ["with" "by" "using" "via"]]
          [verb prep])))

(def links
  "Token sequences of a link into an agent's own session or product page."
  [["claude" "ai" "code"] ["claude" "com" "claude" "code"]
   ["claude" "ai" "chat"] ["claude" "ai" "share"]
   ["chatgpt" "com" "share"] ["chatgpt" "com" "c"] ["chat" "openai" "com"]
   ["claudesession"]])

(def trailers
  "Token sequences that are an attribution on their own, with no agent after
   them: a co-author trailer naming a generic `Assistant`, in each spelling the
   trailer is written in, and the vendor's commit address. `assistant` is not
   an agent, because `reviewed by the assistant editor` is a sentence; it is
   attribution only directly after a co-author marker."
  [["authored" "by" "assistant"] ["coauthored" "by" "assistant"]
   ["authoredby" "assistant"] ["coauthoredby" "assistant"]
   ["noreply" "anthropic" "com"]])

(def robot "🤖")

;; ── the facts, indexed ────────────────────────────────────────────────────
;; A pldb database INDEXED on a phrase's first token, so a position in a line
;; only ever tries the markers that start with the token actually there.
;; Unindexed (membero over the vectors) every split tried every marker: 7 ms a
;; line, 2.9 s over 400 lines that each mention an agent; indexed, 148 ms.

(pldb/db-rel marker-rel ^:index head phrase)
(pldb/db-rel link-rel   ^:index head phrase)
(pldb/db-rel agent-rel  ^:index token)

(pldb/db-rel trailer-rel ^:index head phrase)

(defn facts-db
  "The fact database for a vocabulary."
  [{:keys [markers links trailers agents]}]
  (apply pldb/db
         (concat (for [m markers]  [marker-rel (first m) m])
                 (for [k links]    [link-rel (first k) k])
                 (for [t trailers] [trailer-rel (first t) t])
                 (for [a agents]   [agent-rel a]))))

(def ^:private zero-width #"[­​-‏⁠﻿]")

(defn normalize
  "NFKC, zero-width characters removed, lower case."
  [s]
  (-> (Normalizer/normalize (str s) Normalizer$Form/NFKC)
      (str/replace zero-width "")
      str/lower-case))

(m/=> normalize [:=> [:cat :any] :string])

(defn make-config
  "A judge configuration from a vocabulary and its knobs. Every field is data
   except `:normalize`, and each is one thing a mutation test can weaken."
  [{:keys [markers links trailers agents max-gap kinds normalize]}]
  (let [vocab {:markers markers :links links :trailers trailers :agents agents}]
    {:vocab     vocab
     :db        (facts-db vocab)
     :max-gap   max-gap
     :kinds     kinds
     :normalize normalize
     ;; A line with none of these tokens cannot satisfy the relation: every
     ;; clause ends in an agent, begins a link or a trailer, or is the glyph.
     :anchors   (-> (set agents)
                    (into (map first links))
                    (into (map first trailers))
                    (conj robot))}))

(def default-config
  (make-config {:markers   markers
                :links     links
                :trailers  trailers
                :agents    agents
                :max-gap   4
                :kinds     #{:marker+agent :session-link :trailer :robot}
                :normalize normalize}))

;; ── relations ─────────────────────────────────────────────────────────────

(defn agento [t] (agent-rel t))
(defn markero [m] (l/fresh [h] (marker-rel h m)))
(defn linko [k] (l/fresh [h] (link-rel h k)))

(defn gapo
  "`g` is a list of at most `n` tokens."
  [g n]
  (l/conde
   [(l/== g ())]
   [(if (pos? n)
      (l/fresh [h t] (l/conso h t g) (gapo t (dec n)))
      l/fail)]))

(defn marker-ato
  "Marker `m` begins the token list `post`, leaving `after`. The head is read
   off `post`, so the index is hit with a ground key."
  [m post after]
  (l/fresh [h rest]
    (l/conso h rest post)
    (marker-rel h m)
    (l/appendo m after post)))

(defn link-ato
  "Link `k` begins the token list `post`."
  [k post]
  (l/fresh [h rest after]
    (l/conso h rest post)
    (link-rel h k)
    (l/appendo k after post)))

(defn trailer-ato
  "Trailer `t` begins the token list `post`."
  [t post]
  (l/fresh [h rest after]
    (l/conso h rest post)
    (trailer-rel h t)
    (l/appendo t after post)))

(defn trailero [t] (l/fresh [h] (trailer-rel h t)))

(defn attributiono
  "`ws` (a ground token list) carries an attribution of `kind`, under `cfg`,
   and `span` is the token list that makes it one: the marker, the gap and the
   agent; the link; the trailer; or the glyph. Run inside
   `(pldb/with-db (:db cfg) ...)`.

   Goal order is the text first: each conjunct splits the list it is handed and
   only then asks a fact relation about the piece, through the head-token index.
   Written the other way round (enumerate markers, gaps and agents, then look for
   them) the relation denotes the same set but explores every combination before
   failing: 8.3 s over fourteen lines, measured, against a 5 s hook budget. The
   span is assembled last, from pieces already ground, so it costs no search."
  [{:keys [max-gap kinds]} ws kind span]
  (l/conde
   [(if (kinds :marker+agent)
      (l/fresh [pre post m after g a tail mg at]
        (l/appendo pre post ws)         ; a position in the line
        (marker-ato m post after)       ; a marker starts there
        (l/appendo g (l/lcons a tail) after)
        (gapo g max-gap)                ; at most `max-gap` tokens later
        (agento a)                      ; an agent
        (l/== kind :marker+agent)
        (l/appendo m g mg)
        (l/conso a () at)
        (l/appendo mg at span))
      l/fail)]
   [(if (kinds :session-link)
      (l/fresh [pre post k]
        (l/appendo pre post ws)
        (link-ato k post)
        (l/== kind :session-link)
        (l/== span k))
      l/fail)]
   [(if (kinds :robot)
      (l/fresh [pre post]
        (l/appendo pre (l/lcons robot post) ws)
        (l/== kind :robot)
        (l/== span (list robot)))
      l/fail)]
   [(if (kinds :trailer)
      (l/fresh [pre post t]
        (l/appendo pre post ws)
        (trailer-ato t post)
        (l/== kind :trailer)
        (l/== span t))
      l/fail)]))

;; ── reading text ──────────────────────────────────────────────────────────

(def ^:private token-re
  (re-pattern (str "[\\p{L}\\p{N}]+|" robot)))

(def ^:private session-trailer
  #"claude[-_]session\s*:")

(defn tokens
  "The token list of one normalised line: letter/digit runs and the robot glyph.
   Punctuation, markdown and URL syntax separate tokens and are otherwise
   dropped, which is what makes `[Claude Code](https://claude.com/claude-code)`
   and `Claude Code` the same to the grammar.

   One thing punctuation must not erase: the `Claude-Session:` trailer. As bare
   tokens it reads `claude session`, the same as the prose `a live Claude
   session's pid`, so the trailer is rewritten to the single token
   `claudesession` before splitting, and only that token is a session link."
  [line]
  (re-seq token-re (str/replace line session-trailer " claudesession ")))

(m/=> tokens [:=> [:cat :string] [:maybe [:sequential :string]]])

(defn judge-span
  "The first attribution in one line under `cfg`, as {:kind :span}, or nil.
   `:span` is the matched tokens, normalised and joined by a space, so a
   refusal can quote exactly what it read (`authored by claude`)."
  [cfg line]
  (let [ws (tokens ((:normalize cfg) line))]
    (when (some (:anchors cfg) ws)
      (pldb/with-db (:db cfg)
        (when-let [[k s] (first (l/run 1 [q]
                                  (l/fresh [k s]
                                    (attributiono cfg (apply list ws) k s)
                                    (l/== q [k s]))))]
          {:kind k :span (str/join " " s)})))))

(m/=> judge-span [:=> [:cat :map :string] [:maybe [:map {:closed false}]]])

(defn judge
  "The kind of attribution in one line under `cfg`, or nil."
  [cfg line]
  (:kind (judge-span cfg line)))

(m/=> judge [:=> [:cat :map :string] [:maybe :keyword]])

(defn line-attribution
  "The kind of attribution in one line, or nil."
  [line]
  (judge default-config line))

(m/=> line-attribution [:=> [:cat :string] [:maybe :keyword]])

(defn attribution
  "The first attribution in `text`, as {:kind :line :span}, or nil. Line by
   line, so a marker on one line never pairs with an agent named three
   paragraphs later. `:kind` comes from `line-attribution`, the judge the
   mutation suite weakens; `:span` is the matched tokens, for the refusal."
  [text]
  (some (fn [line]
          (when-let [k (line-attribution line)]
            {:kind k
             :line (str/trim line)
             :span (:span (judge-span default-config line))}))
        (str/split-lines (str text))))

(m/=> attribution [:=> [:cat :any] [:maybe [:map {:closed false}]]])

;; ── running the facts backwards ───────────────────────────────────────────

(defn canonical-lines
  "Every attribution line the facts of `cfg` spell with no gap: marker+agent,
   link, trailer, glyph, as token vectors. The same relations `attributiono`
   consults, run in reverse; a test holds the judge to accepting every one of
   them, so the generator and the judge cannot drift apart."
  ([] (canonical-lines default-config))
  ([cfg]
   (pldb/with-db (:db cfg)
     (into (vec (l/run* [ws]
                  (l/fresh [m a]
                    (markero m) (agento a)
                    (l/appendo m [a] ws))))
           (concat (l/run* [ws] (linko ws))
                   (l/run* [ws] (trailero ws))
                   [[robot]])))))

;; ── the guard predicate ─────────────────────────────────────────────────────
;; `:pred/ai-attribution` lives in `hive-knowledge.guard.attribution-scope`. It
;; reads only commit, tag and PR or issue message text, never every string of a
;; tool input.


