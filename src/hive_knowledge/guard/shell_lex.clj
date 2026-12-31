;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.shell-lex
  "A shell command lexed just far enough for a guard to read what each simple
   command passes, and on which channel.

   `lex` returns the simple commands in order, each with its words (quotes
   removed), the files its stdout is redirected to, the bodies of its heredocs
   and here-strings, and the separator before it. It is what
   `hive-guard.core.match/tokenize` is not: heredoc-aware. That tokenizer splits
   on newlines, so a heredoc body reads as a run of separate commands, and it
   cannot say which text a command reads on stdin.

   Not a shell parser. Quotes, backslashes, `$( )` and backquotes, heredocs
   (`<<`, `<<-`, quoted delimiters), here-strings, pipes, `;` `&&` `||` `&`,
   and redirections are lexed; nothing is expanded or evaluated. Pure and
   total over any string."
  (:require [clojure.string :as str]
            [malli.core :as m]))

(def SimpleCommand
  "One lexed simple command: its words with quotes removed, the files its
   stdout is redirected to, the bodies of its heredocs and here-strings, and
   the separator before it (nil for the first)."
  (m/schema [:map {:closed false}
             [:words [:vector :string]]
             [:outs [:vector :string]]
             [:heredocs [:vector :string]]
             [:sep [:maybe :keyword]]]))

(defn- new-cmd [sep] {:words [] :outs [] :heredocs [] :sep sep})

(defn- add [st s] (update st :word #(str % s)))

(defn- flush-word
  "End the current word: an operand, a redirect target, a here-string body, or
   (for an fd duplication or an input redirect) nothing."
  [st]
  (if-let [w (:word st)]
    (-> (case (:redir st)
          :out  (update-in st [:cmd :outs] conj w)
          :here (update-in st [:cmd :heredocs] conj w)
          :drop st
          (update-in st [:cmd :words] conj w))
        (assoc :word nil :redir nil))
    st))

(defn- push-cmd
  "End the current simple command; the next one starts after separator `sep`."
  [st sep]
  (let [st (flush-word st)
        c  (:cmd st)]
    (-> (if (or (seq (:words c)) (seq (:outs c)) (seq (:heredocs c)) (:hd? c))
          (update st :cmds conj c)
          st)
        (assoc :cmd (new-cmd sep) :redir nil))))

(defn- closing-paren
  "Index just past the `)` that closes a `$(` whose body starts at `i`."
  [^String s i]
  (let [n (count s)]
    (loop [j i depth 1 q nil]
      (if (>= j n)
        n
        (let [c (.charAt s j)]
          (cond
            q                          (recur (inc j) depth (when-not (= c q) q))
            (#{\' \"} c)               (recur (inc j) depth c)
            (= c \()                   (recur (inc j) (inc depth) nil)
            (and (= c \)) (= 1 depth)) (inc j)
            (= c \))                   (recur (inc j) (dec depth) nil)
            :else                      (recur (inc j) depth nil)))))))

(defn- word-char? [c]
  (not (or (Character/isWhitespace (char c)) (#{\; \| \& \< \> \( \)} c))))

(defn- read-delimiter
  "[delimiter index-after] of the heredoc word at `i`, its quotes removed."
  [^String s i]
  (let [n (count s)
        i (loop [i i] (if (and (< i n) (#{\space \tab} (.charAt s i))) (recur (inc i)) i))]
    (loop [j i acc "" q nil]
      (if (>= j n)
        [acc j]
        (let [c (.charAt s j)]
          (cond
            q              (if (= c q) (recur (inc j) acc nil) (recur (inc j) (str acc c) q))
            (#{\' \"} c)   (recur (inc j) acc c)
            (= c \\)       (recur (inc j) acc nil)
            (word-char? c) (recur (inc j) (str acc c) nil)
            :else          [acc j]))))))

(defn- read-bodies
  "Consume the bodies of the `pending` heredocs, which start on the line after
   the newline at `i`. Returns [index-to-resume-at [[cmd-index body] ...]]."
  [^String s i pending]
  (let [n (count s)]
    (loop [pos (inc i) ps pending out []]
      (if-let [[p & more] (seq ps)]
        (let [[body nxt] (loop [pos pos lines []]
                           (if (>= pos n)
                             [(str/join "\n" lines) n]
                             (let [e    (or (str/index-of s "\n" pos) n)
                                   line (subs s pos e)]
                               (if (= (str/trim line) (:delim p))
                                 [(str/join "\n" lines) (min n (inc e))]
                                 (recur (inc e) (conj lines line))))))]
          (recur nxt more (conj out [(:idx p) body])))
        [(min pos n) out]))))

(defn- lex-heredoc
  "The `<<` (or `<<-`) at `i`: register its delimiter against the current
   command, whose body the next newline consumes."
  [^String s i st]
  (let [j     (+ i 2)
        j     (if (and (< j (count s)) (= \- (.charAt s j))) (inc j) j)
        [d e] (read-delimiter s j)
        st    (flush-word st)]
    [e (-> st
           (update :pending conj {:idx (count (:cmds st)) :delim d})
           (assoc-in [:cmd :hd?] true))]))

(defn- lex-redirect-out
  "The `>` at `i`: a leading fd number is dropped, `>&N` duplicates an fd,
   anything else names the file written."
  [^String s i nx st]
  (let [w    (:word st)
        st   (if (and (seq w) (every? #(Character/isDigit (char %)) w))
               (assoc st :word nil)
               (flush-word st))
        j    (if (#{\> \|} nx) (+ i 2) (inc i))
        amp? (and (< j (count s)) (= \& (.charAt s j)))]
    [(if amp? (inc j) j) (assoc st :redir (if amp? :drop :out))]))

(defn- attach-bodies
  "Put each [cmd-index body] into that command's `:heredocs`."
  [st found]
  (reduce (fn [st [idx body]] (update-in st [:cmds idx :heredocs] conj body))
          st found))

(defn lex
  "The simple commands of shell text `s`, in order, each
   {:words [..] :outs [..] :heredocs [..] :sep kw}: its words with quotes
   removed, the files it redirects stdout to, the bodies of its heredocs and
   here-strings, and the separator before it (:pipe when stdin is the previous
   command's output). A `$( )` or backquoted span stays inside its word."
  [s]
  (let [^String s (str s)
        n (count s)]
    (loop [i  0
           st {:cmds [] :cmd (new-cmd nil) :word nil :redir nil :q nil :pending []}]
      (if (>= i n)
        (:cmds (push-cmd st :end))
        (let [c  (.charAt s i)
              nx (when (< (inc i) n) (.charAt s (inc i)))
              q  (:q st)]
          (cond
            (= q \')
            (if (= c \') (recur (inc i) (assoc st :q nil)) (recur (inc i) (add st c)))

            (= q \")
            (cond (= c \")                           (recur (inc i) (assoc st :q nil))
                  (and (= c \\) (= nx \newline))      (recur (+ i 2) st)
                  (and (= c \\) (#{\" \\ \$ \`} nx))  (recur (+ i 2) (add st nx))
                  :else                              (recur (inc i) (add st c)))

            (= c \\)
            (cond (nil? nx)       (recur (inc i) st)
                  (= nx \newline) (recur (+ i 2) st)
                  :else           (recur (+ i 2) (add st nx)))

            (#{\' \"} c)
            (recur (inc i) (-> st (assoc :q c) (update :word #(or % ""))))

            (and (= c \$) (= nx \())
            (let [e (closing-paren s (+ i 2))] (recur e (add st (subs s i e))))

            (= c \`)
            (let [e (or (some-> (str/index-of s "`" (inc i)) inc) n)]
              (recur e (add st (subs s i e))))

            (and (= c \#) (nil? (:word st)))
            (recur (or (str/index-of s "\n" i) n) st)

            (#{\space \tab \return} c)
            (recur (inc i) (flush-word st))

            (= c \newline)
            (let [st (push-cmd st :newline)]
              (if (seq (:pending st))
                (let [[pos found] (read-bodies s i (:pending st))]
                  (recur pos (assoc (attach-bodies st found) :pending [])))
                (recur (inc i) st)))

            (= c \;)     (recur (inc i) (push-cmd st :seq))
            (#{\( \)} c) (recur (inc i) (push-cmd st :seq))

            (= c \&)
            (cond (= nx \&) (recur (+ i 2) (push-cmd st :and))
                  (= nx \>) (recur (+ i 2) (assoc (flush-word st) :redir :out))
                  :else     (recur (inc i) (push-cmd st :bg)))

            (= c \|)
            (if (= nx \|)
              (recur (+ i 2) (push-cmd st :or))
              (recur (if (= nx \&) (+ i 2) (inc i)) (push-cmd st :pipe)))

            (and (= c \<) (= nx \<) (< (+ i 2) n) (= \< (.charAt s (+ i 2))))
            (recur (+ i 3) (assoc (flush-word st) :redir :here))

            (and (= c \<) (= nx \<))
            (let [[e st] (lex-heredoc s i st)] (recur e st))

            (= c \<)
            (recur (inc i) (assoc (flush-word st) :redir :drop))

            (= c \>)
            (let [[e st] (lex-redirect-out s i nx st)] (recur e st))

            :else
            (recur (inc i) (add st c))))))))

(m/=> lex [:=> [:cat :any] [:vector SimpleCommand]])

;;; ---------------------------------------------------------------------------
;;; Reading lexed commands
;;; ---------------------------------------------------------------------------

(defn basename
  "The last `/`-separated segment of `s`."
  [^String s]
  (subs s (inc (.lastIndexOf s "/"))))

(m/=> basename [:=> [:cat :string] :string])

(defn head-of
  "The program lexed command `c` runs: the basename of its first word, or nil
   when it has no words."
  [{:keys [words]}]
  (some-> (first words) basename))

(m/=> head-of [:=> [:cat :map] [:maybe :string]])

(defn pipelines
  "Lexed commands `cmds` grouped into pipelines, in order: a command whose
   separator is a pipe joins the pipeline before it."
  [cmds]
  (reduce (fn [acc c]
            (if (and (= :pipe (:sep c)) (seq acc))
              (conj (pop acc) (conj (peek acc) c))
              (conj acc [c])))
          []
          cmds))

(m/=> pipelines [:=> [:cat [:sequential :map]] [:vector [:vector :map]]])
