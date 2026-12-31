;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.cold-test
  "`:pred/cold-test-launch`: a shell command that starts a cold test JVM, seen
   through the wrappers that hide one, with ONE sanctioned exception.

   The ruling: tests run in a warm REPL
   (cider spawn + clojure_eval). Two frictions showed the regex rule was
   neither coherent nor complete:

   - 20261103170204-5e04f7e6 / 20261106161118-40d97dac: with Emacs or cider
     down there was NO sanctioned path at all, so agents routed around it.
   - 20261103174427-580cd4cd: the regex judged only the visible line, so a
     cold JVM inside a script file (`bash t.sh`, `rv04-heavy.sh` running a
     script) passed while the same launch spelled inline was refused.

   The answer, as data:

   LAUNCH   a segment with a launcher token (`clojure`, `clj`, `clj-test`,
            `hive-clj`, any directory, anywhere in the segment, so `timeout`,
            `nohup`, `env`, `flock` and ad-hoc wrappers such as `rv04-heavy.sh
            clojure ...` are seen) followed by a `-M`/`-X`/`-A` alias list
            holding a `test*` alias; or a `run-tests` / `test-sandboxed.sh`
            token. A segment headed by echo/grep/cat/... is text.
   WHERE    the command line itself (continuations joined, heredoc text
            bodies dropped, heredocs fed to a shell kept, `sh -c` payloads
            unpacked by the shared tokenizer) AND the text of every local
            script file the command executes (`script-exec`, one level).
   GATE     `hive-clj -J-Xmx<N>` with N <= `gate-max-heap-mb` is the
            sanctioned final gate: hive-clj refuses to start without host
            headroom, and the heap is named and small. It is never refused,
            inline or in a script. Every other launch is.

   Total: no command or an unreadable script matches nothing new."
  (:require [clojure.string :as str]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.pred.test-jvm :as tj]
            [hive-knowledge.guard.script-exec :as script-exec]
            [malli.core :as m]))

(def gate-launcher
  "The sanctioned final-gate launcher."
  "hive-clj")

(def gate-max-heap-mb
  "Largest heap the sanctioned gate may name, in MB."
  2048)

(def launchers
  "Basenames whose argv starts a Clojure JVM."
  #{"clojure" "clj" "clj-test" "hive-clj"})

(def runner-scripts
  "Basenames that start a test JVM on their own."
  #{"run-tests" "test-sandboxed.sh"})

(defn- basename [s]
  (-> (or (peek (str/split (str s) #"/")) "")
      (str/replace #"^[({]+" "")
      (str/replace #"\)+$" "")))

(defn heap-mb
  "The heap a `-J-Xmx<size>` token names, in MB, or nil."
  [tok]
  (when-let [[_ n u] (and (string? tok) (re-matches #"-J-Xmx(\d+)([gGmMkK]?)" tok))]
    (let [n (parse-long n)]
      (case (str/lower-case u)
        "g" (* n 1024)
        "m" n
        "k" (quot n 1024)
        (quot n (* 1024 1024))))))

(m/=> heap-mb [:=> [:cat :any] [:maybe :int]])

(defn- sanctioned-at?
  "True when the launcher at `i` is the gate with a named heap within bound."
  [segment i]
  (and (= gate-launcher (basename (nth segment i)))
       (let [opts (take-while (complement tj/test-alias-token?) (drop (inc i) segment))]
         (boolean (some #(some-> (heap-mb %) (<= gate-max-heap-mb)) opts)))))

(defn runner-token?
  "True when `tok` is a runner script INVOKED as a command word: a path whose
   basename is in `runner-scripts`. A word that only carries the text is data,
   not a launch: the form `(clojure.test/run-tests 'a.b)` handed to an nREPL
   client opens with a paren, and a qualified symbol `clojure.test/run-tests`
   has a dotted namespace where a path has a directory. Pure."
  [tok]
  (boolean
   (and (string? tok)
        (contains? runner-scripts (basename tok))
        (not (re-find #"^[({'#]" tok))
        (not (re-matches #"[A-Za-z][A-Za-z0-9_-]*(\.[A-Za-z0-9_-]+)+/[^/]+" tok)))))

(defn- mention? [segment]
  (let [head (first (drop-while #(or (re-matches #"[A-Za-z_][A-Za-z0-9_]*=.*" %)
                                     (contains? #{"(" "{"} %))
                                segment))]
    (boolean (and head (contains? tj/mention-heads (basename head))))))

(defn launch-segment?
  "True when token vector `segment` starts a cold test JVM that is not the
   sanctioned gate."
  [segment]
  (boolean
   (and (seq segment)
        (not (mention? segment))
        (some (fn [[i tok]]
                (let [b (basename tok)]
                  (or (runner-token? tok)
                      (and (contains? launchers b)
                           (some tj/test-alias-token? (drop (inc i) segment))
                           (not (sanctioned-at? segment i))))))
              (map-indexed vector segment)))))

(m/=> launch-segment? [:=> [:cat [:sequential :string]] :boolean])

(defn launch-text?
  "True when shell text `s` holds a launch: its segments, heredoc bodies fed
   to a shell, and `sh -c` payloads."
  [s]
  (boolean
   (when (and (string? s) (not (str/blank? s)))
     (let [{:keys [text bodies]} (tj/split-heredocs (tj/join-continuations s))]
       (some launch-segment?
             (concat (gm/command-segments text)
                     (mapcat gm/command-segments (vals bodies))))))))

(m/=> launch-text? [:=> [:cat :any] :boolean])

(defn make-pred
  "`:pred/cold-test-launch` over script-exec `ports`."
  [ports]
  (fn [event _match-spec]
    (let [cmd (gm/command-of event)]
      (boolean
       (or (launch-text? cmd)
           (some launch-text? (script-exec/script-texts ports event)))))))

(defn pred-cold-test-launch
  "`:pred/cold-test-launch` over the real filesystem port. A named fn, so the
   registry can hold its var and follow a hot reload."
  [event match-spec]
  ((make-pred script-exec/default-ports) event match-spec))

(def predicates
  {:pred/cold-test-launch #'pred-cold-test-launch})

(defn register-preds!
  "Register `predicates` with the engine. Idempotent. Returns the keys."
  []
  (mapv (fn [[k f]] (gm/register-pred! k f) k) predicates))

(def ^:private ScriptPorts
  "script-exec ports: :read-script, (fn [path]) -> text or nil."
  [:map [:read-script {:optional true} ifn?]])

(m/=> make-pred [:=> [:cat ScriptPorts] ifn?])
(m/=> pred-cold-test-launch [:=> [:cat :map :any] :boolean])
(m/=> runner-token? [:=> [:cat :any] :boolean])
(m/=> register-preds! [:=> [:cat] [:vector :keyword]])

(register-preds!)
