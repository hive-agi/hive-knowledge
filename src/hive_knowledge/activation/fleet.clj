;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.activation.fleet
  "Fleet routing as ActivationRules, DERIVED from `docs/fleet-routing.edn`.

   That file answers \"I want to do X, which hive project owns it?\" for 80
   projects and about 150 intent triggers, and its own header declares it THE
   one hand-authored source. So this namespace reads it and derives; it never
   copies it. A transcribed rule set would be the Nth+1 copy that goes stale the
   first time somebody adds a project.

   Each project already has exactly one `fleet-index` memory entry, tagged
   `[\"fleet-index\" \"library-pointer\" \"ecosystem-map\" <project> ...]`, so a
   derived rule aims at `{:tags [\"fleet-index\" <project>]}` and resolves to
   precisely that entry.

   ## The hard part is not parsing, it is discrimination

   The triggers are prose (\"crawl a website into hive\"), and cues are TOKENS.
   Tokenising naively gives a vocabulary where \"the\" occurs in 34 projects and
   \"hive\" in 14: rules that fire on everything, which is worse than no rules,
   because they burn the cooldown and the pin cap on noise.

   Two filters, and the measured numbers are in `max-document-frequency`:

     STOP LIST      grammar and generic verbs, a fixed set.
     DOCUMENT FREQ  a token appearing in more than `max-document-frequency`
                    projects is not discriminating and is dropped. This is the
                    lever that does the real work, and it is derived from the
                    corpus rather than hand-listed, so it keeps working as the
                    file grows.

   ## One coupling, stated rather than hidden

   A derived cue can only ever match if `hive-mcp.channel.task-signal` would
   also produce that token from a real tool argument. That tokeniser lives in
   the host and this library must not require it, so the shapes are not shared
   code. They are kept safe in ONE DIRECTION instead: this namespace emits only
   plain lowercase words of 3 to 32 characters, which is a strict subset of what
   task-signal admits. Over-restrictive costs a missed activation; over-
   permissive would emit cues that can never match, which is the failure that
   looks like a working rule set and is not.

   Pure except `read-routing` and `install!`."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-knowledge.activation.registry :as reg]
            [taoensso.timbre :as log]
            [malli.core :as m]))

(def max-document-frequency
  "A token occurring in more than this many projects is dropped as
   undiscriminating.

   Measured over the real file (80 projects, 152 triggers, 530 token
   vocabulary, 394 of them already unique to one project):

     cutoff   projects left with NO cues   median cues per project
       2                  2                          6
       3                  0                          7
       4                  0                          7

   3 is the knee: the first cutoff at which every project still has cues, and
   raising it to 4 buys no extra coverage while readmitting commoner tokens."
  3)

(def max-cues-per-project
  "Cap on cues kept per project, rarest first. Bounds both the match cost and
   the chance that one broad token drags a project into an unrelated task."
  10)

(def min-token-chars
  "Shorter tokens are dropped. Two-letter words in this corpus are all grammar."
  3)

(def max-token-chars 32)

(def cooldown-turns
  "Fleet rules are NAVIGATIONAL: they answer \"which repo owns this\", which an
   agent needs once per topic, not once per task. Longer than the corrective
   rules in `defaults` for that reason."
  60)

(def stop-words
  "Grammar and generic verbs that survive the frequency cutoff only because they
   happen to be rare in this corpus."
  #{"the" "and" "for" "from" "with" "without" "into" "that" "this" "when"
    "you" "your" "its" "not" "but" "are" "was" "has" "have" "had" "get"
    "use" "using" "used" "one" "two" "new" "old" "any" "all" "own" "via"
    "per" "out" "off" "over" "under" "between" "through" "across" "onto"
    "want" "need" "make" "made" "let" "set" "put" "add" "run" "runs"
    "instead" "behind" "same" "each" "other" "than" "then" "some"})

(def ^:private token-re #"^[a-z][a-z0-9]*(?:[-_.][a-z0-9]+)*$")

(defn phrase-tokens
  "Candidate cue tokens in one trigger phrase.

   Splits on non-token characters and ALSO expands `-`/`_`/`.` compounds, so
   \"property-based\" yields the compound and both halves, the way a path or a
   qualified name decomposes on the host side."
  [s]
  (into #{}
        (comp (mapcat (fn [w] (cons w (str/split w #"[-_.]+"))))
              (filter (fn [w] (and (<= min-token-chars (count w) max-token-chars)
                                   (some? (re-matches token-re w))))))
        (remove str/blank? (str/split (str/lower-case (str s)) #"[^a-z0-9_.-]+"))))

(defn project-tokens
  "{project #{token}} over a routing map's `:when` triggers. Projects with no
   triggers are kept with an empty set so the caller can see them."
  [routing]
  (into {}
        (map (fn [[project {:keys [when]}]]
               [project (reduce into #{} (map phrase-tokens when))]))
        routing))

(defn document-frequency
  "{token n} where n is how many PROJECTS use the token, not how many times it
   occurs. Frequency within one project says nothing about discrimination."
  [tokens-by-project]
  (frequencies (mapcat identity (vals tokens-by-project))))

(defn discriminating-cues
  "{project #{cue}}: stop words and over-frequent tokens dropped, then capped at
   `max-cues-per-project` keeping the RAREST, ties broken alphabetically so the
   derivation is deterministic."
  [tokens-by-project]
  (let [df (document-frequency tokens-by-project)]
    (into {}
          (map (fn [[project tokens]]
                 [project (->> tokens
                               (remove stop-words)
                               (remove #(> (get df % 0) max-document-frequency))
                               (sort-by (juxt #(get df % 0) identity))
                               (take max-cues-per-project)
                               set)]))
          tokens-by-project)))

(defn routing->rules
  "ActivationRule maps derived from a routing map, one per project that kept at
   least one cue. Pure."
  [routing]
  (->> (discriminating-cues (project-tokens routing))
       (keep (fn [[project cues]]
               (when (seq cues)
                 {:id (keyword "fleet" (str project))
                  :when {:cues cues}
                  :then {:goal {:tags ["fleet-index" (str project)]}
                         :lane :floor
                         :cap 1}
                  :cooldown cooldown-turns})))
       (sort-by :id)
       vec))

;; =============================================================================
;; Boundary
;; =============================================================================

(defn candidate-paths
  "Where the routing file is looked for, in order. `HIVE_FLEET_ROUTING` wins so
   a deployment can say; the rest are the conventional checkout layouts.

   A fn rather than a def because the env var is read per call: a def would
   freeze whatever the environment was at load time, which is Capture-by-Var
   with extra steps."
  []
  (->> [(System/getenv "HIVE_FLEET_ROUTING")
        "docs/fleet-routing.edn"
        "../docs/fleet-routing.edn"
        (str (System/getProperty "user.home") "/PP/hive/docs/fleet-routing.edn")]
       (remove nil?)))

(defn read-routing
  "Parse the routing file at `path`, or nil when it is absent or unreadable.

   Total: an absent file is the normal case for a checkout that does not carry
   the fleet docs, and it must cost the fleet rules and nothing else."
  [path]
  (try
    (let [f (io/file path)]
      (when (.isFile f)
        (let [m (edn/read-string (slurp f))]
          (when (map? m) m))))
    (catch Throwable t
      (log/debug t "activation/fleet: cannot read routing at" path)
      nil)))

(defn find-routing
  "The first readable routing map among `candidate-paths`, as
   `[path routing]`, or nil."
  []
  (some (fn [p] (when-let [r (read-routing p)] [p r])) (candidate-paths)))

(defn install!
  "Derive fleet rules and register them. Returns the count installed, 0 when no
   routing file is found. The 1-arity takes an explicit path."
  ([]
   (if-let [[path routing] (find-routing)]
     (let [n (install! path)]
       (log/info "activation/fleet: derived" n "rules from" path)
       n)
     (do (log/debug "activation/fleet: no routing file found; no fleet rules")
         0)))
  ([path]
   (if-let [routing (read-routing path)]
     (reg/register-many! (routing->rules routing))
     0)))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Routing
  "docs/fleet-routing.edn: project -> {:when [trigger phrase] ...}. Open:
   entries also carry :entry and other prose keys."
  [:map-of :string [:map [:when {:optional true} [:maybe [:sequential :string]]]]])

(def TokensByProject [:map-of :string [:set :string]])

(def FleetRule
  "A derived rule map, before the registry builds it."
  [:map
   [:id :qualified-keyword]
   [:when [:map [:cues [:set :string]]]]
   [:then [:map [:goal [:map [:tags [:tuple [:= "fleet-index"] :string]]]]
           [:lane [:= :floor]] [:cap [:= 1]]]]
   [:cooldown :int]])

(m/=> phrase-tokens [:=> [:cat :any] [:set :string]])
(m/=> project-tokens [:=> [:cat Routing] TokensByProject])
(m/=> document-frequency [:=> [:cat TokensByProject] [:map-of :string pos-int?]])
(m/=> discriminating-cues [:=> [:cat TokensByProject] TokensByProject])
(m/=> routing->rules [:=> [:cat Routing] [:vector FleetRule]])
(m/=> candidate-paths [:=> [:cat] [:sequential :string]])
(m/=> read-routing [:=> [:cat :any] [:maybe :map]])
(m/=> find-routing [:=> [:cat] [:maybe [:tuple :string :map]]])
(m/=> install!
      [:function
       [:=> [:cat] [:int {:min 0}]]
       [:=> [:cat :any] [:int {:min 0}]]])
