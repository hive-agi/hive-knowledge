;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.findings.core
  "Pure calculations over TestFindings: the schema, identity, the open/sight
   decision, the tags a finding is stored under, merging a repeat sighting,
   and the rule that closes a finding as fixed.

   Stratum: Promote. No I/O, no atoms, no logging. The store is the only
   boundary; everything it decides is computed here first.

   Shape copied from hive-knowledge.friction.core (fingerprint, the tag
   families, merge-sighting, sighting-policy, resolve-tags): the friction
   namespaces are untouched, a later step may extract a shared one.

   Persistence shape: a finding is an ordinary memory entry of type
   `finding`. Everything a query filters on lives in TAGS (one family per
   field); the human-readable account lives in CONTENT.

   Contract: decision an earlier design decision. Only `:failed` and
   blocking verdicts open a finding; `:incomplete`, `:unproven` and `:stale`
   are refused by the schema (`:finding/kind`)."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [malli.error :as me])
  (:import [java.security MessageDigest]))

;; =============================================================================
;; Schema
;; =============================================================================

(def entry-type
  "Memory type every finding is stored as."
  "finding")

(def sources
  [:autonomous :hive-test :hive-cljs :reachability :hive-domain :conformance])

(def kinds [:failed :blocking])

(def detected-at-layers
  "Where the defect was caught."
  [:review :kernel :tlc :generative :conformance :e2e :production])

(def introduced-at-layers
  "Where the defect entered (Praxis correctness-by-construction)."
  [:requirement :specification :design :module-spec :code :adapter])

(def Artifact
  "A plain artifact reference: the ArtifactRecord subset, no PR #214/#215."
  [:map {:closed true}
   [:path :string]
   [:sha256 {:optional true} :string]
   [:kind {:optional true} [:or :keyword :string]]])

(def Replay
  [:map {:closed true}
   [:store :string]
   [:run :string]
   [:pin :map]])

(def TestFinding
  "One failed (or blocking) check, as a producer reports it. The fingerprint
   is derived (`fingerprint`); a producer may send it, and must then send the
   right one."
  [:map {:closed true}
   [:finding/fingerprint {:optional true} [:string {:min 12 :max 12}]]
   [:finding/source (into [:enum] sources)]
   [:finding/kind (into [:enum] kinds)]
   [:finding/detected-at (into [:enum] detected-at-layers)]
   [:finding/run [:string {:min 1}]]
   [:finding/service [:string {:min 1}]]
   [:finding/subject :any]
   [:finding/card {:optional true} :string]
   [:finding/layer {:optional true} :keyword]
   [:finding/check-id {:optional true} :any]
   [:finding/reason {:optional true} :keyword]
   [:finding/evidence-ids {:optional true} [:vector :any]]
   [:finding/artifacts {:optional true} [:vector Artifact]]
   [:finding/replay {:optional true} Replay]
   [:finding/at {:optional true} :int]])

(def ^:private finding-explainer (m/explainer TestFinding))

;; =============================================================================
;; Canonical form hf1
;; =============================================================================
;; Portable on purpose: no printer, no format, no escaping. Only string
;; concatenation, a UTF-8 byte count computed from code units, and an
;; explicit trim set, so the same code moves to cljc (the one host call is
;; `code-at`).

(def trim-code-points
  "The code points trimmed from both ends of service and of a string subject.
   Explicit, so the JVM and JavaScript agree (Java isWhitespace and JS trim
   differ, e.g. on U+00A0)."
  (into #{0x09 0x0A 0x0B 0x0C 0x0D 0x20 0xA0 0x1680
          0x2028 0x2029 0x202F 0x205F 0x3000 0xFEFF}
        (range 0x2000 0x200B)))

(def max-safe-integer
  "Largest integer magnitude hf1 encodes (2^53 - 1, exact in JavaScript)."
  9007199254740991)

(def max-depth "Deepest vector nesting hf1 encodes (a top-level vector is 1)." 4)

(def max-elements "Most elements one vector may hold in hf1." 32)

(defn- code-at
  "The UTF-16 code unit at index I of S, as an integer."
  [^String s i]
  (int (.charAt s (int i))))

(defn trim-canonical
  "S without any `trim-code-points` at either end."
  [s]
  (let [n     (count s)
        start (loop [i 0]
                (if (and (< i n) (contains? trim-code-points (code-at s i))) (recur (inc i)) i))
        end   (loop [j n]
                (if (and (> j start) (contains? trim-code-points (code-at s (dec j)))) (recur (dec j)) j))]
    (subs s start end)))

(defn utf8-count
  "The number of UTF-8 bytes of S, counted from its UTF-16 code units: a
   surrogate pair is one 4-byte code point. Only meaningful for a string
   with no unpaired surrogate (`unpaired-surrogate?`); hf1 refuses such a
   string before it counts."
  [s]
  (let [n (count s)]
    (loop [i 0 acc 0]
      (if (>= i n)
        acc
        (let [c (code-at s i)]
          (cond
            (< c 0x80)  (recur (inc i) (+ acc 1))
            (< c 0x800) (recur (inc i) (+ acc 2))
            (and (<= 0xD800 c 0xDBFF) (< (inc i) n) (<= 0xDC00 (code-at s (inc i)) 0xDFFF))
            (recur (+ i 2) (+ acc 4))
            :else       (recur (inc i) (+ acc 3))))))))

(defn unpaired-surrogate?
  "True when S holds an unpaired UTF-16 surrogate: a high surrogate
   (U+D800 to U+DBFF) not followed by a low one, or a low surrogate
   (U+DC00 to U+DFFF) not preceded by a high one. Walks the code units, so
   it runs before any byte count or hash: the JVM encodes a lone surrogate
   as \"?\" (1 byte) and JavaScript as U+FFFD (3 bytes), and the length
   prefix of hf1 would then lie."
  [s]
  (let [n (count s)]
    (loop [i 0]
      (if (>= i n)
        false
        (let [c (code-at s i)]
          (cond
            (<= 0xD800 c 0xDBFF) (if (and (< (inc i) n) (<= 0xDC00 (code-at s (inc i)) 0xDFFF))
                                   (recur (+ i 2))
                                   true)
            (<= 0xDC00 c 0xDFFF) true
            :else                (recur (inc i))))))))

(defn- blank-text? [s]
  (= "" (trim-canonical s)))

(defn- keyword-text [k]
  (if-let [n (namespace k)] (str n "/" (name k)) (name k)))

(defn- blank-subject-element?
  "A subject element that carries no text of its own: nil, a blank string, a
   keyword whose text is blank ((keyword \"\")), or a sequential holding only
   such elements ([[]], [[nil]], [[\"\"]]). Amendment 20261204002711 point 1:
   these are blank subjects in disguise, so an element without text cannot be
   the one element that makes a subject non-blank.
   Reads at most `max-elements` + 1 elements per level, so an infinite
   sequence is not walked."
  [x]
  (or (nil? x)
      (and (string? x) (blank-text? x))
      (and (keyword? x) (blank-text? (keyword-text x)))
      (and (sequential? x)
           (every? blank-subject-element? (take (inc max-elements) x)))))

(defn- blank-subject?
  "True for a subject that carries no text: nil, a blank string, a keyword
   whose text is blank ((keyword \"\")), or a sequential with no element that
   carries text of its own (see `blank-subject-element?`), so [], [nil],
   [\"\"], [[]], [[nil]], [[\"\"]] and [(keyword \"\")] are all refused.
   Reads at most `max-elements` + 1 elements per level, so an infinite
   sequence is not walked. A lazy sequence that throws while being realised
   answers false, so `canonical-result` refuses it instead of throwing."
  [s]
  (try
    (or (nil? s)
        (and (string? s) (blank-text? s))
        (and (keyword? s) (blank-text? (keyword-text s)))
        (and (sequential? s)
             (every? blank-subject-element? (take (inc max-elements) s))))
    (catch Throwable _ false)))

(defn- blank-service? [s]
  (and (string? s) (blank-text? s)))

(defn- safe-integer? [x]
  (and (integer? x) (<= (- max-safe-integer) x max-safe-integer)))

(defn- bounded-elements
  "How many elements X holds, realised up to `max-elements` + 1 of them:
   `(count (take N x))`, NOT `bounded-count`, which realises one element past
   the bound. That matters when the element past the bound throws: realization
   happens here, so the caller sees the throw and can refuse (review round 4,
   N10). An infinite sequence answers `max-elements` + 1 instead of being
   walked."
  [x]
  (count (take (inc max-elements) x)))

(defn- enc
  "The hf1 encoding of X at nesting DEPTH, or ::refused. A string or a
   keyword's text with an unpaired surrogate is refused before its bytes are
   counted. A string is trimmed with `trim-code-points` (also inside a
   vector). A sequential value is realised up to `max-elements` + 1 elements,
   so an infinite sequence is refused, not walked, and a lazy tail that throws
   while being realised refuses the value instead of escaping."
  [x depth]
  (try
    (cond
      (nil? x)          "~"
      (string? x)       (if (unpaired-surrogate? x)
                          ::refused
                          (let [t (trim-canonical x)] (str "s" (utf8-count t) ":" t)))
      (keyword? x)      (let [t (keyword-text x)]
                          (if (unpaired-surrogate? t)
                            ::refused
                            (str "k" (utf8-count t) ":" t)))
      (safe-integer? x) (str "i" x ";")
      (and (sequential? x) (< depth max-depth))
      (if (> (bounded-elements x) max-elements)
        ::refused
        (let [xs    (vec x)
              parts (mapv #(enc % (inc depth)) xs)]
          (if (some #{::refused} parts)
            ::refused
            (apply str "[" (count xs) ":" parts))))
      :else             ::refused)
    (catch Throwable _ ::refused)))

(defn- canonical-field
  "The hf1 encoding of FIELD's value V, or ::refused. A blank subject (nil,
   a blank string, a keyword of blank text, or a sequential with no element
   that carries text of its own) is refused.

   A throw while V is realised is a refusal too, not an escape: a lazy
   sequence (realized by `enc` or by `blank-subject?`) is arbitrary code, and
   the whole contract says `:findings/not-canonical`, never an exception
   (review round 4, N10)."
  [field v]
  (try
    (case field
      :service (if (and (string? v) (not (blank-text? v))) (enc (trim-canonical v) 0) ::refused)
      :subject (if (blank-subject? v) ::refused (enc v 0))
      (:layer :reason) (if (or (nil? v) (keyword? v)) (enc v 0) ::refused))
    (catch Throwable _ ::refused)))

(defn canonical-result
  "{:canonical s} for FINDING, or {:error :findings/not-canonical :field f}
   naming the first field (service, subject, layer, reason) outside the hf1
   grammar."
  [finding]
  (loop [fields [:service :subject :layer :reason] acc "hf1|"]
    (if-let [f (first fields)]
      (let [e (canonical-field f (get finding (keyword "finding" (name f))))]
        (if (= ::refused e)
          {:error :findings/not-canonical :field f
           :message (str (name f) " is outside the hf1 grammar: a non-blank string, a keyword, nil (layer and reason), an integer of magnitude at most "
                         max-safe-integer ", or a vector of those (depth at most " max-depth ", at most " max-elements
                         " elements, at least one element that is not nil and not blank), with no unpaired UTF-16 surrogate in any text")}
          (recur (rest fields) (str acc e))))
      {:canonical acc})))

;; =============================================================================
;; Identity
;; =============================================================================

(def ^:private hex-digits "0123456789abcdef")

(defn- sha256-bytes
  "SHA-256 of the UTF-8 bytes of S (the one host call of the fingerprint)."
  [^String s]
  (.digest (MessageDigest/getInstance "SHA-256") (.getBytes s "UTF-8")))

(defn- hex-prefix
  "The first N lowercase hex characters of the byte array BS."
  [bs n]
  (let [bs (vec bs)]
    (subs (apply str (mapcat (fn [b] (let [u (bit-and (long b) 0xff)]
                                       [(nth hex-digits (quot u 16)) (nth hex-digits (rem u 16))]))
                             (take (quot (inc n) 2) bs)))
          0 n)))

(defn- canon
  "A value as DISPLAY text for card titles and content (never identity):
   strings trimmed, keywords without the colon, nil empty, anything else
   printed."
  [x]
  (cond
    (nil? x)     ""
    (string? x)  (trim-canonical x)
    (keyword? x) (keyword-text x)
    :else        (pr-str x)))

(defn canonical
  "The hf1 canonical form of FINDING (an earlier design decision and
   its second amendment 20261203223457-4b97b135):

     \"hf1|\" enc(service) enc(subject) enc(layer) enc(reason)

   enc(nil) = \"~\"; enc(string s) = \"s\" <UTF-8 byte count> \":\" s;
   enc(keyword k) = \"k\" <UTF-8 byte count of t> \":\" t, t namespace/name or
   name; enc(integer i) = \"i\" <decimal> \";\" for |i| <= 2^53 - 1;
   enc(vector v) = \"[\" <element count> \":\" enc of each element (depth at
   most 4, at most 32 elements at one level). service and every string (a
   string subject, a string inside a vector) are trimmed with
   `trim-code-points`; service must not be blank, and a subject must not be
   blank: nil, a blank string, a keyword with no text of its own, or a
   sequential with no element that carries text of its own (an empty vector,
   one holding only nil, one holding only an empty vector, one holding only a
   blank keyword) is refused (amendment 20261204002711, point 1: a blank in
   disguise is still blank). layer and reason are a keyword or nil.

   The text of a keyword is its identity: (keyword nil \"a/b\") and :a/b are
   the same value here. A number is an integer only when its TYPE is an
   integer type (Long, Integer, Short, Byte, BigInt, BigInteger): 1.0 is
   refused. A cljc implementation must refuse a JavaScript number with a
   fraction and must document that 1.0 cannot be told from 1 there.

   A string (service, subject, the text of a keyword, a string inside a
   vector) holding an unpaired UTF-16 surrogate is refused before any byte
   is counted or hashed: the JVM encodes it as \"?\" and JavaScript as
   U+FFFD, so the length prefix would lie. A sequential value is realised up
   to 32 elements at one level (a 33rd refuses it), so an infinite sequence
   is refused, not walked; the lazy tail is realised only as far as that
   bound, and an element that throws while being realised refuses the value
   instead of escaping (review round 4, N10).

   Answers the string, or {:error :findings/not-canonical :field f} for a
   value outside the grammar (map, set, float, boolean, symbol, larger
   integer, deeper or longer vector, unpaired surrogate, blank subject)."
  [finding]
  (let [r (canonical-result finding)]
    (or (:canonical r) r)))

(defn fingerprint
  "Stable identity of the defect FINDING describes: the first 12 lowercase
   hex characters of SHA-256 over the UTF-8 bytes of `canonical`. Run, time,
   agent and evidence ids are sighting data and never enter it. Answers the
   refusal map of `canonical` when FINDING is outside the grammar."
  [finding]
  (let [c (canonical finding)]
    (if (string? c) (hex-prefix (sha256-bytes c) 12) c)))

(defn entry-id
  "The deterministic memory entry id of the finding with FINGERPRINT, so a
   second writer lands on the same row instead of a new one."
  [fingerprint]
  (str "finding-" fingerprint))

(defn finding-errors
  "Nil when FINDING is a valid TestFinding with a correct fingerprint (when it
   carries one), else a humanized error map."
  [finding]
  (or (some-> (finding-explainer finding) me/humanize)
      (when (blank-service? (:finding/service finding))
        {:finding/service ["must not be blank"]})
      (when (blank-subject? (:finding/subject finding))
        {:finding/subject ["must not be blank"]})
      (let [r (canonical-result finding)]
        (when (:error r)
          {(keyword "finding" (name (:field r))) [(:message r)]}))
      (when-let [fp (:finding/fingerprint finding)]
        (when (not= fp (fingerprint finding))
          {:finding/fingerprint [(str "does not match the finding's identity; expected " (fingerprint finding))]}))))

;; =============================================================================
;; Tags (the persisted contract)
;; =============================================================================

(def ^:private tag-prefix
  {:fp "finding-fp:" :count "finding-count:" :status "finding-status:"
   :source "source:" :kind "finding-kind:" :layer "finding-layer:"
   :detected-at "finding-detected-at:" :introduced-at "finding-introduced-at:"
   :prevented-by "finding-prevented-by:" :card "finding-card:"
   :regressions "finding-regressions:" :run "run:" :ref "finding-resolution-ref:"
   :branch "finding-resolution-branch:"
   :duplicate-of "finding-duplicate-of:"})

(defn- tag [field v] (str (tag-prefix field) (if (keyword? v) (subs (str v) 1) v)))

(defn tag-values
  "Every value carried by FIELD's tag family in TAGS."
  [tags field]
  (let [p (tag-prefix field)]
    (into [] (keep #(when (str/starts-with? % p) (subs % (count p)))) tags)))

(defn tag-value [tags field] (first (tag-values tags field)))

(defn- set-tag
  "TAGS with FIELD's family replaced by the single value V."
  [tags field v]
  (let [p (tag-prefix field)]
    (conj (into [] (remove #(str/starts-with? % p)) tags) (tag field v))))

(defn- add-tag [tags field v]
  (let [t (tag field v)] (if (some #{t} tags) (vec tags) (conj (vec tags) t))))

(defn finding->tags
  "The tags a fresh FINDING is stored under: status open, one sighting."
  [{:finding/keys [source kind detected-at layer run] :as finding}]
  (cond-> [entry-type
           (tag :fp (fingerprint finding))
           (tag :count 1)
           (tag :status :open)
           (tag :run run)
           (tag :source source)
           (tag :kind kind)
           (tag :detected-at detected-at)]
    layer (conj (tag :layer layer))))

(defn sighting-count [tags]
  (or (some-> (tag-value tags :count) parse-long) 1))

(defn regression-count [tags]
  (or (some-> (tag-value tags :regressions) parse-long) 0))

;; =============================================================================
;; Decide
;; =============================================================================

(def sighting-policy
  "What a new sighting does to a stored finding, by its status tag value.
   :regress reopens and counts a regression (a fix stopped holding). A
   wontfix or duplicate finding stays closed; an open one stays open."
  {"resolved/fixed" :regress})

(defn decide
  "What reporting FINDING does, given the STORED entry's tags (nil when the
   fingerprint is absent): :open (absent) or :sight (present).
   A sighting also says whether it :reopen?s and whether it counts a
   :regression?."
  [stored-tags]
  (if (nil? stored-tags)
    {:action :open}
    (let [policy (sighting-policy (tag-value stored-tags :status))]
      {:action     :sight
       :reopen?    (= :regress policy)
       :regression? (= :regress policy)})))

(def max-run-tags
  "Most run:<id> tags kept on a finding. Older run ids are dropped (the
   newest are kept); the finding-count tag stays exact."
  32)

(defn- cap-run-tags
  "TAGS with only the newest `max-run-tags` run:<id> tags (the last ones in
   tag order, which is the order they were added)."
  [tags]
  (let [p     (tag-prefix :run)
        runs  (filterv #(str/starts-with? % p) tags)
        drop? (set (take (- (count runs) max-run-tags) runs))]
    (if (seq drop?) (into [] (remove drop?) tags) (vec tags))))

(defn merge-sighting
  "TAGS of a stored finding after FINDING sighted it again: count + 1, the
   new run added, the source added when new, and per `decide` a fixed
   finding reopens and counts a regression. Only the newest `max-run-tags`
   run tags are kept: older run ids are dropped, the count stays exact."
  [tags {:finding/keys [run source] :as _finding}]
  (let [{:keys [reopen? regression?]} (decide tags)]
    (cond-> (-> (vec tags)
                (set-tag :count (inc (sighting-count tags)))
                (add-tag :run run)
                cap-run-tags
                (add-tag :source source))
      reopen?      (set-tag :status :open)
      regression?  (set-tag :regressions (inc (regression-count tags))))))

;; =============================================================================
;; Resolve
;; =============================================================================

(def resolutions [:fixed :wontfix :duplicate])

(defn resolve-check
  "Pure check of a resolve request: {:resolution :introduced-at :prevented-by
   :reason :ref :branch :duplicate-of}. Resolution fixed REQUIRES :introduced-at
   (requirement, specification, design, module-spec, code, adapter),
   :prevented-by: the id of the declaration that now makes the defect
   impossible (law, guard, type, flow label, test), or :none with a :reason,
   and where the fix lives: :ref (the fixing commit sha or pull request) and
   :branch (the branch that commit sits on, e.g. staging or main). As in the
   friction addon: a fix on a branch the running server does not load is not
   live, and a bare `fixed` hides that.
   Answers {:status :ok} or {:status :invalid :errors {field [msg ..]}}."
  [{:keys [resolution introduced-at prevented-by reason ref branch duplicate-of]}]
  (let [fixed?      (= :fixed resolution)
        none?       (or (= :none prevented-by) (= "none" prevented-by))
        errors
        (cond-> {}
          (not (some #{resolution} resolutions))
          (assoc :resolution ["must be fixed, wontfix or duplicate"])

          (and fixed? (not (some #{introduced-at} introduced-at-layers)))
          (assoc :introduced-at
                 [(str "required for fixed resolution: one of "
                       (str/join ", " (map name introduced-at-layers)))])

          (and fixed? (or (nil? prevented-by)
                          (and (string? prevented-by) (str/blank? prevented-by))))
          (assoc :prevented-by
                 ["required for fixed resolution: the id of the declaration that makes the defect impossible (law, guard, type, flow label, test), or none with a reason"])

          (and fixed? none? (str/blank? (some-> reason str)))
          (assoc :reason ["required when prevented-by is none: say why no declaration prevents it"])

          (and (= :duplicate resolution) (str/blank? (some-> duplicate-of str)))
          (assoc :duplicate-of ["required for duplicate resolution"])

          (and (some? ref) (str/blank? (str ref)))
          (assoc :ref ["must be non-empty when supplied"])

          (and fixed? (str/blank? (some-> ref str)))
          (assoc :ref ["required for fixed resolution: the fixing commit sha or pull request"])

          (and (some? branch) (str/blank? (str branch)))
          (assoc :branch ["must be non-empty when supplied"])

          (and fixed? (str/blank? (some-> branch str)))
          (assoc :branch ["required for fixed resolution: the branch the fix is on, e.g. staging or main"]))]
    (if (seq errors)
      {:status :invalid :errors errors}
      {:status :ok})))

(defn resolve-tags
  "Pure open -> resolved/<resolution> transition. Invalid (with errors) when
   `resolve-check` refuses or the finding is not open; otherwise
   {:status :resolved :tags ..}."
  [tags {:keys [resolution introduced-at prevented-by reason ref branch duplicate-of] :as req}]
  (let [checked (resolve-check req)
        status  (tag-value tags :status)]
    (cond
      (= :invalid (:status checked)) checked

      (not= "open" status)
      {:status :invalid :errors {:status ["finding must be open to resolve"]}}

      :else
      {:status :resolved
       :tags (cond-> (set-tag (vec tags) :status (str "resolved/" (name resolution)))
               introduced-at (conj (tag :introduced-at introduced-at))
               prevented-by  (conj (tag :prevented-by (if (keyword? prevented-by) (name prevented-by) prevented-by)))
               ref           (conj (tag :ref ref))
               branch        (conj (tag :branch branch))
               (= :duplicate resolution) (conj (tag :duplicate-of duplicate-of))
               (and reason (not (str/blank? (str reason))))
               (conj (str "finding-resolution-note:" reason)))})))

;; =============================================================================
;; Content and card
;; =============================================================================

(defn subject-text [finding] (canon (:finding/subject finding)))

(defn reason-text [{:finding/keys [reason]}]
  (if reason (canon reason) "unspecified"))

(defn card-title
  "[FINDING] <subject>: <reason>"
  [finding]
  (str "[FINDING] " (subject-text finding) ": " (reason-text finding)))

(defn render-content
  "The human-readable account of FINDING. Never parsed back."
  [{:finding/keys [source kind detected-at run service layer check-id evidence-ids
                   artifacts replay] :as finding}]
  (str/join
   "\n"
   (cond-> [(str "finding: " (subject-text finding) " (" (name kind) ", " (name source) ")")
            ""
            (str "Service: " service)
            (str "Reason: " (reason-text finding))
            (str "Detected at: " (name detected-at) (when layer (str ", layer " (name layer))))
            (str "First run: " run)]
     check-id          (conj (str "Check: " (pr-str check-id)))
     (seq evidence-ids) (conj (str "Evidence: " (pr-str evidence-ids)))
     (seq artifacts)   (conj (str "Artifacts: " (pr-str artifacts)))
     replay            (conj (str "Replay: store " (:store replay) " run " (:run replay))))))

(defn owner-of
  "The project a finding's entry is scoped to, the way friction routes a
   report to the repository that owns the fix: an explicit OWNER wins, else
   the service under test."
  [{:finding/keys [service]} owner]
  (or (when-not (str/blank? (some-> owner str)) (str/trim (str owner)))
      (when-not (str/blank? (some-> service str)) (str/trim service))))

(defn finding->entry
  "The memory entry a fresh FINDING is written as. Its :project-id is
   `owner-of` (OPTS :project-id as the explicit owner)."
  [finding opts]
  (cond-> {:type entry-type
           :content (render-content finding)
           :tags (finding->tags finding)
           :duration "medium"}
    (owner-of finding (:project-id opts)) (assoc :project-id (owner-of finding (:project-id opts)))))

(defn card-request
  "The kanban card a first sighting of FINDING opens."
  [{:finding/keys [run kind replay card] :as finding} opts]
  (cond-> {:title (card-title finding)
           :description (str (render-content finding)
                             (when card (str "\nIntent card: " card)))
           :priority (if (= :blocking kind) "high" "medium")
           :tags (cond-> ["finding" (tag :fp (fingerprint finding)) (tag :run run)]
                   replay (conj (str "replay:" (:run replay))))}
    (:directory opts) (assoc :directory (:directory opts))))

(defn sighting-line
  "The one line a later sighting appends to the card."
  [{:finding/keys [run source replay]} n]
  (str "Sighted again (#" n "): run " run ", source " (name source)
       (when replay (str ", replay " (:run replay)))))

;; =============================================================================
;; Reading back
;; =============================================================================

(defn entry->summary
  "Summary of a stored finding ENTRY, read from its tags."
  [{:keys [id tags]}]
  (let [tags (mapv str tags)]
    {:id          (str id)
     :fingerprint (tag-value tags :fp)
     :count       (sighting-count tags)
     :status      (or (tag-value tags :status) "open")
     :source      (some-> (tag-value tags :source) keyword)
     :kind        (some-> (tag-value tags :kind) keyword)
     :layer       (some-> (tag-value tags :layer) keyword)
     :detected-at (some-> (tag-value tags :detected-at) keyword)
     :introduced-at (some-> (tag-value tags :introduced-at) keyword)
     :card        (tag-value tags :card)
     :runs        (vec (tag-values tags :run))
     :regressions (regression-count tags)}))

(defn rank-summaries
  "SUMMARIES most-sighted first, then by layer name for a stable order."
  [summaries]
  (sort-by (juxt (comp - :count) #(some-> (:layer %) name str) :id) summaries))

(defn pair-counts
  "Count of SUMMARIES per [introduced-at detected-at] pair."
  [summaries]
  (frequencies (map (juxt :introduced-at :detected-at) summaries)))

(defn summary-line
  [{:keys [id fingerprint count layer kind card]}]
  (str fingerprint " [" (some-> kind name) (when layer (str "/" (name layer))) "] x" count
       (when card (str " card " card)) " " id))
