;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.basic-tools.compression
  "Pure token compression functions for smart tools.

   Ports rtk (Rust Token Killer) filtering strategies to Clojure,
   extended with Clojure-specific intelligence.

   Three filter levels:
     :none       — pass-through (identity)
     :minimal    — strip comments, normalize blanks, keep doc-comments
     :aggressive — keep signatures + imports + constants, elide bodies

   Plus smart-truncate for hard line-budget enforcement.

   All functions are pure: (String, opts) → String. No IO."
  (:require [clojure.string :as str]
            [malli.core :as m]))

;; =============================================================================
;; T1.1 — Language Detection
;; =============================================================================

(def ^:private extension->language
  {"clj"  :clojure  "cljs" :clojure  "cljc" :clojure  "edn" :clojure
   "rs"   :rust     "py"   :python   "pyw"  :python
   "js"   :javascript "mjs" :javascript "cjs" :javascript
   "ts"   :typescript "tsx" :typescript
   "go"   :go       "java" :java
   "c"    :c        "h"    :c
   "cpp"  :cpp      "cc"   :cpp  "cxx" :cpp  "hpp" :cpp
   "rb"   :ruby     "sh"   :shell "bash" :shell "zsh" :shell
   "lua"  :lua      "el"   :elisp "ex" :elixir "exs" :elixir})

(defn detect-language
  "Detect language from file path extension. Pure."
  [file-path]
  (let [ext (some-> file-path
                    (str/split #"\.")
                    last
                    str/lower-case)]
    (get extension->language ext :unknown)))

;; =============================================================================
;; T1.2 — Comment Patterns Registry (data, not code)
;; =============================================================================

(def ^:private comment-patterns
  "Language → comment syntax. Data-driven, no conditionals needed."
  {:clojure    {:line ";"   :doc-line ";;;" :block-start nil       :block-end nil
                :reader-discard "#_"  :rich-comment "(comment"}
   :rust       {:line "//"  :doc-line "///" :block-start "/*"      :block-end "*/"}
   :python     {:line "#"   :doc-line nil   :block-start "\"\"\""  :block-end "\"\"\""}
   :javascript {:line "//"  :doc-line nil   :block-start "/*"      :block-end "*/"}
   :typescript {:line "//"  :doc-line nil   :block-start "/*"      :block-end "*/"}
   :go         {:line "//"  :doc-line nil   :block-start "/*"      :block-end "*/"}
   :java       {:line "//"  :doc-line nil   :block-start "/*"      :block-end "*/"
                :doc-block-start "/**"}
   :c          {:line "//"  :doc-line nil   :block-start "/*"      :block-end "*/"}
   :cpp        {:line "//"  :doc-line nil   :block-start "/*"      :block-end "*/"}
   :ruby       {:line "#"   :doc-line nil   :block-start "=begin"  :block-end "=end"}
   :shell      {:line "#"   :doc-line nil   :block-start nil       :block-end nil}
   :lua        {:line "--"  :doc-line nil   :block-start "--[["    :block-end "]]"}
   :elisp      {:line ";"   :doc-line ";;"  :block-start nil       :block-end nil}
   :elixir     {:line "#"   :doc-line nil   :block-start nil       :block-end nil}
   :unknown    {:line nil   :doc-line nil   :block-start nil       :block-end nil}})

;; =============================================================================
;; T1.3 — Minimal Filter
;; =============================================================================

(defn- minimal-filter-step
  "Reduce step for minimal filtering. Accumulator tracks state."
  [patterns {:keys [in-block? in-rich-comment? rich-depth] :as acc} current-line]
  (let [trimmed       (str/trim current-line)
        comment-start (:line patterns)
        doc-start     (:doc-line patterns)
        block-start   (:block-start patterns)
        block-end     (:block-end patterns)
        is-clojure?   (= :clojure (:lang acc))]

    (cond
      ;; === Clojure: (comment ...) rich comment block ===
      ;; Strip in minimal mode (these are dev scratch, not documentation)
      (and is-clojure? (not in-rich-comment?)
           (str/starts-with? trimmed "(comment"))
      (let [opens  (count (filter #(= \( %) trimmed))
            closes (count (filter #(= \) %) trimmed))
            depth  (- opens closes)]
        (if (<= depth 0)
          acc  ; single-line (comment ...) — skip entirely
          (assoc acc :in-rich-comment? true :rich-depth depth)))

      ;; Inside (comment ...) block — track paren depth
      in-rich-comment?
      (let [opens  (count (filter #(= \( %) trimmed))
            closes (count (filter #(= \) %) trimmed))
            new-depth (+ rich-depth opens (- closes))]
        (if (<= new-depth 0)
          (assoc acc :in-rich-comment? false :rich-depth 0)
          (assoc acc :rich-depth new-depth)))

      ;; === Clojure: #_ reader discard ===
      (and is-clojure? (str/starts-with? trimmed "#_"))
      acc  ; skip reader-discarded forms (single-line only for now)

      ;; === Generic: Block comment tracking — enter ===
      (and (not in-block?) block-start
           (str/includes? trimmed block-start)
           (not (and (:doc-block-start patterns)
                     (str/starts-with? trimmed (:doc-block-start patterns)))))
      (let [after-start (subs trimmed (+ (str/index-of trimmed block-start)
                                         (count block-start)))
            exits-same-line? (and block-end (str/includes? after-start block-end))]
        (assoc acc :in-block? (not exits-same-line?)))

      ;; Block comment tracking — exit
      in-block?
      (if (and block-end (str/includes? trimmed block-end))
        (assoc acc :in-block? false)
        acc)

      ;; Python docstrings — toggle and keep
      (and (= :python (:lang acc))
           (str/starts-with? trimmed "\"\"\""))
      (-> acc
          (update :lines conj current-line)
          (update :in-docstring? not))

      ;; Inside docstring — keep
      (:in-docstring? acc)
      (update acc :lines conj current-line)

      ;; Single-line comment
      (and comment-start (str/starts-with? trimmed comment-start))
      (if (and doc-start (str/starts-with? trimmed doc-start))
        ;; Keep doc comments (;;; in Clojure, /// in Rust)
        (update acc :lines conj current-line)
        ;; Skip regular comments
        acc)

      ;; Empty line — keep (normalize later)
      (str/blank? trimmed)
      (update acc :lines conj "")

      ;; Everything else — keep
      :else
      (update acc :lines conj current-line))))

(defn minimal-filter
  "Strip comments, normalize blanks. Keep doc-comments and code.
   Pure: String → String."
  [content lang]
  (let [patterns (merge (get comment-patterns lang
                             (get comment-patterns :unknown))
                        {:lang lang})
        lines    (str/split-lines content)
        result   (reduce (partial minimal-filter-step patterns)
                         {:lines [] :in-block? false :in-docstring? false
                          :in-rich-comment? false :rich-depth 0 :lang lang}
                         lines)
        joined   (str/join "\n" (:lines result))]
    ;; Normalize 3+ consecutive blank lines → 2
    (-> joined
        (str/replace #"\n{3,}" "\n\n")
        str/trim)))

;; =============================================================================
;; T1.4 — Aggressive Filter
;; =============================================================================

(def ^:private import-pattern
  #"^[\(]?(use |import |from |require[\s(]|#include |:require|:import|ns |declare )")

(def ^:private signature-pattern
  "Matches function/type signatures across languages.
   Handles both C-like (fn foo) and Clojure-like ((defn foo) forms."
  #"^[\(]?(pub\s+)?(async\s+)?(fn |def |defn-?\s|defn\s|defmacro |defprotocol |defrecord |defmulti |defmethod |deftype |defonce |definterface |function |func |class |struct |enum |trait |interface |type )\s*\w+")

(def ^:private constant-pattern
  #"^(const |static |let |pub const |pub static |def |defonce )")

(def ^:private spec-pattern
  "Matches spec contract forms — structural, always keep in aggressive mode."
  #"^[\(]?(clojure\.spec\.alpha/|s/)(def|fdef|keys|or|and|cat|alt|coll-of|map-of)\s")

(defn- paren-depth
  "Count net paren+brace+bracket depth change in a line."
  [s]
  (let [opens  (count (filter #{\( \{ \[} s))
        closes (count (filter #{\) \} \]} s))]
    (- opens closes)))

(def ^:private meta-line-pattern
  "Matches standalone metadata lines: ^:keyword or ^{...}"
  #"^\^[:{]")

(def ^:private arity-start-pattern
  "Matches multi-arity entry points inside defn: ([args...]"
  #"^\s*\(\[")

(defn- emit-pending-meta
  "If there's buffered metadata, emit it before the current line."
  [acc]
  (if-let [meta-line (:pending-meta acc)]
    (-> acc
        (update :lines conj meta-line)
        (dissoc :pending-meta))
    acc))

(defn- detect-body-form
  "Classify which form type we're entering body-tracking for."
  [trimmed]
  (cond
    (re-find #"^\(?(defrecord |deftype )" trimmed) :record
    (re-find #"^\(?(defn-?\s|defn\s|defmacro )" trimmed) :defn
    :else :generic))

(defn- aggressive-filter-step
  "Reduce step for aggressive filtering. Works on minimally-filtered input.
   When is-clojure? is true, applies Clojure-specific structural preservation:
   - defprotocol: keep all inner method declarations
   - defrecord/deftype: keep field vector (first body line)
   - defn multi-arity: keep arity arglist lines
   - spec forms: always keep
   - metadata: carry through to next kept line"
  [is-clojure? {:keys [in-body? depth in-ns? in-protocol? body-form
                       body-first-line? _pending-meta] :as acc}
   current-line]
  (let [trimmed (str/trim current-line)]
    (cond
      ;; === Metadata carry-through (Clojure only) ===
      ;; Buffer ^:keyword / ^{...} lines, emit with next kept signature
      (and is-clojure? (not in-body?) (not in-ns?) (not in-protocol?)
           (re-find meta-line-pattern trimmed))
      (assoc acc :pending-meta current-line)

      ;; === ns form — keep entirely (track paren depth) ===
      (and (not in-ns?) (not in-body?) (not in-protocol?)
           (str/starts-with? trimmed "(ns "))
      (let [d (paren-depth trimmed)]
        (-> acc
            emit-pending-meta
            (update :lines conj current-line)
            (assoc :in-ns? (pos? d) :depth d)))

      in-ns?
      (let [new-depth (+ depth (paren-depth trimmed))]
        (-> acc
            (update :lines conj current-line)
            (assoc :in-ns? (pos? new-depth) :depth new-depth)))

      ;; === defprotocol — keep ALL inner lines (declarations, not impl) ===
      (and is-clojure? (not in-body?) (not in-protocol?)
           (re-find #"^\(defprotocol\s" trimmed))
      (let [d (paren-depth trimmed)]
        (if (<= d 0)
          ;; Single-line protocol (unlikely but handle)
          (-> acc
              emit-pending-meta
              (update :lines conj current-line))
          (-> acc
              emit-pending-meta
              (update :lines conj current-line)
              (assoc :in-protocol? true :depth d))))

      in-protocol?
      (let [new-depth (+ depth (paren-depth trimmed))
            acc'      (update acc :lines conj current-line)]
        (if (<= new-depth 0)
          (assoc acc' :in-protocol? false :depth 0)
          (assoc acc' :depth new-depth)))

      ;; === Spec forms (Clojure) — always keep ===
      (and is-clojure? (not in-body?)
           (re-find spec-pattern trimmed))
      (let [d (paren-depth trimmed)]
        (if (<= d 0)
          ;; Single-line spec — keep entirely
          (-> acc emit-pending-meta (update :lines conj current-line))
          ;; Multi-line spec — keep signature, elide body
          (-> acc
              emit-pending-meta
              (update :lines conj current-line)
              (assoc :in-body? true :depth d :body-form :generic))))

      ;; === Imports (non-ns) — keep ===
      (and (not in-body?) (re-find import-pattern trimmed))
      (-> acc emit-pending-meta (update :lines conj current-line))

      ;; === Signature — keep, start body tracking ===
      (and (not in-body?) (re-find signature-pattern trimmed))
      (let [d    (paren-depth trimmed)
            form (if is-clojure? (detect-body-form trimmed) :generic)]
        (if (<= d 0)
          ;; Single-line form — keep, no body
          (-> acc emit-pending-meta (update :lines conj current-line))
          ;; Multi-line — keep signature, enter body tracking
          (-> acc
              emit-pending-meta
              (update :lines conj current-line)
              (assoc :in-body? true :depth d :body-form form
                     :body-first-line? (= form :record)))))

      ;; === Inside body — Clojure-aware depth tracking ===
      in-body?
      (let [new-depth (+ depth (paren-depth trimmed))]
        (cond
          ;; Body closed
          (<= new-depth 0)
          (-> acc
              (update :lines conj "    ; ... implementation")
              (assoc :in-body? false :depth 0 :body-form nil
                     :body-first-line? false))

          ;; defrecord/deftype: keep first body line (field vector)
          body-first-line?
          (-> acc
              (update :lines conj current-line)
              (assoc :depth new-depth :body-first-line? false))

          ;; Multi-arity defn: keep arity entry points ([args...]
          (and is-clojure? (= body-form :defn)
               (re-find arity-start-pattern trimmed))
          (-> acc
              (update :lines conj current-line)
              (assoc :depth new-depth))

          ;; Otherwise — elide
          :else
          (assoc acc :depth new-depth)))

      ;; === Constants (outside body) — keep ===
      (re-find constant-pattern trimmed)
      (-> acc emit-pending-meta (update :lines conj current-line))

      ;; Everything else — skip (drop any pending-meta for non-kept lines)
      :else
      acc)))

(defn aggressive-filter
  "Keep signatures + imports + constants. Elide function bodies.
   Applies minimal filter first, then strips further.
   For Clojure: preserves protocol declarations, field vectors,
   multi-arity signatures, spec forms, and metadata. Pure."
  [content lang]
  (let [minimal     (minimal-filter content lang)
        lines       (str/split-lines minimal)
        is-clojure? (= lang :clojure)
        result      (reduce (partial aggressive-filter-step is-clojure?)
                            {:lines [] :in-body? false :in-ns? false :depth 0
                             :in-protocol? false :body-form nil
                             :body-first-line? false :pending-meta nil}
                            lines)]
    (-> (str/join "\n" (:lines result))
        (str/replace #"\n{3,}" "\n\n")
        str/trim)))

;; =============================================================================
;; T1.5 — Smart Truncate
;; =============================================================================

(defn- important-line?
  "Predicate: is this line structurally important?"
  [trimmed]
  (boolean
   (or (re-find signature-pattern trimmed)
       (re-find import-pattern trimmed)
       (str/starts-with? trimmed "pub ")
       (str/starts-with? trimmed "export ")
       (#{"{" "}" ")" "]"} trimmed))))

(defn smart-truncate
  "Priority-based truncation to max-lines. Keeps head + important lines.
   Inserts omission markers. Pure."
  [content max-lines]
  (let [lines (str/split-lines content)]
    (if (<= (count lines) max-lines)
      content
      (let [head-budget (quot max-lines 2)
            head-lines  (take head-budget lines)
            rest-lines  (drop head-budget lines)
            ;; From remainder, keep only important lines
            important   (->> rest-lines
                             (keep-indexed
                              (fn [i line]
                                (when (important-line? (str/trim line))
                                  {:idx (+ head-budget i) :line line})))
                             (take (- max-lines head-budget 1)))
            tail-budget (- max-lines (count head-lines) 1)
            kept-important (take tail-budget important)
            skipped     (- (count lines) (+ (count head-lines) (count kept-important)))]
        (str/join "\n"
                  (concat head-lines
                          [(str "    ; ... " skipped " lines omitted")]
                          (map :line kept-important)
                          [(str "; ... total: " (count lines) " lines")]))))))

;; =============================================================================
;; T1.6 — Pipeline Composer
;; =============================================================================

(defn compress
  "Main entry point. Apply compression to content.

   Options:
     :file-path  — for language detection (optional if :lang given)
     :lang       — override language keyword
     :level      — :none, :minimal, :aggressive (default :minimal)
     :max-lines  — optional hard line budget (applies smart-truncate after filtering)

   Pure: (String, map) → String"
  [content {:keys [file-path lang level max-lines]}]
  (let [lang    (or lang (when file-path (detect-language file-path)) :unknown)
        level   (or level :minimal)
        filtered (case level
                   :none       content
                   :minimal    (minimal-filter content lang)
                   :aggressive (aggressive-filter content lang)
                   ;; default
                   (minimal-filter content lang))]
    (if max-lines
      (smart-truncate filtered max-lines)
      filtered)))

(defn auto-compress
  "Budget-aware compression. Escalates filter level based on content size.

   Thresholds (configurable):
     < 200 lines  → :none
     200-1000      → :minimal
     > 1000        → :aggressive

   Pure: (String, map) → String"
  [content opts]
  (let [line-count (count (str/split-lines content))
        level      (cond
                     (< line-count 200)  :none
                     (< line-count 1000) :minimal
                     :else               :aggressive)]
    (compress content (assoc opts :level level))))

(def Language
  "Language keyword detect-language answers."
  [:enum :clojure :rust :python :javascript :typescript :go :java :c :cpp
   :ruby :shell :lua :elisp :elixir :unknown])

(m/=> detect-language [:=> [:cat [:maybe :string]] Language])

(m/=> minimal-filter [:=> [:cat :string [:maybe :keyword]] :string])

(m/=> aggressive-filter [:=> [:cat :string [:maybe :keyword]] :string])

(m/=> smart-truncate [:=> [:cat :string :int] :string])

(def ^:private CompressOpts
  [:maybe [:map [:file-path {:optional true} [:maybe :string]]
           [:lang {:optional true} [:maybe :keyword]]
           [:level {:optional true} [:maybe :keyword]]
           [:max-lines {:optional true} [:maybe [:int {:min 1}]]]]])

(m/=> compress [:=> [:cat :string CompressOpts] :string])

(m/=> auto-compress [:=> [:cat :string CompressOpts] :string])
