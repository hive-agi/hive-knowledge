(ns hive-knowledge.memory.search-tags
  "Pure query→candidate-tag extraction. Factored out of memory.smart-search so
   both smart-search (enrichment stage) and logic-search (spec construction)
   depend on it downward — breaking the smart-search ↔ logic-search ns cycle."
  (:require [clojure.string :as str]
            [malli.core :as m]))

(def ^:private stop-words
  "Common words filtered from search queries."
  #{"the" "a" "an" "in" "on" "at" "to" "for" "of" "and" "or" "but" "is" "are"
    "was" "were" "be" "been" "being" "have" "has" "had" "do" "does" "did"
    "will" "would" "could" "should" "may" "might" "shall" "can"
    "this" "that" "these" "those" "it" "its" "they" "them" "their"
    "with" "from" "by" "as" "not" "no" "if" "then" "else" "when"
    "what" "which" "who" "how" "all" "each" "every" "any" "some"
    "into" "about" "up" "out" "also" "just" "more" "so" "than"
    "very" "too" "here" "there" "now" "new" "add" "use" "make"
    "get" "set" "need" "want" "find" "search" "look" "show" "list"
    "my" "our" "your" "me" "we" "you" "i"})

(defn extract-search-tags
  "Extract candidate tags from a search query.

   Analyzes text for:
   1. Hyphenated compounds (likely tag names): 'domain-driven-design', 'functional-programming'
   2. Adjacent-word compounds: 'Stratified Design' -> 'stratified-design'
   3. Significant words (>3 chars, non-stop): 'traversal', 'SOLID', 'DDD'
   4. Preserved acronyms/uppercase: 'DDD', 'SOLID', 'FP', 'CPPB'

   Returns vector of lowercase candidate tag strings (max 15)."
  [query]
  (when (and (string? query) (seq query))
    (let [acronyms  (->> (re-seq #"\b[A-Z]{2,6}\b" query)
                         (map str/lower-case))
          lower     (str/lower-case query)
          compounds (->> (re-seq #"[a-z][a-z0-9]*(?:-[a-z0-9]+)+" lower)
                         (remove #(contains? stop-words %)))
          words     (->> (str/split lower #"[^a-z0-9-]+")
                         (remove str/blank?)
                         (remove #(< (count %) 3))
                         (remove #(contains? stop-words %)))
          phrases   (->> (partition 2 1 words)
                         (map #(str/join "-" %)))]
      (->> (concat compounds phrases acronyms words)
           (distinct)
           (take 15)
           vec))))

(m/=> extract-search-tags
      [:=> [:cat :any]
       [:maybe [:vector {:max 15} string?]]])
