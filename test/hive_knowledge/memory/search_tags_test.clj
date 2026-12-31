(ns hive-knowledge.memory.search-tags-test
  "extract-search-tags: the query→candidate-tag convention (compound, phrase,
   acronym, significant-word) and its invariants (lowercase, distinct, ≤15)."
  (:require [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [hive-knowledge.memory.search-tags :as search-tags]
            [hive-test.trifecta :refer [deftrifecta]]))

(deftrifecta extract-search-tags-convention
  hive-knowledge.memory.search-tags/extract-search-tags
  {:golden-path "test/golden/memory/extract-search-tags.edn"
   :cases {:nil            nil
           :empty          ""
           :compound       "domain-driven-design"
           :phrase         "Stratified Design"
           :acronym        "SOLID and DDD"
           :stop-words     "the and of in"
           :mixed          "Functional Programming with FP and cppb"
           :punctuation    "onion, hexagonal; ports/adapters!"}
   :gen  (gen/one-of
          [gen/string-alphanumeric
           (gen/fmap (fn [ws] (str/join " " ws))
                     (gen/vector (gen/elements ["stratified" "design" "SOLID" "the"
                                                "domain-driven" "fp" "Onion" "kg"
                                                "abstraction-barrier" "and"])
                                 0 6))
           (gen/elements [nil "" "DDD" "a-b-c" "the and of"])])
   :pred (fn [out]
           (or (nil? out)
               (and (vector? out)
                    (<= (count out) 15)
                    (every? string? out)
                    (every? (fn [s] (= s (str/lower-case s))) out)
                    (= out (vec (distinct out))))))
   :num-tests 150
   :mutations [["identity"      (fn [x] x)]
               ["always-nil"    (fn [_] nil)]
               ["no-dedupe-cap" (fn [x]
                                  (some-> (search-tags/extract-search-tags x)
                                          (as-> v (vec (concat v v)))))]]})
