(ns hive-knowledge.activation.fleet-contract-test
  "Schema-driven facets for the fleet derivation: tokenising a trigger,
   document frequency, the discrimination cut and the derived rules."
  (:require [clojure.string :as str]
            [hive-knowledge.activation.fleet :as fleet]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(def ^:private PhraseIn
  [:cat [:or [:enum "Crawl a website into hive" "property-based tests" "a b c" ""]
         [:string {:gen/max 40}]]])

(hst/deftrifecta-from-schema phrase-tokens-law
  hive-knowledge.activation.fleet/phrase-tokens
  {:in          PhraseIn
   :out         [:set :string]
   ;; every token is a plain lowercase word in the length window, and every
   ;; one occurs in the lowercased phrase
   :rel         (fn [[s] out]
                  (every? (fn [t] (and (<= fleet/min-token-chars (count t) fleet/max-token-chars)
                                       (= t (str/lower-case t))
                                       (str/includes? (str/lower-case s) t)))
                          out))
   :golden-path "test/golden/activation/fleet-phrase-tokens.edn"
   :num-tests   300})

(def ^:private TokensIn
  [:map-of [:enum "p1" "p2" "p3" "p4" "p5"] [:set [:enum "alpha" "beta" "gamma" "the"]]])

(hst/deftrifecta-from-schema document-frequency-law
  hive-knowledge.activation.fleet/document-frequency
  {:in          TokensIn
   :out         [:map-of :string pos-int?]
   :rel         (fn [in out]
                  (every? (fn [[t n]] (= n (count (filter #(contains? % t) (vals in))))) out))
   :golden-path "test/golden/activation/fleet-document-frequency.edn"
   :num-tests   200})

(hst/deftrifecta-from-schema discriminating-cues-law
  hive-knowledge.activation.fleet/discriminating-cues
  {:in          TokensIn
   :out         fleet/TokensByProject
   :rel         (fn [in out]
                  (let [df (fleet/document-frequency in)]
                    (and (= (set (keys in)) (set (keys out)))
                         (every? (fn [[p cues]]
                                   (and (every? (get in p) cues)
                                        (not-any? fleet/stop-words cues)
                                        (every? #(<= (df %) fleet/max-document-frequency) cues)
                                        (<= (count cues) fleet/max-cues-per-project)))
                                 out))))
   :golden-path "test/golden/activation/fleet-discriminating-cues.edn"
   :num-tests   200})

(deftest-golden routing->rules-golden
  "test/golden/activation/fleet-routing-rules.edn"
  {:rules  (fleet/routing->rules {"hive-crawl" {:when ["crawl a website into hive"]}
                                  "hive-test"  {:when ["property-based tests" "golden snapshot"]}
                                  "hive-empty" {:when []}
                                  "hive-stop"  {:when ["the and for"]}})
   :tokens (into (sorted-map)
                 (map (fn [[k v]] [k (vec (sort v))]))
                 (fleet/project-tokens {"a" {:when ["Alpha beta"]} "b" {}}))
   :absent (fleet/read-routing "/nonexistent/fleet-routing.edn")
   :install-absent (fleet/install! "/nonexistent/fleet-routing.edn")})
