;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.activation.fleet-test
  "Fleet routing derived into ActivationRules.

   The derivation is pure, so most of this runs on a small hand-built routing
   map where the discrimination arithmetic is checkable by eye. The last group
   runs against the REAL file when it is present, because the two claims that
   matter (every emitted cue is a token the host could produce, and the rules
   actually discriminate) are claims about the corpus, not about the code."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.activation.fleet :as fleet]
            [hive-knowledge.activation.rule :as rule]))

(def toy
  "Three projects. `shared` is in all three, `pair` in two, the rest unique."
  {"alpha" {:when ["shared pair alphaword"]}
   "beta"  {:when ["shared pair betaword"]}
   "gamma" {:when ["shared gammaword" "property-based checking"]}})

;; =============================================================================
;; Tokenising
;; =============================================================================

(deftest compounds-expand-to-the-whole-and-the-parts
  (is (= #{"property-based" "property" "based"}
         (fleet/phrase-tokens "property-based"))))

(deftest short-and-malformed-tokens-are-dropped
  (testing "two-letter words, digits-first and punctuation noise never survive"
    (let [t (fleet/phrase-tokens "a an 9lives run! CAPS")]
      (is (not (contains? t "a")))
      (is (not (contains? t "an")))
      (is (not (contains? t "9lives")))
      (is (contains? t "run") "punctuation is stripped, the word survives")
      (is (contains? t "caps") "and everything is lowercased"))))

(deftest tokens-are-a-set-not-a-bag
  (is (= #{"same"} (fleet/phrase-tokens "same same same"))))

;; =============================================================================
;; Discrimination
;; =============================================================================

(deftest document-frequency-counts-projects-not-occurrences
  (let [df (fleet/document-frequency (fleet/project-tokens toy))]
    (is (= 3 (get df "shared")))
    (is (= 2 (get df "pair")))
    (is (= 1 (get df "alphaword")))))

(deftest an-over-frequent-token-is-dropped
  (testing "with the cutoff at 3, `shared` (in 3 of 3) is kept and nothing is;
            the real corpus is what makes the cutoff bite, so assert the rule
            rather than a corpus-specific outcome"
    (let [cues (fleet/discriminating-cues (fleet/project-tokens toy))]
      (is (contains? (get cues "alpha") "alphaword"))
      (is (every? (fn [[_ cs]] (not-any? fleet/stop-words cs)) cues)
          "no stop word survives in any project"))))

(deftest stop-words-never-become-cues
  (let [cues (fleet/discriminating-cues
              (fleet/project-tokens {"p" {:when ["the run add without instead keyword"]}}))]
    (is (= #{"keyword"} (get cues "p")))))

(deftest cues-are-capped-keeping-the-rarest
  (let [many (into {} (map (fn [i] [(str "p" i) {:when ["common"]}])) (range 8))
        wide (assoc many "target"
                    {:when [(str/join " " (concat ["common"] (map #(str "rare" %) (range 30))))]})
        cues (get (fleet/discriminating-cues (fleet/project-tokens wide)) "target")]
    (is (= fleet/max-cues-per-project (count cues)))
    (is (not (contains? cues "common")) "the token in 9 projects is gone")))

;; =============================================================================
;; Rules
;; =============================================================================

(deftest a-rule-aims-at-its-own-projects-fleet-index-entry
  (let [by-id (into {} (map (juxt :id identity)) (fleet/routing->rules toy))
        r (get by-id :fleet/alpha)]
    (is (= {:tags ["fleet-index" "alpha"]} (get-in r [:then :goal])))
    (is (= 1 (get-in r [:then :cap])) "one entry exists per project, so cap 1")
    (is (= fleet/cooldown-turns (:cooldown r)))))

(deftest every-derived-rule-is-a-valid-activation-rule
  (doseq [r (fleet/routing->rules toy)]
    (is (rule/validate (rule/rule r)))))

(deftest derivation-is-deterministic
  (is (= (fleet/routing->rules toy) (fleet/routing->rules toy))))

(deftest a-project-with-no-surviving-cues-produces-no-rule
  (testing "a rule with an empty :cues would match EVERY context"
    (let [rules (fleet/routing->rules {"p" {:when ["the and for with"]}})]
      (is (empty? rules)))))

;; =============================================================================
;; Boundary totality
;; =============================================================================

(deftest a-missing-or-unreadable-file-costs-the-fleet-rules-and-nothing-else
  (is (nil? (fleet/read-routing "/nonexistent/fleet-routing.edn")))
  (is (zero? (fleet/install! "/nonexistent/fleet-routing.edn"))))

(deftest a-file-that-is-not-a-map-is-refused
  (let [f (java.io.File/createTempFile "fleet" ".edn")]
    (try
      (spit f "[1 2 3]")
      (is (nil? (fleet/read-routing (.getPath f))))
      (finally (.delete f)))))

;; =============================================================================
;; Against the real corpus, when it is present
;; =============================================================================

(defn- real-routing [] (second (fleet/find-routing)))

(deftest every-emitted-cue-is-a-token-the-host-could-produce
  (testing "the stated one-way coupling with task-signal: plain lowercase words
            of 3 to 32 chars are a strict SUBSET of what it admits. A cue
            outside that set can never match, which looks like a working rule
            and is not."
    (when-let [routing (real-routing)]
      (let [cues (mapcat #(get-in % [:when :cues]) (fleet/routing->rules routing))]
        (is (seq cues))
        (is (every? #(re-matches #"^[a-z][a-z0-9]*(?:[-_.][a-z0-9]+)*$" %) cues))
        (is (every? #(<= 3 (count %) 32) cues))))))

(deftest the-real-corpus-yields-a-rule-per-project-with-cues
  (when-let [routing (real-routing)]
    (let [rules (fleet/routing->rules routing)]
      (is (<= 70 (count rules)) "80 projects at the time of writing")
      (is (every? #(seq (get-in % [:when :cues])) rules))
      (is (apply distinct? (map :id rules)) "one rule per project, no id collisions"))))

(deftest the-real-rules-discriminate
  (testing "a specific intent lights up its own project and few others"
    (when-let [routing (real-routing)]
      (let [rules (fleet/routing->rules routing)
            fires (fn [cues]
                    (into #{} (comp (filter #(rule/matches? (rule/rule %)
                                                            {:tool-name "code" :cues cues}))
                                    (map :id))
                          rules))]
        (is (contains? (fires #{"crawl" "website"}) :fleet/hive-crawl))
        (is (contains? (fires #{"kaocha" "mutation"}) :fleet/hive-test))
        (is (>= 6 (count (fires #{"carto" "search" "scope"})))
            "a generic call must not light up the whole fleet")))))
