;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.hivemind.digest-trifecta-test
  "Trifectas for the pure stage-1 fns of hive-knowledge.hivemind.digest:
   properties over the contract schemas, relations written from the
   docstrings, mutants from the output schemas."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-schemas.test :as hst]
            [hive-knowledge.hivemind.digest :as digest]))

(def ^:private AnyStr
  "Any value, printed to a string before generation reaches the subject:
   words/clip-words/error-line coerce with `str`, so the interesting domain
   is strings of arbitrary content."
  [string? {:gen/fmap pr-str}])

(hst/deftrifecta-from-schema settings-trifecta
  digest/settings
  {:in  [:cat :any]
   :out digest/StageOpts
   :rel (fn [_ {:keys [max-words error-chars timeout-ms]}]
          (and (pos-int? max-words) (pos-int? error-chars) (pos-int? timeout-ms)))
   :num-tests 100})

(hst/deftrifecta-from-schema clip-words-trifecta
  digest/clip-words
  ;; max-words may be negative: the subject clamps it to 0 and drops
  ;; everything instead of throwing on the subvec bound.
  {:in  [:cat :int AnyStr]
   :out [:map [:text :string] [:dropped int?]]
   :rel (fn [[max-words s] {:keys [text dropped]}]
          (let [limit (max 0 max-words)
                n (count (digest/words s))]
            (if (<= n limit)
              (and (= text (str s)) (zero? dropped))
              (and (pos? dropped)
                   (<= (count (digest/words text)) (inc limit))))))
   :num-tests 200})

(deftest clip-words-negative-max-words-test
  (testing "negative max-words never throws and drops everything"
    (is (= {:text " …" :dropped 3}
           (digest/clip-words -1 "hello world foo")))
    (is (= {:text " …" :dropped 3}
           (digest/clip-words -2 "hello world foo")))
    (is (= {:text " …" :dropped 3}
           (digest/clip-words -100 "hello world foo"))))
  (testing "zero max-words behaves the same"
    (is (= {:text " …" :dropped 3}
           (digest/clip-words 0 "hello world foo"))))
  (testing "negative max-words on an empty string stays verbatim"
    (is (= {:text "" :dropped 0}
           (digest/clip-words -5 ""))))
  (testing "positive max-words still clips normally"
    (is (= {:text "hello …" :dropped 2}
           (digest/clip-words 1 "hello world foo")))))

(hst/deftrifecta-from-schema error-line-trifecta
  digest/error-line
  ;; max-chars 0 is degenerate but total (cap-chars maxes at 1); keep >= 0.
  {:in  [:cat [:int {:gen/min 0}] AnyStr]
   :out :string
   :rel (fn [[max-chars _] out]
          (<= (count out) (max 1 max-chars)))
   :num-tests 200})

(hst/deftrifecta-from-schema needs-model?-trifecta
  digest/needs-model?
  {:in  [:cat :int :map]
   :out :boolean
   :rel (fn [[max-words row] out]
          (let [want (and (digest/terminal? row)
                          (not (digest/error? row))
                          (> (count (mapcat digest/words (digest/texts row)))
                             max-words))]
            (= (boolean want) out)))
   :num-tests 100})
