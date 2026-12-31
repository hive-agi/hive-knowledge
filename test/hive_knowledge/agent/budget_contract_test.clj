(ns hive-knowledge.agent.budget-contract-test
  "Schema-driven facets for `agent.budget`: the chars/4 estimate, the
   truncation, and priority allocation across sections and entries."
  (:require [hive-knowledge.agent.budget :as budget]
            [hive-schemas.test :as hst]))

(def ^:private Text [:maybe [:string {:gen/max 60}]])

(hst/deftrifecta-from-schema estimate-tokens-law
  hive-knowledge.agent.budget/estimate-tokens
  {:in          Text
   :out         [:int {:min 0}]
   :rel         (fn [s out] (= out (long (Math/ceil (/ (count (or s "")) 4.0)))))
   :golden-path "test/golden/agent/budget-estimate-tokens.edn"
   :num-tests   200})

(hst/deftrifecta-from-schema truncate-to-budget-law
  hive-knowledge.agent.budget/truncate-to-budget
  {:in          [:cat Text [:int {:min 0 :max 20}]]
   :out         budget/Truncated
   :rel         (fn [[s n] out]
                  (let [s (or s "")]
                    (if (<= (count s) (* 4 n))
                      (= out {:content s :tokens (budget/estimate-tokens s) :truncated? false})
                      (= out {:content (subs s 0 (* 4 n)) :tokens n :truncated? true}))))
   :golden-path "test/golden/agent/budget-truncate.edn"
   :num-tests   200})

(def ^:private LingIn
  [:map
   [:total-budget [:int {:min 0 :max 30}]]
   [:preset {:optional true} Text]
   [:axioms {:optional true} Text]
   [:context {:optional true} Text]
   [:history {:optional true} Text]])

(hst/deftrifecta-from-schema allocate-ling-context-law
  hive-knowledge.agent.budget/allocate-ling-context
  {:in          LingIn
   :out         budget/LingContextOut
   ;; each section is a prefix of its input, the spend never exceeds the
   ;; budget, and a later section is non-empty only if every earlier one
   ;; was kept whole
   :rel         (fn [in out]
                  (let [ks [:preset :axioms :context :history]
                        full (fn [k] (or (get in k) ""))]
                    (and (every? #(.startsWith ^String (full %) (get out %)) ks)
                         (<= (get-in out [:metadata :total-tokens]) (:total-budget in))
                         (every? (fn [[a b]] (or (empty? (get out b)) (= (get out a) (full a))))
                                 (partition 2 1 ks)))))
   :golden-path "test/golden/agent/budget-ling-context.edn"
   :num-tests   200})

(def ^:private Entries [:maybe [:vector {:gen/max 4} [:map [:content [:string {:gen/max 30}]]]]])

(hst/deftrifecta-from-schema allocate-unified-entries-law
  hive-knowledge.agent.budget/allocate-unified-entries
  {:in          [:map
                 [:total-budget [:int {:min 0 :max 25}]]
                 [:conventions {:optional true} Entries]
                 [:decisions {:optional true} Entries]
                 [:snippets {:optional true} Entries]
                 [:domain {:optional true} Entries]]
   :out         budget/UnifiedOut
   ;; each kept vector is a prefix of its input, never splitting an entry,
   ;; and the accounting adds up
   :rel         (fn [in out]
                  (let [ks [:conventions :decisions :snippets :domain]]
                    (and (every? #(= (get out %) (vec (take (count (get out %)) (get in %)))) ks)
                         (= (:budget-used out)
                            (reduce + (map #(budget/estimate-tokens (:content %)) (mapcat out ks))))
                         (= (+ (:budget-used out) (:budget-remaining out)) (:total-budget in))
                         (<= (:budget-used out) (:total-budget in)))))
   :golden-path "test/golden/agent/budget-unified-entries.edn"
   :num-tests   200})
