(ns hive-knowledge.activation.rule-contract-test
  "Schema-driven facets for `activation.rule`: construction fills the
   documented defaults, the accessors read them, `matches?` ANDs the
   condition entries."
  (:require [hive-knowledge.activation.rule :as rule]
            [hive-schemas.test :as hst]))

(def ^:private RuleIn
  [:map
   [:id [:enum :a :b]]
   [:when {:optional true} [:maybe [:map-of [:enum :tool :cues] [:set [:enum "x" "y"]]]]]
   [:then {:optional true} [:maybe [:map [:cap {:optional true} [:int {:min 0 :max 9}]]]]]
   [:cooldown {:optional true} [:maybe [:int {:min 0 :max 99}]]]])

(hst/deftrifecta-from-schema rule-law
  hive-knowledge.activation.rule/rule
  {:in          RuleIn
   :out         rule/Rule
   :rel         (fn [in out]
                  (and (= (:id in) (:id out))
                       (= (or (:when in) {}) (:when out))
                       (= (or (:then in) {}) (:then out))
                       (= (or (:cooldown in) rule/default-cooldown) (:cooldown out))))
   :golden-path "test/golden/activation/rule-build.edn"
   :num-tests   150})

(def ^:private ThenIn
  [:map [:then {:optional true}
         [:map [:cap {:optional true} [:int {:min 0 :max 9}]]
          [:lane {:optional true} [:enum :floor :pool]]]]])

(hst/deftrifecta-from-schema cap-law
  hive-knowledge.activation.rule/cap
  {:in          ThenIn
   :out         :int
   :rel         (fn [in out] (= out (get-in in [:then :cap] rule/default-cap)))
   :golden-path "test/golden/activation/rule-cap.edn"
   :num-tests   100})

(hst/deftrifecta-from-schema lane-law
  hive-knowledge.activation.rule/lane
  ;; :then always present and :lane drawn from three values, absent included,
  ;; so the seeded golden cases are not all the :floor default
  {:in          [:map [:then [:map [:lane {:optional true} [:enum :pool :floor :aux]]]]]
   :out         :keyword
   :rel         (fn [in out] (= out (get-in in [:then :lane] :floor)))
   :golden-path "test/golden/activation/rule-lane.edn"
   :num-tests   100})

(hst/deftrifecta-from-schema cooldown-law
  hive-knowledge.activation.rule/cooldown
  {:in          [:map [:cooldown {:optional true} [:int {:min 0 :max 99}]]]
   :out         :int
   :rel         (fn [in out] (= out (get in :cooldown rule/default-cooldown)))
   :golden-path "test/golden/activation/rule-cooldown.edn"
   :num-tests   100})

(def ^:private MatchIn
  [:cat
   [:map [:when [:map
                 [:tool {:optional true} [:set [:enum "code" "fs"]]]
                 [:cues {:optional true} [:set [:enum "a" "b"]]]]]]
   [:map [:tool-name [:enum "code" "fs"]] [:cues [:set [:enum "a" "b"]]]]])

(hst/deftrifecta-from-schema matches-law
  hive-knowledge.activation.rule/matches?
  {:in          MatchIn
   :out         :boolean
   ;; entries are ANDed; :tool wants the tool, :cues wants at least one cue
   :rel         (fn [[{{:keys [tool cues]} :when} ctx] out]
                  (= out (and (or (nil? tool) (contains? tool (:tool-name ctx)))
                              (or (nil? cues) (boolean (some cues (:cues ctx)))))))
   :golden-path "test/golden/activation/rule-matches.edn"
   :num-tests   200})
