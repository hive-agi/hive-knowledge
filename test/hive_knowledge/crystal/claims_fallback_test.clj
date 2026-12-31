(ns hive-knowledge.crystal.claims-fallback-test
  "Claim extraction walks the shared synthesis provider chain: a dead first
   provider falls through to the next, and claims keep no backend of their own."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-knowledge.crystal.claims :as claims]))

(def ^:private claims-edn
  "[{:claim/type :decision :claim/title \"Use venice first\" :claim/section :key-decisions :claim/ref {:kind :nil} :claim/evidence \"x\" :claim/status-when-wrapped :unknown}]")

(defn- chain-deps
  "Deps whose chat port records every [provider model] backend it is asked
   to call in `seen`, answers HTTP `dead-status` for providers in `dead`, and
   `claims-edn` for the others."
  [seen models dead dead-status]
  {:models      models
   :backend-for identity
   :chat        (fn [backend _messages _tools]
                  (swap! seen conj backend)
                  (if (contains? dead (first backend))
                    (throw (ex-info "dead provider" {:status dead-status}))
                    {:type :text :content claims-edn}))})

(defn- scenario-deps
  [scenario]
  (case scenario
    :dead-first   (chain-deps (atom []) [[:venice "a"] [:venice "b"] [:kimi "c"]] #{:venice} 401)
    :all-healthy  (chain-deps (atom []) [[:venice "a"] [:kimi "c"]] #{} 401)
    :all-dead     (chain-deps (atom []) [[:venice "a"] [:kimi "c"]] #{:venice :kimi} 402)
    :no-backend   {:models [[:venice "a"]] :backend-for (constantly nil) :chat (fn [& _] nil)}))

(deftrifecta extract-claims-chain-law
  hive-knowledge.crystal.claims/extract-claims
  {:apply? true
   :golden-path "test/golden/crystal/extract-claims-chain.edn"
   :cases {:dead-first   ["wrap" "w1" (scenario-deps :dead-first)]
           :all-healthy  ["wrap" "w1" (scenario-deps :all-healthy)]
           :all-dead     ["wrap" "w1" (scenario-deps :all-dead)]
           :no-backend   ["wrap" "w1" (scenario-deps :no-backend)]}
   :gen (gen/tuple gen/string-alphanumeric
                   (gen/elements [nil "w1"])
                   (gen/elements [(scenario-deps :dead-first)
                                  (scenario-deps :all-healthy)
                                  (scenario-deps :all-dead)
                                  (scenario-deps :no-backend)]))
   :pred (fn [out] (and (vector? out) (every? map? out)))
   :mutations [["always-empty" (fn [_] [])]
               ["not-a-vector" (fn [_] nil)]]})

(deftest dead-first-provider-falls-through-to-next
  (let [seen (atom [])
        deps (chain-deps seen [[:venice "a"] [:venice "b"] [:kimi "c"]] #{:venice} 401)
        out  (claims/extract-claims "wrap" "w1" deps)]
    (is (= 1 (count out)))
    (is (= :decision (:claim/type (first out))))
    (is (= [[:venice "a"] [:kimi "c"]] @seen)
        "the dead provider is tried once; its remaining models are skipped")))

(deftest every-provider-dead-yields-empty
  (let [seen (atom [])
        deps (chain-deps seen [[:venice "a"] [:kimi "c"]] #{:venice :kimi} 402)]
    (is (= [] (claims/extract-claims "wrap" "w1" deps)))
    (is (= [[:venice "a"] [:kimi "c"]] @seen))))
