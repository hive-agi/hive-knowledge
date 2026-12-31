;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.activation.engine-test
  "ActivationRule as data, and the damping that stops activation locking on.

   Contract under test: the engine answers `{:pins #{id}}` for a tool call, and
   every failure path — no store, no rules, a dry goal, a rule on cooldown —
   answers `{}` rather than throwing."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-knowledge.activation.addon :as addon]
            [hive-knowledge.activation.defaults :as defaults]
            [hive-knowledge.activation.engine :as engine]
            [hive-knowledge.activation.registry :as reg]
            [hive-knowledge.activation.rule :as rule]
            [hive-knowledge.memory.kgmem :as kgmem]
            [hive-spi.memory.ports :as ports]
            [hive-spi.memory.registry :as mp]))

;; =============================================================================
;; Store stub — the PORT, never a backend. `query-entries` honours :tags AND
;; :type with :limit; that is the whole contract `seed-ids` leans on.
;; =============================================================================

(defrecord TagQueryStore [entries]
  ports/IMemoryStore
  (connect! [_ _] nil)
  (disconnect! [_] nil)
  (connected? [_] true)
  (health-check [_] {:healthy? true})
  (add-entry! [_ _] nil)
  (get-entry [_ id] (first (filter #(= id (:id %)) entries)))
  (update-entry! [_ _ _] nil)
  (delete-entry! [_ _] nil)
  (query-entries [_ {:keys [tags type limit]}]
    (let [want (set (map str (or tags [])))
          hits (filterv (fn [e]
                          (and (every? (into #{} (map str) (:tags e)) want)
                               (or (nil? type) (= (str type) (str (:type e))))))
                        entries)]
      (if limit (vec (take limit hits)) hits)))
  (search-similar [_ _ _] [])
  (supports-semantic-search? [_] false)
  (cleanup-expired! [_] 0)
  (entries-expiring-soon [_ _ _] [])
  (find-duplicate [_ _ _ _] nil)
  (store-status [_] {:type :test-stub})
  (reset-store! [_] nil))

(def ^:private corpus
  [{:id "m1" :type "convention" :tags ["carto-manual" "carto"]}
   {:id "m2" :type "convention" :tags ["carto-manual"]}
   {:id "m3" :type "convention" :tags ["carto-manual"]}
   {:id "m4" :type "axiom" :tags ["testing"]}
   {:id "m5" :type "note" :tags ["unrelated"]}])

(defn- with-store [store thunk]
  (let [prior (when (mp/store-set?) (mp/get-store))]
    (try
      (mp/set-store! store)
      (thunk)
      (finally (if prior (mp/set-store! prior) (mp/reset-registry!))))))

(use-fixtures :each (fn [t] (reg/clear!) (engine/reset-state!) (t)
                     (reg/clear!) (engine/reset-state!)))

;; =============================================================================
;; rule/matches? — pure condition evaluation
;; =============================================================================

(deftest extension-key-matches-the-host-contract
  (testing "the addon writes the host's key as a literal — this is the only
            thing pinning the two sides together, since an addon may not
            compile-depend on hive-mcp internals"
    (is (= :memory/activation addon/extension-key))))

(deftest provider-never-throws
  (testing "the registered provider answers {} instead of propagating"
    (is (= {} (addon/provider {:tool-name "code" :cues #{} :caller-id "c-none"})))))

(deftest matches-reads-tool-and-cues
  (let [r (rule/rule {:id :x :when {:tool #{"code"} :cues #{"carto"}}})]
    (testing "both the tool and at least one cue must hit"
      (is (rule/matches? r {:tool-name "code" :cues #{"carto" "read-form"}}))
      (is (not (rule/matches? r {:tool-name "fs" :cues #{"carto"}})))
      (is (not (rule/matches? r {:tool-name "code" :cues #{"unrelated"}}))))))

(deftest matches-treats-an-absent-key-as-any
  (testing "an empty condition matches every context"
    (is (rule/matches? (rule/rule {:id :x}) {:tool-name "anything" :cues #{}})))
  (testing "a cue-only rule ignores the tool"
    (let [r (rule/rule {:id :x :when {:cues #{"test"}}})]
      (is (rule/matches? r {:tool-name "bash" :cues #{"test"}}))
      (is (rule/matches? r {:tool-name "code" :cues #{"test"}})))))

(deftest matches-cues-all-demands-every-token
  (let [r (rule/rule {:id :x :when {:cues-all #{"a" "b"}}})]
    (is (rule/matches? r {:cues #{"a" "b" "c"}}))
    (is (not (rule/matches? r {:cues #{"a"}})))))

;; =============================================================================
;; registry — OCP: a rule is a datum
;; =============================================================================

(deftest registry-is-keyed-by-id-and-deterministic
  (reg/register! {:id :b :when {} :then {}})
  (reg/register! {:id :a :when {} :then {}})
  (testing "ordered by :id so activation is reproducible"
    (is (= [:a :b] (mapv :id (reg/rules)))))
  (testing "re-registering the same id replaces, never duplicates"
    (reg/register! {:id :a :when {} :then {} :cooldown 99})
    (is (= 2 (count (reg/rules))))
    (is (= 99 (rule/cooldown (first (reg/rules))))))
  (testing "a rule without a keyword id is refused"
    (is (thrown? clojure.lang.ExceptionInfo (reg/register! {:when {} :then {}})))))

(deftest defaults-install-cleanly
  (let [n (defaults/install!)]
    (is (= (count defaults/default-rules) n))
    (is (every? rule/activation-rule? (reg/rules)))
    (testing "installing twice does not duplicate"
      (defaults/install!)
      (is (= n (count (reg/rules)))))))

;; =============================================================================
;; activate — pins, and the damping around them
;; =============================================================================

(deftest activate-pins-the-rule-goal
  (with-store (->TagQueryStore corpus)
    (fn []
      (reg/register! {:id :carto
                      :when {:tool #{"code"} :cues #{"carto"}}
                      :then {:goal {:tags ["carto-manual"]} :cap 2}})
      (let [{:keys [pins]} (engine/activate {:tool-name "code" :cues #{"carto"}
                                             :caller-id "c1"})]
        (testing "ids come from the goal's tag query, capped by :cap"
          (is (= 2 (count pins)))
          (is (every? #{"m1" "m2" "m3"} pins)))))))

(deftest activate-answers-empty-when-nothing-applies
  (with-store (->TagQueryStore corpus)
    (fn []
      (testing "no rules registered"
        (is (= {} (engine/activate {:tool-name "code" :cues #{"carto"} :caller-id "c1"}))))

      (testing "a rule whose condition does not hold"
        (reg/register! {:id :carto :when {:cues #{"carto"}}
                        :then {:goal {:tags ["carto-manual"]}}})
        (is (= {} (engine/activate {:tool-name "code" :cues #{"nope"} :caller-id "c2"}))))

      (testing "a rule whose goal matches nothing in the store"
        (reg/clear!)
        (reg/register! {:id :dry :when {} :then {:goal {:tags ["no-such-tag"]}}})
        (is (= {} (engine/activate {:tool-name "code" :cues #{} :caller-id "c3"})))))))

(deftest activate-degrades-without-a-store
  (let [prior (when (mp/store-set?) (mp/get-store))]
    (try
      (mp/reset-registry!)
      (reg/register! {:id :carto :when {} :then {:goal {:tags ["carto-manual"]}}})
      (is (= {} (engine/activate {:tool-name "code" :cues #{} :caller-id "c1"})))
      (finally (when prior (mp/set-store! prior))))))

(deftest cooldown-stops-a-rule-refiring
  (with-store (->TagQueryStore corpus)
    (fn []
      (reg/register! {:id :carto :when {} :cooldown 5
                      :then {:goal {:tags ["carto-manual"]} :cap 1}})
      (let [first-call (engine/activate {:cues #{} :caller-id "c1"})
            second-call (engine/activate {:cues #{} :caller-id "c1"})]
        (testing "the first call pins, the second is inside the cooldown window"
          (is (seq (:pins first-call)))
          (is (= {} second-call))))

      (testing "a different caller has its own cooldown clock"
        (is (seq (:pins (engine/activate {:cues #{} :caller-id "c2"}))))))))

(deftest an-id-is-never-pinned-twice-in-a-session
  (with-store (->TagQueryStore corpus)
    (fn []
      (reg/register! {:id :carto :when {} :cooldown 0
                      :then {:goal {:tags ["carto-manual"]} :cap 1}})
      (let [seen (->> (repeatedly 3 #(engine/activate {:cues #{} :caller-id "c1"}))
                      (mapcat :pins)
                      vec)]
        (testing "each firing pushes something the caller has not seen yet"
          (is (= (count seen) (count (distinct seen)))))))))

;; =============================================================================
;; S5 — the rule goal really is a logic-search spec, run over the KG window
;; =============================================================================

(def ^:private kg-double
  "Tags + edges mirroring `corpus`, plus a supersedes edge retiring m2."
  (kgmem/->InMemKGMem
   {"m1" #{"carto-manual" "carto"}
    "m2" #{"carto-manual"}
    "m3" #{"carto-manual"}
    "m4" #{"testing"}}
   {:out {"m3" [{:to "m2" :relation :supersedes}]}
    :in {"m2" [{:from "m3" :relation :supersedes}]}}
   {"m1" {:type :convention} "m2" {:type :convention}
    "m3" {:type :convention} "m4" {:type :axiom}}))

(deftest goal-runs-through-logic-search-and-drops-superseded-ids
  (with-store (->TagQueryStore corpus)
    (fn []
      (binding [kgmem/*kgmem* kg-double]
        (reg/register! {:id :carto :when {}
                        :then {:goal {:tags ["carto-manual"]} :cap 5}})
        (let [{:keys [pins]} (engine/activate {:cues #{} :caller-id "c1"})]
          (testing "the tag goal resolves through core.logic, not the raw seed query"
            (is (contains? pins "m1"))
            (is (contains? pins "m3")))
          (testing "negation-as-failure retires the superseded entry"
            (is (not (contains? pins "m2")))))))))

(deftest logic-search-failure-degrades-to-the-seed-set
  (with-store (->TagQueryStore corpus)
    (fn []
      (binding [kgmem/*kgmem* nil]
        (reg/register! {:id :carto :when {}
                        :then {:goal {:tags ["carto-manual"]} :cap 5}})
        (let [{:keys [pins]} (engine/activate {:cues #{} :caller-id "c1"})]
          (testing "no kgmem => the tag seeds still activate rather than nothing"
            (is (= #{"m1" "m2" "m3"} pins))))))))

(deftest session-pin-cap-bounds-the-total
  (with-store (->TagQueryStore corpus)
    (fn []
      (reg/register! {:id :carto :when {} :cooldown 0
                      :then {:goal {:tags ["carto-manual"]} :cap 5}})
      (dotimes [_ 10] (engine/activate {:cues #{} :caller-id "c1"}))
      (let [pinned (get-in @engine/state ["c1" :pinned])]
        (testing "never exceeds session-pin-cap, and stops once the corpus is dry"
          (is (<= (count pinned) engine/session-pin-cap))
          (is (= #{"m1" "m2" "m3"} pinned)))))))
