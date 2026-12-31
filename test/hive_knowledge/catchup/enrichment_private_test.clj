(ns hive-knowledge.catchup.enrichment-private-test
  "A PRIVATE catchup enrichment memoizes nothing and enqueues with :private?
   true, so no later shared caller is served a private caller's blocks and no
   buffer is adoptable. Card 20261125140846-11b9a3f1 item 3.

   No with-redefs: the collaborators are injected through catchup-enrich*'s
   `deps` (:fast-blocks-fn, :synthesize-fn, :enqueue-fn, :gate) — the seams the
   function already offers."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-cache.atom-impl :as ai]
            [hive-knowledge.catchup.enrichment :as enrichment]
            [hive-knowledge.catchup.enrichment-cache :as ecache]
            [hive-knowledge.catchup.piggyback :as pb]
            [hive-knowledge.host.cloak :as llm]))

;; Copyright (C) 2026 BuddhiLW

(use-fixtures :each
  (fn [f]
    (pb/reset-all!)
    (ai/reset-default!)
    (f)
    (pb/reset-all!)
    (ai/reset-default!)))

(def ^:private params
  {:project-id "hk-priv"
   :decisions [{:id "d1" :T "decision" :P "one"}]
   :decisions-raw [{:id "d1" :type "decision" :content "one" :tags []}]
   :conventions [{:id "c1" :T "convention" :P "conv"}]
   :conventions-raw [{:id "c1" :type "convention" :content "conv" :tags []}]
   :sessions [] :sessions-raw []
   :axioms [] :principles [] :priority-principles [] :priority-conventions []})

(defn- deps
  "Every collaborator of catchup-enrich* injected, bumping COUNTERS on each
   real computation. A gate that allows keeps the synthesis cacheable."
  [counters & [extra]]
  (merge {:gate          llm/open-gate
          :fast-blocks-fn (fn [_] (swap! counters update :fast inc) {:context "ctx"})
          :synthesize-fn  (fn [_] (swap! counters update :synth inc) {:synthesis "brief"})}
         extra))

(defn- enrich*
  "catchup-enrich* behind DEPS, run synchronously (it is already synchronous)."
  [deps p]
  (#'enrichment/catchup-enrich* deps p))

(defn- cached-fast?
  "True when the fast-blocks cache already holds a value for PARAMS' fingerprint."
  [p]
  (not= :sentinel
        (ecache/through "catchup-fast-blocks" (:project-id p)
                        (ecache/fingerprint p) (constantly :sentinel))))

;; -----------------------------------------------------------------------------
;; a) a private enrich populates NEITHER cache
;; -----------------------------------------------------------------------------

(deftest a-private-enrich-populates-neither-cache-test
  (let [counters (atom {:fast 0 :synth 0})]
    (enrich* (deps counters) (assoc params :caller-id "priv" :private? true))
    (is (= 1 (:fast @counters)) "the private fast blocks were computed once")
    (is (= 1 (:synth @counters)) "the private synthesis was computed once")
    (is (false? (cached-fast? params))
        "the fast-blocks cache holds nothing for the private fingerprint")))

;; -----------------------------------------------------------------------------
;; b) a later SHARED call with the same fingerprint gets no private blocks
;; -----------------------------------------------------------------------------

(deftest a-later-shared-call-gets-no-private-blocks-test
  (let [counters (atom {:fast 0 :synth 0})
        d        (deps counters)]
    (enrich* d (assoc params :caller-id "priv" :private? true))
    (enrich* d (assoc params :caller-id "shared" :private? false))
    (testing "the shared call recomputed both: nothing private was served"
      (is (= 2 (:fast @counters)))
      (is (= 2 (:synth @counters))))))

;; -----------------------------------------------------------------------------
;; d) POSITIVE CONTROL: a shared call still memoizes
;; -----------------------------------------------------------------------------

(deftest a-shared-enrich-memoizes-test
  (let [counters (atom {:fast 0 :synth 0})
        d        (deps counters)]
    (enrich* d (assoc params :caller-id "c1" :private? false))
    (enrich* d (assoc params :caller-id "c2" :private? false))
    (testing "the second shared call hit both caches"
      (is (= 1 (:fast @counters)))
      (is (= 1 (:synth @counters))))))

;; -----------------------------------------------------------------------------
;; c) the enqueue carries :private? true
;; -----------------------------------------------------------------------------

(deftest a-private-enrich-enqueues-with-the-private-flag-test
  (let [calls    (atom [])
        counters (atom {:fast 0 :synth 0})
        d        (deps counters {:enqueue-fn (fn [caller-id blocks opts]
                                               (swap! calls conj {:caller-id caller-id
                                                                  :blocks    blocks
                                                                  :opts      opts}))})]
    (enrich* d (assoc params :caller-id "priv" :private? true))
    (is (seq @calls) "at least the fast block was enqueued")
    (is (every? #(true? (:private? (:opts %))) @calls)
        "every private enqueue carried :private? true")
    (is (every? #(= "priv" (:caller-id %)) @calls))))

(deftest a-shared-enrich-does-not-set-the-private-flag-test
  (let [calls    (atom [])
        counters (atom {:fast 0 :synth 0})
        d        (deps counters {:enqueue-fn (fn [caller-id _blocks & [opts]]
                                               (swap! calls conj {:caller-id caller-id
                                                                  :opts      opts}))})]
    (enrich* d (assoc params :caller-id "shared" :private? false))
    (is (seq @calls))
    (is (every? #(nil? (:private? (:opts %))) @calls)
        "POSITIVE CONTROL: a shared enqueue carries no private flag")))

;; -----------------------------------------------------------------------------
;; N4: a private run with no caller id buffers nothing under "coordinator"
;; -----------------------------------------------------------------------------

(deftest a-private-run-without-caller-id-enqueues-nothing-test
  (let [calls    (atom [])
        counters (atom {:fast 0 :synth 0})
        d        (deps counters {:enqueue-fn (fn [& args] (swap! calls conj args))})]
    (enrich* d (assoc params :private? true))   ;; no :caller-id
    (is (empty? @calls)
        "nothing was buffered under the shared coordinator key")))

(deftest a-shared-run-without-caller-id-still-enqueues-test
  (let [calls    (atom [])
        counters (atom {:fast 0 :synth 0})
        d        (deps counters {:enqueue-fn (fn [& args] (swap! calls conj args))})]
    (enrich* d (assoc params :private? false))  ;; no :caller-id
    (is (seq @calls)
        "POSITIVE CONTROL: a shared no-id run still enqueues under coordinator")))

;; -----------------------------------------------------------------------------
;; the 4-arity enqueue degrades to the 3-arity when the target has only that
;; -----------------------------------------------------------------------------

(deftest enqueue-blocks-degrades-when-the-target-lacks-the-opts-arity-test
  (let [legacy-calls (atom [])
        ;; a channel built before the :private? opts arity existed
        legacy (fn [caller-id blocks]
                 (swap! legacy-calls conj {:caller-id caller-id :blocks blocks}))]
    (testing "a private call against a 2-arity channel still delivers"
      (#'enrichment/enqueue-blocks! legacy "c1" {:context "x"} true)
      (is (= [{:caller-id "c1" :blocks {:context "x"}}] @legacy-calls)))
    (testing "a shared call uses the same arity directly"
      (#'enrichment/enqueue-blocks! legacy "c2" {:context "y"} false)
      (is (= {:caller-id "c2" :blocks {:context "y"}} (last @legacy-calls))))))
