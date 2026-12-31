(ns hive-knowledge.catchup.enrichment-cache-test
  "Enrichment over one bundle computes once for many callers, each caller
   still gets its piggyback delivery, distinct inputs compute separately,
   and a memory write on the hive.events bus retires the cache."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive.events :as ev]
            [hive-cache.atom-impl :as ai]
            [hive-cache.events :as cache-events]
            [hive-knowledge.catchup.enrichment :as enrichment]
            [hive-knowledge.catchup.enrichment-cache :as ecache]
            [hive-knowledge.catchup.insights :as insights]
            [hive-knowledge.catchup.kg-traversal :as kg-traversal]
            [hive-knowledge.catchup.piggyback :as pb]
            [hive-knowledge.catchup.resolve :as resolve]
            [hive-knowledge.memory.kgmem :as kgmem]
            [hive-knowledge.memory.suppression :as sup]
            [hive-knowledge.host.cloak :as llm]
            [hive-schemas.test :as hst]))

(use-fixtures :each
  (fn [f]
    (pb/reset-all!)
    (ai/reset-default!)
    (f)
    (pb/reset-all!)
    (ai/reset-default!)))

(def ^:private enrich*
  "catchup-enrich* behind a gate that allows: these tests are about the cache;
   the enclave gate's part is hive-cloak's enclave-llm-enrichment-test."
  (partial #'enrichment/catchup-enrich* {:gate llm/open-gate}))

(def ^:private params
  {:project-id "hk-p"
   :decisions [{:id "d1" :T "decision" :P "one"}]
   :decisions-raw [{:id "d1" :type "decision" :content "one" :tags []}]
   :conventions [{:id "c1" :T "convention" :P "conv"}]
   :conventions-raw [{:id "c1" :type "convention" :content "conv" :tags []}]
   :sessions [] :sessions-raw []
   :axioms [] :principles [] :priority-principles [] :priority-conventions []})

(defn- wait-until
  [pred timeout-ms]
  (let [deadline (+ (System/currentTimeMillis) timeout-ms)]
    (loop []
      (cond (pred) true
            (> (System/currentTimeMillis) deadline) false
            :else (do (Thread/sleep 20) (recur))))))

(defmacro ^:private with-stubbed-collaborators
  "Stub every store / KG / LLM collaborator of catchup-enrich*; COUNTERS is an
   atom {:traversal n :synthesis n} bumped on each real computation."
  [counters & body]
  `(with-redefs [kgmem/get-default                    (constantly nil)
                 sup/suppress-entries                 (fn [_# entries#] entries#)
                 kg-traversal/enrich-entries-with-kg  (fn [entries#]
                                                        (swap! ~counters update :traversal inc)
                                                        {:entries entries#})
                 insights/get-synthetic-nodes-summary (fn [_#] nil)
                 insights/gather-kg-insights          (fn [& _#] {:edge-count 1})
                 insights/enrich-kg-insights          identity
                 resolve/try-resolve-sym
                 (fn [sym#]
                   (when (= sym# 'hive-knowledge.crystal.synthesis/synthesize-catchup)
                     (fn [_#]
                       (swap! ~counters update :synthesis inc)
                       {:synthesis "briefing"})))]
     ~@body))

(deftest fingerprint-is-order-insensitive-and-id-sensitive-test
  (let [fp (ecache/fingerprint params)]
    (is (= fp (ecache/fingerprint (update params :decisions-raw (comp vec reverse)))))
    (is (not= fp (ecache/fingerprint (assoc params :decisions [{:id "d9"}]))))
    (is (not= fp (ecache/fingerprint (assoc params :project-id "other"))))))

(deftest same-inputs-compute-once-across-callers-test
  (let [counters (atom {:traversal 0 :synthesis 0})]
    (with-stubbed-collaborators counters
      (enrich* (assoc params :caller-id "coordinator:1-hk-p"))
      (enrich* (assoc params :caller-id "ling:2-hk-p"))
      (is (= 2 (:traversal @counters)) "decisions + conventions traversed once")
      (is (= 1 (:synthesis @counters)) "one LLM synthesis")
      (let [d1 (pb/drain! "coordinator:1-hk-p")
            d2 (pb/drain! "ling:2-hk-p")]
        (testing "every caller still receives its own delivery"
          (is (some? (:kg-insights d1)))
          (is (some? (:context d1)))
          (is (= {:synthesis "briefing"} (:synthesis d1)))
          (is (= d1 d2)))))))

(deftest different-inputs-compute-separately-test
  (let [counters (atom {:traversal 0 :synthesis 0})]
    (with-stubbed-collaborators counters
      (enrich* (assoc params :caller-id "coordinator:1-hk-p"))
      (enrich* (-> params
                   (assoc :caller-id "coordinator:1-hk-p")
                   (assoc :decisions [{:id "d2" :T "decision" :P "two"}])))
      (is (= 4 (:traversal @counters)))
      (is (= 2 (:synthesis @counters))))))

(deftest memory-write-event-retires-the-cache-test
  (let [counters (atom {:traversal 0 :synthesis 0})
        before   (cache-events/current-corpus-version :memory)]
    (with-stubbed-collaborators counters
      (enrich* (assoc params :caller-id "coordinator:1-hk-p"))
      (is (= 2 (:traversal @counters)))
      (ev/dispatch [:memory/added {:id "fresh"}])
      (is (wait-until #(not= before (cache-events/current-corpus-version :memory)) 3000)
          "the write event bumped the :memory corpus version")
      (enrich* (assoc params :caller-id "coordinator:1-hk-p"))
      (is (= 4 (:traversal @counters)) "recomputed after the write"))))

;; =============================================================================
;; Schema-driven facets over the `m/=>` contracts of enrichment-cache
;; =============================================================================

(hst/deftrifecta-from-schema fingerprint-law
  hive-knowledge.catchup.enrichment-cache/fingerprint
  {:in          ecache/Params
   :out         [:string {:min 1}]
   ;; insensitive to entry order, determined by project-id + ids only
   :rel         (fn [p out]
                  (and (= out (ecache/fingerprint
                               (reduce (fn [m k] (update m k #(some-> % reverse vec)))
                                       p ecache/input-keys)))
                       (= out (ecache/fingerprint (assoc p :unrelated-key 1)))))
   :num-tests   150})

(hst/deftrifecta-from-schema cache-key-law
  hive-knowledge.catchup.enrichment-cache/cache-key
  {:in          [:cat [:enum "catchup-fast-blocks" "catchup-synthesis"]
                 [:maybe [:enum "hk-p" "other"]] [:enum "fp1" "fp2"]]
   :out         ecache/MemoryCacheKey
   :rel         (fn [[op pid fp] out]
                  (and (= op (:op out)) (= fp (:args-digest out))
                       (= (or pid "global") (:scope out))))
   ;; no golden: :corpus-version moves with every memory write in the JVM
   :num-tests   60})
