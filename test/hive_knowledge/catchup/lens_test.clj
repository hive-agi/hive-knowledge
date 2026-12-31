;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.catchup.lens-test
  "Pure-fn tests for the catchup lens + the lossless re-rank provider.

   Contract under test (the IAddon seam :catchup/lens): the provider takes the
   relevance-filtered axiom seq + the relevance-ctx and returns the SAME set,
   re-ordered (atlas pins first, then by active-vocabulary overlap). Lossless."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.catchup.lens :as lens]
            [hive-knowledge.catchup.lens-addon :as addon]
            [hive-spi.memory.ports :as ports]
            [hive-spi.memory.registry :as mp]
            [hive-schemas.test :as hst]))

;; =============================================================================
;; Store stub — depends on the PORT, never on a backend. Only `query-entries`
;; carries behaviour: an AND filter over :tags honouring :limit, which is the
;; contract `inprogress-tags` and `atlas-entries` actually exercise.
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
  (query-entries [_ {:keys [tags limit]}]
    (let [want (set (map str (or tags [])))
          hits (filterv (fn [e]
                          (let [have (into #{} (map str) (:tags e))]
                            (every? have want)))
                        entries)]
      (if limit (vec (take limit hits)) hits)))
  (search-similar [_ _ _] [])
  (supports-semantic-search? [_] false)
  (cleanup-expired! [_] 0)
  (entries-expiring-soon [_ _ _] [])
  (find-duplicate [_ _ _ _] nil)
  (store-status [_] {:type :test-stub})
  (reset-store! [_] nil))

(defn- with-store
  "Install `store` as the :default store for the duration of `thunk`,
   restoring the prior registration."
  [store thunk]
  (let [prior (when (mp/store-set?) (mp/get-store))]
    (try
      (mp/set-store! store)
      (thunk)
      (finally
        (if prior (mp/set-store! prior) (mp/reset-registry!))))))

(deftest identity-lens-test
  (testing "identity-lens validates and is the neutral element"
    (is (= lens/identity-lens (lens/validate lens/identity-lens)))
    (is (= :identity (lens/lens-source lens/identity-lens)))
    (is (= lens/default-caps (:caps lens/identity-lens)))
    (is (= lens/default-weights (lens/weights lens/identity-lens)))))

(deftest coerce-test
  (testing "nil -> identity-lens"
    (is (= lens/identity-lens (lens/coerce nil))))
  (testing "an existing lens passes through"
    (is (= lens/identity-lens (lens/coerce lens/identity-lens))))
  (testing "a plain map merges onto identity defaults"
    (let [l (lens/coerce {:priority-tags #{"x"} :source :persona})]
      (is (lens/catchup-lens? l))
      (is (= #{"x"} (lens/priority-tags l)))
      (is (= lens/default-caps (:caps l)))))
  (testing "garbage -> identity-lens"
    (is (= lens/identity-lens (lens/coerce 42)))))

(deftest cap-test
  (testing "identity caps == current split-by-type literals"
    (is (= 100 (lens/cap lens/identity-lens :axioms)))
    (is (= 12 (lens/cap lens/identity-lens :atlas))))
  (testing "lens override wins, unknown bucket falls back to default"
    (is (= 7 (lens/cap (lens/coerce {:caps {:axioms 7}}) :axioms)))
    (is (= 50 (lens/cap (lens/coerce {:caps {:axioms 7}}) :principles)))))

(deftest priority-principles-cap-test
  (testing ":priority-principles is a known bucket, cap 50"
    (is (= 50 (lens/cap lens/identity-lens :priority-principles)))))

(deftest caps-drift-invariant-test
  (testing "default-caps agrees key-for-key with the split-by-type literal defaults"
    (is (= {:axioms 100 :principles 50 :priority-principles 50 :priority-conventions 50
            :sessions 25 :recent-wraps 10 :decisions 50 :conventions 50 :snippets 20
            :expiring 20 :atlas 12}
           lens/default-caps))))

(deftest compose-test
  (testing "unions sets, over wins on weights, source :composite"
    (let [base (lens/coerce {:priority-tags #{"a"} :weights {1 0.5}})
          over (lens/coerce {:priority-tags #{"b"} :weights {1 0.9} :source :persona})
          c    (lens/compose base over)]
      (is (= #{"a" "b"} (lens/priority-tags c)))
      (is (= 0.9 (get (lens/weights c) 1)))
      (is (= :composite (lens/lens-source c))))))

(deftest from-inprogress-tags-test
  (testing "empty / noise-only -> identity-lens"
    (is (= lens/identity-lens (lens/from-inprogress-tags [])))
    (is (= lens/identity-lens
           (lens/from-inprogress-tags [["doing" "kanban" "scope:project:hive"]]))))
  (testing "domain tags extracted, source :kanban"
    (let [l (lens/from-inprogress-tags [["clojure" "doing"] ["fp" "ddd"]])]
      (is (= :kanban (lens/lens-source l)))
      (is (contains? (lens/priority-tags l) "clojure"))
      (is (contains? (lens/priority-tags l) "fp")))))

(deftest lens-rerank-lossless-test
  (let [ctx {:project-keywords #{"hive" "mcp"} :vocabulary #{"clojure" "fp"}}
        axs [{:tags ["windows-ntlm"]}
             {:tags ["clojure" "fp" "general"]}
             {:tags ["topic-pointer" "x"]}
             {:tags ["mcp"]}]
        out (addon/lens-rerank axs ctx)]
    (testing "LOSSLESS — same multiset of entries, never drops"
      (is (= (frequencies axs) (frequencies out))))
    (testing "atlas pointer pinned first, then descending vocabulary overlap"
      (is (= [["topic-pointer" "x"] ["clojure" "fp" "general"] ["mcp"] ["windows-ntlm"]]
             (mapv :tags out))))
    (testing "empty input -> empty"
      (is (= [] (addon/lens-rerank [] ctx))))))

(deftest inject-atlas-test
  (testing "prepends atlas pins ahead of axioms, de-dups by id, never drops"
    (let [out (addon/inject-atlas [{:id "a"} {:id "b"}]
                                  [{:id "p1"} {:id "a"} {:id "p2"}])]
      (is (= ["p1" "p2" "a" "b"] (mapv :id out)))        ;; atlas-first, "a" not doubled
      (is (every? (set (map :id out)) ["a" "b"]))))      ;; superset of axioms
  (testing "no atlas -> axioms unchanged (lossless degrade)"
    (is (= [{:id "a"}] (addon/inject-atlas [{:id "a"}] [])))))

(deftest atlas-rank-test
  (testing "master indexes rank before foundation-lib pointers; non-atlas last"
    (is (= 0 (#'addon/atlas-rank {:tags ["topic-pointer" "x"]})))
    (is (= 1 (#'addon/atlas-rank {:tags ["pointer-of-pointers"]})))
    (is (= 2 (#'addon/atlas-rank {:tags ["library-pointer"]})))
    (is (= 3 (#'addon/atlas-rank {:tags ["unrelated"]})))
    (is (= 0 (#'addon/atlas-rank {:tags ["library-pointer" "topic-pointer"]}))))) ;; strongest wins

(deftest atlas-in-scope-test
  (let [hier #{"hive" "hive-mcp" "hive-knowledge"}]
    (testing "global (project-id or scope:global tag) always in scope"
      (is (#'addon/atlas-in-scope? {:project-id "global" :tags []} hier))
      (is (#'addon/atlas-in-scope? {:project-id "x" :tags ["scope:global"]} hier)))
    (testing "in-hierarchy projects in scope; siblings excluded despite catchup-priority"
      (is (#'addon/atlas-in-scope? {:project-id "hive-mcp" :tags []} hier))
      (is (not (#'addon/atlas-in-scope? {:project-id "bookstore" :tags ["catchup-priority"]} hier))))))

(deftest lens-rerank-persona-priority-test
  (testing "persona :priority-tags boost matching axioms ahead of non-matching"
    (let [ctx  {:project-keywords #{} :vocabulary #{}}
          lens (lens/coerce {:priority-tags #{"security"} :source :persona})
          axs  [{:tags ["unrelated"]} {:tags ["security" "auth"]}]
          out  (addon/lens-rerank axs ctx lens)]
      (is (= ["security" "auth"] (:tags (first out))))     ;; priority-tagged pierces first
      (is (= (frequencies axs) (frequencies out)))))       ;; still lossless
  (testing "3-arity with identity-lens == 2-arity (no persona boost)"
    (let [ctx {:project-keywords #{"mcp"} :vocabulary #{}}
          axs [{:tags ["x"]} {:tags ["mcp"]}]]
      (is (= (addon/lens-rerank axs ctx) (addon/lens-rerank axs ctx lens/identity-lens))))))

(deftest lens-provider-persona-compose-test
  (testing "opaque :persona-lens in ctx composes over default; priority applied; superset"
    ;; project-id resolves to no store in the test JVM => atlas-entries yields []
    (let [ctx {:project-id "no-such-project-zzz" :project-keywords #{} :vocabulary #{}
               :persona-lens {:priority-tags #{"kgmem"} :source :persona}}
          axs [{:id "a" :tags ["misc"]} {:id "b" :tags ["kgmem"]}]
          out (addon/lens-provider axs ctx)]
      (is (every? (set (map :id out)) ["a" "b"]))          ;; superset of input
      (is (= "b" (:id (first (filter :id out)))))))        ;; persona-prioritized axiom first
  (testing "absent :persona-lens => identity compose (no throw, superset preserved)"
    (let [out (addon/lens-provider [{:id "a" :tags ["x"]}]
                                   {:project-id "no-such-project-zzz"
                                    :project-keywords #{} :vocabulary #{}})]
      (is (= ["a"] (mapv :id out))))))

;; =============================================================================
;; The kanban signal — `from-inprogress-tags` reaches the provider (was dead)
;; =============================================================================

(def ^:private kanban-rows
  [{:id "k1" :project-id "hive" :tags ["kanban" "doing" "priority-high" "activation"]}
   {:id "k2" :project-id "hive" :tags ["kanban" "inprogress" "drainrank"]}
   {:id "k3" :project-id "hive" :tags ["kanban" "todo" "unrelatedtopic"]}
   {:id "k4" :project-id "some-sibling" :tags ["kanban" "doing" "siblingtopic"]}])

(deftest inprogress-tags-harvests-active-work-only
  (with-store (->TagQueryStore kanban-rows)
    (fn []
      (let [harvested (addon/inprogress-tags "hive")
            flat (set (apply concat harvested))]
        (testing "doing AND the legacy inprogress spelling are both picked up"
          (is (contains? flat "activation"))
          (is (contains? flat "drainrank")))
        (testing "todo rows are not active work"
          (is (not (contains? flat "unrelatedtopic"))))
        (testing "a sibling project's work is out of scope"
          (is (not (contains? flat "siblingtopic"))))))))

(deftest inprogress-tags-degrades-without-a-store
  (testing "no store configured => [] and never a throw"
    (let [prior (when (mp/store-set?) (mp/get-store))]
      (try
        (mp/reset-registry!)
        (is (= [] (addon/inprogress-tags "hive")))
        (finally (when prior (mp/set-store! prior)))))))

(deftest lens-provider-boosts-axioms-matching-active-work
  (with-store (->TagQueryStore kanban-rows)
    (fn []
      (let [ctx {:project-id "hive" :project-keywords #{} :vocabulary #{}}
            axs [{:id "a" :tags ["unrelated"]} {:id "b" :tags ["activation"]}]
            out (addon/lens-provider axs ctx)]
        (testing "the axiom matching an in-progress card's topic pierces first"
          (is (= "b" (:id (first out)))))
        (testing "still a superset — the kanban signal reorders, never drops"
          (is (= #{"a" "b"} (set (map :id out)))))))))

(deftest lens-provider-lets-a-persona-win-over-the-kanban-default
  (with-store (->TagQueryStore kanban-rows)
    (fn []
      (let [ctx {:project-id "hive" :project-keywords #{} :vocabulary #{}
                 :persona-lens {:priority-tags #{"personatopic"} :source :persona}}
            axs [{:id "a" :tags ["activation"]} {:id "b" :tags ["personatopic"]}]
            out (addon/lens-provider axs ctx)]
        (testing "both signals compose — union of priority tags, nothing dropped"
          (is (= #{"a" "b"} (set (map :id out))))
          (is (= 2 (count out))))))))

;; =============================================================================
;; Schema-driven facets, driven by the `m/=>` contracts in catchup.lens
;; =============================================================================

(def ^:private PartialLens [:maybe lens/LensFields])

(hst/deftrifecta-from-schema compose-law
  hive-knowledge.catchup.lens/compose
  {:in          [:cat PartialLens PartialLens]
   :out         lens/Lens
   ;; sets union, map fields merge with `over` winning, scopes concat-distinct
   :rel         (fn [[b o] out]
                  (let [cb (lens/coerce b) co (lens/coerce o)]
                    (and (= :composite (lens/lens-source out))
                         (= (into (lens/priority-tags cb) (lens/priority-tags co))
                            (lens/priority-tags out))
                         (= (merge (lens/weights cb) (lens/weights co)) (lens/weights out))
                         (= (vec (distinct (concat (lens/scopes cb) (lens/scopes co))))
                            (lens/scopes out)))))
   :num-tests   150})

(hst/deftrifecta-from-schema cap-law
  hive-knowledge.catchup.lens/cap
  {:in          [:cat PartialLens [:enum :axioms :atlas :sessions :decisions :snippets]]
   :out         [:maybe nat-int?]
   :rel         (fn [[l k] out]
                  (= out (get (get l :caps lens/default-caps) k (get lens/default-caps k))))
   :golden-path "test/golden/catchup/lens-cap.edn"
   :num-tests   150})

(hst/deftrifecta-from-schema from-inprogress-tags-law
  hive-knowledge.catchup.lens/from-inprogress-tags
  {:in          [:maybe [:sequential {:gen/max 3}
                         [:sequential {:gen/max 3}
                          [:enum "clojure" "fp" "doing" "kanban" "scope:project:hive"]]]]
   :out         lens/Lens
   ;; the domain is the noise-stripped union; no domain -> identity-lens
   :rel         (fn [tagss out]
                  (let [raw (set (apply concat tagss))
                        dom (disj raw "doing" "kanban" "scope:project:hive")]
                    (if (empty? dom)
                      (= lens/identity-lens out)
                      (and (= :kanban (lens/lens-source out))
                           (= dom (lens/priority-tags out))))))
   :num-tests   150})
