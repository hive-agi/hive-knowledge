(ns hive-knowledge.cbc.trace-test
  "The trace relation on the outbound example (a copy of hive-domain v0.2.24's,
   see outbound_example.cljc), compiled and bundled by the pinned hive-domain
   0.3.2.

   The evidence bundle is built by the REAL `hive-domain.evidence/bundle`
   over the compiled artifact, without a kernel and without TLC: the artifact
   is not passed through `proof/prove!`, and the TLC verdict and test seeds
   are given to `bundle` as data, as its docstring allows. `evidence/audit`
   of that bundle is empty, so every status in it is supported by its data.

   For every query: one positive case and one deliberately broken input."
  (:require [clojure.test :refer [deftest is testing]]
            [datascript.core :as d]
            [hive-domain.core :as domain]
            [hive-domain.evidence :as evidence]
            [hive-knowledge.cbc.outbound-example :as outbound]
            [hive-knowledge.cbc.trace :as trace]
            [hive-domain.lower.inductive :as inductive]
            [hive-domain.lower.obligation-id :as oid]))

(def artifact (outbound/compile-spec))

(def bundle
  (evidence/bundle artifact
                   {:module "outbound"
                    :model-checks {:outbound/message
                                   {:verdict :ok :distinct-states 1200
                                    :laws [:outbound/capacity :outbound/fenced-start]}}
                    :tests {:outbound/capacity {:seeds [1 2 3] :trials 100}}}))

(def current (:spec-hash bundle))
(def old-hash "sha256:0000000000000000000000000000000000000000000000000000000000000000")

(def requirements
  "Hand-written requirements. :outbound/terminal-stays, admission-thresholds
   and rejection-before-repeat satisfy none (a law with no requirement)."
  {:outbound/capacity #{:req/no-overload}
   :outbound/fenced-start #{:req/no-overload :req/fenced}
   :outbound/attempt-budget #{:req/bounded-retries}
   :outbound/eventually-terminal #{:req/terminates}})

(defn- db
  ([] (db bundle requirements {}))
  ([b reqs opts] (trace/db-of (trace/facts-of artifact b reqs opts))))

;; -----------------------------------------------------------------------------
;; Two machines: the outbound machine plus the defective :outbound/unfenced
;; machine of `outbound/defective-spec`, where fenced-start fails. Both declare
;; the same six invariants.
;; -----------------------------------------------------------------------------

(def spec2
  (assoc-in outbound/spec [:machines :outbound/unfenced]
            (get-in outbound/defective-spec [:machines :outbound/unfenced])))

(def artifact2 (domain/compile-domain spec2))

(def checked-message
  "A model check of :outbound/message only, as data."
  {:outbound/message {:verdict :ok :distinct-states 1200
                      :laws [:outbound/capacity :outbound/fenced-start]}})

(def bundle2
  (evidence/bundle artifact2
                   {:module "outbound"
                    :model-checks checked-message
                    :tests {:outbound/capacity {:seeds [1 2 3] :trials 100}}}))

(defn- db2
  ([] (db2 bundle2 requirements {}))
  ([b reqs opts] (trace/db-of (trace/facts-of artifact2 b reqs opts))))

(def ^:private invariant-ids
  "The six invariant laws of the example."
  [:outbound/capacity :outbound/fenced-start :outbound/attempt-budget :outbound/terminal-stays
   :outbound/admission-thresholds :outbound/rejection-before-repeat])

(defn- step-ids
  "Step obligation ids of the six invariants of `machine` on `transition`,
   inputs 1..`n`, as hive-domain names them."
  [machine transition n]
  (set (for [law invariant-ids i (range 1 (inc n))]
         (inductive/obligation-id machine law ["step" transition i]))))

(defn about?
  "True when obligation id `o` is a claim of `law` on `machine`."
  [machine law o]
  (oid/owned-by? o :inductive machine law))

(defn- obligation-ids
  "Obligation ids of `law` in `art`, every machine and law-level."
  [art law]
  (set (keep #(when (= law (:subject %)) (:id %)) (trace/obligations-of art))))

(deftest evidence-is-bound-to-its-machine
  (testing "the real bundle does not stamp the unfenced entries with the run of the other machine"
    (is (nil? (get-in bundle2 [:machines :outbound/unfenced :invariants
                               :outbound/fenced-start :model-checked]))))
  (testing "that run does not establish the unfenced machine's obligations"
    (is (= #{:outbound/capacity} (trace/established (db2)))
        "capacity keeps its per-law tests; fenced-start has nothing on unfenced")
    (is (not (contains? (trace/traced (db2)) :req/fenced)))
    (is (= :unproven (get (trace/law-levels (db2))
                          :outbound/fenced-start))))
  (testing "each machine is stamped with its own run when both have one"
    (let [b (evidence/bundle artifact2
                             {:module "outbound"
                              :model-checks (assoc checked-message :outbound/unfenced
                                                   (:outbound/message checked-message))})]
      (is (= :outbound/unfenced
             (get-in b [:machines :outbound/unfenced :invariants
                        :outbound/fenced-start :model-checked :machine])))
      (is (= #{:outbound/capacity :outbound/fenced-start}
             (trace/established (db2 b requirements {})))
          "so the real bundle establishes a law declared by two machines")))
  (testing ":proven needs a certificate for that obligation"
    (let [proven (assoc-in bundle [:machines :outbound/message :invariants
                                   :outbound/capacity :status] :proven)
          certs (zipmap (obligation-ids artifact :outbound/capacity) (repeat {}))]
      (is (= :unproven (get (trace/law-levels (db proven requirements {}))
                            :outbound/capacity)))
      (is (= :proven (get (trace/law-levels (db (assoc proven :certificates certs)
                                                requirements {}))
                          :outbound/capacity))))))

;; Item 6a: a crossed :model-checked stamp (not valid? from hive-domain 0.4.1,
;; one audit row) and an added :refuted key (not valid? from 0.4.1, audit []).

(def crossed-model-checked-bundle
  "The capacity entry on :outbound/message claims :model-checked by
   :outbound/unfenced, whose run does NOT list capacity. hive-domain 0.4.1 and
   later refuse it in the Bundle schema (valid? is false); the bundle's own
   audit reports the disagreement (one row)."
  (assoc-in bundle [:machines :outbound/message :invariants
                    :outbound/capacity :model-checked :machine]
            :outbound/unfenced))

(def violated-bundle
  "The real bundle of a VIOLATED model check of :outbound/message, with the
   same test seeds as `bundle`."
  (evidence/bundle artifact
                   {:module "outbound"
                    :model-checks {:outbound/message
                                   {:verdict :violated :distinct-states 1200
                                    :laws [:outbound/capacity :outbound/fenced-start]}}
                    :tests {:outbound/capacity {:seeds [1 2 3] :trials 100}}}))

(deftest refuted-and-unknown
  (testing "the real bundle keeps capacity at :tested after a violated run"
    (is (= :tested (get-in violated-bundle [:machines :outbound/message :invariants
                                            :outbound/capacity :status]))))
  (let [d (db violated-bundle requirements {})]
    (testing "a law named by a violated run of its machine is :refuted, never established"
      (is (= :refuted (get (trace/law-levels d) :outbound/capacity)))
      (is (= :refuted (get (trace/law-levels d) :outbound/fenced-start)))
      (is (= #{} (trace/established d)))
      (is (contains? (trace/unsatisfied d) :req/no-overload))
      (is (= :refuted (get (trace/weakest d) :req/no-overload))))
    (testing "even a law that requires only :unproven"
      (is (not (contains? (trace/established
                           (db violated-bundle requirements
                               {:required {:outbound/capacity :unproven}}))
                          :outbound/capacity)))))
  (testing (str "a hand-set :failed with no violated run naming the law (a Status of"
                " hive-domain 0.3.2 that its data does not support, and outside trace's"
                " lattice) is :unknown, ranked lowest; the row stays")
    (let [b (assoc-in bundle [:machines :outbound/message :invariants
                              :outbound/capacity :status] :failed)
          d (db b requirements {})]
      (is (= 7 (count (trace/law-levels d))))
      (is (= :unknown (get (trace/law-levels d) :outbound/capacity)))
      (is (= :unknown (get (trace/weakest d) :req/no-overload)))
      (is (not (contains? (trace/established d) :outbound/capacity)))))
  (testing "rank order"
    (is (= [:unknown :refuted :stale :unproven :tested :model-checked :proven]
           (sort-by trace/rank (keys trace/rank))))))

(def added-refuted-bundle
  "The violated bundle with a :refuted key, naming :outbound/unfenced, added
   to the capacity entry, which has none. 0.3.2's Entry schema declared an
   optional :refuted {:machine :counterexample?} and valid? accepted it;
   hive-domain 0.4.1 and later refuse the crossed :refuted stamp (valid? is
   false). Its audit is []. The message run still refutes capacity."
  (assoc-in violated-bundle [:machines :outbound/message :invariants
                             :outbound/capacity :refuted :machine]
            :outbound/unfenced))

(deftest a-crossed-or-added-stamp-does-not-move-the-level
  (testing "a crossed :model-checked :machine does not support the entry"
    (testing "hive-domain 0.4.1 and later refuse it in the Bundle schema itself"
      (is (not (evidence/valid? crossed-model-checked-bundle))))
    (testing "the bundle's own audit reports it, so the bundle agrees"
      (is (= 1 (count (evidence/audit crossed-model-checked-bundle)))))
    (let [d (db crossed-model-checked-bundle requirements
                {:required {:outbound/capacity :model-checked}})]
      (testing "the obligation falls to its own test evidence and is not established"
        (is (= :tested (get (trace/law-levels d) :outbound/capacity)))
        (is (not (contains? (trace/established d) :outbound/capacity))))))
  (testing "an added :refuted key naming another machine changes nothing"
    (testing "valid? accepted it on 0.3.2; 0.4.1 and later refuse the crossed stamp"
      (is (not (evidence/valid? added-refuted-bundle))))
    (testing "audit does not read :refuted, so it names nothing"
      (is (= [] (evidence/audit added-refuted-bundle))))
    (let [d (db added-refuted-bundle requirements {})]
      (testing "the run of the obligation's own machine still refutes"
        (is (= :refuted (get (trace/law-levels d) :outbound/capacity)))))))

(defn- with-verdict
  "`bundle` with the message run's verdict set to `v`, or removed for nil."
  [v]
  (if (nil? v)
    (update-in bundle [:model-checks :outbound/message] dissoc :verdict)
    (assoc-in bundle [:model-checks :outbound/message :verdict] v)))

(deftest only-an-ok-run-supports
  (testing "amendment 1a: a run supports :model-checked only with verdict :ok"
    (doseq [v [:timeout :error nil]]
      (testing (str "verdict " (pr-str v))
        (let [d (db (with-verdict v) requirements {})]
          (is (= :tested (get (trace/law-levels d) :outbound/capacity))
              "capacity falls back to its test evidence")
          (is (= :unproven (get (trace/law-levels d) :outbound/fenced-start)))
          (is (= #{:outbound/capacity} (trace/established d)))))))
  (testing ":violated still refutes"
    (is (= :refuted (get (trace/law-levels (db (with-verdict :violated) requirements {}))
                         :outbound/fenced-start))))
  (testing "control: :ok supports"
    (is (= :model-checked (get (trace/law-levels (db (with-verdict :ok) requirements {}))
                               :outbound/fenced-start)))))

;; A :violated run with a :recheck: hive-domain 0.3.2 re-runs a violated
;; machine without the laws the first run refuted and stores that run as
;; :recheck (prove.clj rechecked; evidence.clj runs, covering, refutation).

(defn- recheck-bundle
  "The real bundle of a message run `result`, with capacity's test seeds."
  [result]
  (evidence/bundle artifact
                   {:module "outbound"
                    :model-checks {:outbound/message result}
                    :tests {:outbound/capacity {:seeds [1 2 3] :trials 100}}}))

(def recheck-ok-bundle
  "Case A: the run is :violated on fenced-start; its :recheck, without
   fenced-start, is :ok on capacity."
  (recheck-bundle {:verdict :violated :distinct-states 1200
                   :laws [:outbound/capacity :outbound/fenced-start]
                   :violated [:outbound/fenced-start]
                   :recheck {:verdict :ok :distinct-states 900
                             :laws [:outbound/capacity]}}))

(def recheck-ok-unattributed-bundle
  "Case B: case A with no :violated list on the run."
  (recheck-bundle {:verdict :violated :distinct-states 1200
                   :laws [:outbound/capacity :outbound/fenced-start]
                   :recheck {:verdict :ok :distinct-states 900
                             :laws [:outbound/capacity]}}))

(def recheck-only-bundle
  "Case C: the run lists fenced-start only; capacity is listed only by its
   :ok :recheck."
  (recheck-bundle {:verdict :violated :distinct-states 1200
                   :laws [:outbound/fenced-start]
                   :violated [:outbound/fenced-start]
                   :recheck {:verdict :ok :distinct-states 900
                             :laws [:outbound/capacity]}}))

(def recheck-violated-bundle
  "Case D: the :recheck is :violated on capacity."
  (recheck-bundle {:verdict :violated :distinct-states 1200
                   :laws [:outbound/capacity :outbound/fenced-start]
                   :violated [:outbound/fenced-start]
                   :recheck {:verdict :violated :distinct-states 5
                             :laws [:outbound/capacity]
                             :violated [:outbound/capacity]}}))

(def recheck-timeout-bundle
  "Case A with the :recheck verdict set to :timeout, outside the ModelCheck
   schema: the capacity entry still claims :model-checked by message."
  (assoc-in recheck-ok-bundle [:model-checks :outbound/message :recheck :verdict]
            :timeout))

(defn- capacity-and-fence
  "{:domain {law status} :trace {law level}} of capacity and fenced-start:
   the statuses hive-domain wrote on the message machine, and trace's levels."
  [b]
  (let [laws [:outbound/capacity :outbound/fenced-start]]
    {:domain (update-vals (select-keys (get-in b [:machines :outbound/message :invariants])
                                       laws)
                          :status)
     :trace (select-keys (trace/law-levels (db b requirements {})) laws)}))

(deftest a-recheck-run-is-read-as-a-run-of-its-machine
  (testing "the four bundles are real, valid and honest"
    (doseq [b [recheck-ok-bundle recheck-ok-unattributed-bundle recheck-only-bundle
               recheck-violated-bundle]]
      (is (evidence/valid? b))
      (is (= [] (evidence/audit b)))))
  (testing "case A: the :ok recheck supports capacity; fenced-start is refuted"
    (is (= {:domain {:outbound/capacity :model-checked :outbound/fenced-start :failed}
            :trace {:outbound/capacity :model-checked :outbound/fenced-start :refuted}}
           (capacity-and-fence recheck-ok-bundle)))
    (is (= #{:outbound/capacity}
           (trace/established (db recheck-ok-bundle requirements
                                  {:required {:outbound/capacity :model-checked}})))))
  (testing (str "case B: no :violated list; a law the recheck lists again is not"
                " refuted, one it drops is (hive-domain leaves it :unproven)")
    (is (= {:domain {:outbound/capacity :model-checked :outbound/fenced-start :unproven}
            :trace {:outbound/capacity :model-checked :outbound/fenced-start :refuted}}
           (capacity-and-fence recheck-ok-unattributed-bundle))))
  (testing "case C: a law listed only by the :ok recheck is model-checked"
    (is (= {:domain {:outbound/capacity :model-checked :outbound/fenced-start :failed}
            :trace {:outbound/capacity :model-checked :outbound/fenced-start :refuted}}
           (capacity-and-fence recheck-only-bundle))))
  (testing "case D: a :violated recheck refutes the law it names"
    (is (= {:domain {:outbound/capacity :failed :outbound/fenced-start :failed}
            :trace {:outbound/capacity :refuted :outbound/fenced-start :refuted}}
           (capacity-and-fence recheck-violated-bundle))))
  (testing "a recheck supports only with verdict :ok"
    (is (= :tested (get (trace/law-levels (db recheck-timeout-bundle requirements {}))
                        :outbound/capacity))
        "capacity falls back to its test evidence")))

(deftest orphans-test
  (testing "the example has no orphan"
    (is (= {} (trace/orphans (db)))))
  (testing "a requirement naming an undeclared law is an orphan and unsatisfied"
    (let [d (db bundle (assoc requirements :outbound/capacty #{:req/typo}) {})]
      (is (= {:requirement-law #{[:req/typo :outbound/capacty]}} (trace/orphans d)))
      (is (contains? (trace/unsatisfied d) :req/typo))
      (is (not (contains? (trace/traced d) :req/typo)))))
  (testing "a bundle entry for an undeclared machine or law"
    (let [entry {:kind :invariant :status :tested}
          b (-> bundle
                (assoc-in [:machines :ghost/machine :invariants :outbound/capacity] entry)
                (assoc-in [:machines :outbound/message :invariants :outbound/ghost-law] entry)
                (assoc-in [:laws :outbound/ghost-law] entry))]
      (is (= {:bundle-entry #{[:ghost/machine nil]
                              [:outbound/message :outbound/ghost-law]
                              [nil :outbound/ghost-law]}}
             (trace/orphans (db b requirements {}))))))
  (testing "a model-check run for an undeclared machine or law (the real bundle keeps both)"
    (let [b (evidence/bundle artifact
                             {:module "outbound"
                              :model-checks
                              {:outbound/message {:verdict :ok :distinct-states 1200
                                                  :laws [:outbound/capacity
                                                         :outbound/ghost-law]}
                               :ghost/machine {:verdict :ok :distinct-states 5
                                               :laws [:outbound/capacity]}}})]
      (is (= [] (evidence/audit b)))
      (is (= {:model-check #{[:outbound/message :outbound/ghost-law]
                             [:ghost/machine nil]}}
             (trace/orphans (db b requirements {}))))))
  (testing "a certificate for an undeclared obligation"
    (is (= {:certificate #{:outbound.message/outbound.ghost.init}}
           (trace/orphans (db (assoc-in bundle [:certificates
                                                :outbound.message/outbound.ghost.init]
                                        {})
                              requirements {}))))))

(defn- machines-in-order
  "artifact2 with :machines as an array-map in the order `ids`."
  [ids]
  (assoc artifact2 :machines
         (apply array-map (mapcat (fn [m] [m (get-in artifact2 [:machines m])]) ids))))

(deftest transition-identity-is-machine-and-name
  (let [mu (machines-in-order [:outbound/message :outbound/unfenced])
        um (machines-in-order [:outbound/unfenced :outbound/message])
        pairs (fn [art]
                (set (d/q '[:find ?m ?t :where [?e :transition/machine ?m]
                            [?e :transition/name ?t]]
                          (trace/db-of (trace/facts-of art bundle2 requirements)))))]
    (testing "the two orders are equal values"
      (is (= mu um)))
    (testing "16 transition entities, one per [machine transition], in either order"
      (is (= 16 (count (pairs mu))))
      (is (= (pairs mu) (pairs um)))
      (is (contains? (pairs mu) [:outbound/unfenced :outbound/start-send]))
      (is (contains? (pairs mu) [:outbound/message :outbound/start-send]))))
  (testing "impact takes the machine"
    (let [message-only (assoc requirements :outbound/fenced-start #{:req/fenced})
          d (trace/db-of
             (trace/facts-of
              (assoc-in artifact2 [:domain :machines :outbound/unfenced :invariants]
                        [:outbound/capacity])
              bundle2 message-only))]
      (let [impact (trace/impact d :outbound/unfenced :outbound/start-send)]
        (is (= {:laws #{:outbound/capacity :outbound/eventually-terminal}
                :requirements #{:req/no-overload :req/terminates}
                :obligations (step-ids :outbound/unfenced :outbound/start-send 2)}
               impact)
            "unfenced now declares only capacity, plus its liveness law")
        (is (= 12 (count (:obligations impact)))
            "its own obligations only: none of the message machine's")
        (is (empty? (filter (fn [o] (some #(about? :outbound/message % o) invariant-ids))
                            (:obligations impact)))))
      (is (contains? (:laws (trace/impact d :outbound/message :outbound/start-send))
                     :outbound/fenced-start))
      (is (= {:laws #{} :requirements #{} :obligations #{}}
             (trace/impact d :ghost/machine :outbound/start-send))
          "an unknown machine names no obligation"))))

(deftest current-hash-comes-from-the-artifact
  (testing "the db's current hash is (spec-hash (:domain artifact))"
    (is (= {:outbound/v1 (evidence/spec-hash (:domain artifact))} (trace/current-hashes (db))))
    (is (= {:outbound/v1 current} (trace/current-hashes (db)))))
  (testing "a bundle of a regressed spec (fence removed) is stale against the artifact"
    (let [regressed (update-in outbound/spec [:machines :outbound/message :invariants]
                               (fn [ls] (vec (remove #{:outbound/fenced-start} ls))))
          b (evidence/bundle (domain/compile-domain regressed)
                             {:module "outbound" :model-checks checked-message})
          d (db b requirements {})]
      (is (not= current (:spec-hash b)))
      (is (= #{} (trace/established d)))
      (is (seq (trace/stale d)))))
  (testing "a bundle without a hash is stale, not unproven"
    (let [d (db (dissoc bundle :spec-hash) requirements {})]
      (is (= 85 (count (trace/stale d))))
      (is (= :stale (get (trace/law-levels d) :outbound/capacity))))))

(deftest traced-needs-every-law
  (let [mixed (update requirements :outbound/terminal-stays (fnil conj #{}) :req/no-overload)
        d (db bundle mixed {})]
    (testing "one established and one unproven law: not traced, unsatisfied, weakest :unproven"
      (is (not (contains? (trace/traced d) :req/no-overload)))
      (is (contains? (trace/unsatisfied d) :req/no-overload))
      (is (= :unproven (get (trace/weakest d) :req/no-overload))))
    (testing "control: :req/fenced has only fenced-start, established"
      (is (contains? (trace/traced d) :req/fenced))))
  (testing "a requirement with a declared, established law and an undeclared one is not traced"
    (let [d (db bundle (assoc requirements :outbound/capacty #{:req/fenced}) {})]
      (is (not (contains? (trace/traced d) :req/fenced)))
      (is (= :unknown (get (trace/weakest d) :req/fenced))))))

(deftest bundle-is-real-and-honest
  (is (evidence/valid? bundle))
  (is (= [] (evidence/audit bundle)))
  (is (= :current (evidence/status outbound/spec bundle))))

(deftest satisfies-does-not-fit-the-law-schema
  (testing "the DomainSpec law schema is closed: :satisfies is refused, hence the side map"
    (is (thrown? clojure.lang.ExceptionInfo
                 (domain/compile-domain
                  (assoc-in outbound/spec [:laws :outbound/capacity :satisfies]
                            [:req/no-overload]))))))

(deftest facts-shape
  (let [facts (trace/facts-of artifact bundle requirements)
        count-of (fn [k] (count (filter #(contains? % k) facts)))]
    (is (= 7 (count-of :law/id)))
    (is (= 8 (count-of :transition/id)))
    (is (= 85 (count-of :obligation/id))
        "6 invariants x (1 init + 13 steps), plus the one law-level obligation of the liveness law")
    (is (= 85 (count-of :stamp/id)))
    (is (= 4 (count-of :requirement/id)))
    (testing "every law defaults to required :tested"
      (is (= #{:tested} (set (keep :law/required facts)))))
    (testing "no bundle, no stamps"
      (is (zero? (count (filter :stamp/id (trace/facts-of artifact nil requirements))))))))

(deftest established-test
  (testing "positive: model-checked laws at required :tested are established"
    (is (= #{:outbound/capacity :outbound/fenced-start}
           (trace/established (db)))))
  (testing "a law requiring more than it has is not established"
    (is (= #{:outbound/fenced-start}
           (trace/established (db bundle requirements
                                  {:required {:outbound/capacity :proven}})))))
  (testing "broken: a law with no obligation is not established, even at :unproven"
    ;; Since point 2 every law of the example has an obligation, the liveness
    ;; law included, so the no-obligation branch needs a law no machine
    ;; declares: it gets no ansatz obligation, and being an :invariant law it
    ;; gets no liveness one either.
    (let [undeclared (update-in outbound/spec [:machines :outbound/message :invariants]
                                (fn [ls] (vec (remove #{:outbound/terminal-stays} ls))))
          art (domain/compile-domain undeclared)
          b (evidence/bundle art {:module "outbound"})
          d (trace/db-of (trace/facts-of art b requirements))
          ob-ids (keep #(when (= :outbound/terminal-stays (:subject %)) (:id %))
                       (trace/obligations-of art))]
      (is (empty? ob-ids) "the law has no obligation")
      (is (= :unproven (get (trace/law-levels d) :outbound/terminal-stays)))
      (is (not (contains? (trace/established d) :outbound/terminal-stays)))
      (is (contains? (trace/established (db bundle requirements
                                            {:required {:outbound/terminal-stays :unproven}}))
                     :outbound/terminal-stays)
          "control: the same law, declared, WITH obligations, holds at :unproven")))
  (testing "broken: stamps on an old hash establish nothing"
    (is (= #{} (trace/established (db (assoc bundle :spec-hash old-hash) requirements {}))))))

(deftest traced-test
  (testing "positive"
    (is (= #{:req/no-overload :req/fenced} (trace/traced (db)))))
  (testing "broken: a requirement whose only law is :unproven is not traced"
    (is (not (contains? (trace/traced (db)) :req/bounded-retries))))
  (testing "broken: a law with no requirement traces nothing"
    ;; terminal-stays is established here (required :unproven) but satisfies
    ;; nothing; the laws that did satisfy requirements are dropped from the map
    (is (= #{} (trace/traced (db bundle (dissoc requirements :outbound/fenced-start
                                                :outbound/capacity)
                                 {:required {:outbound/terminal-stays :unproven}}))))))

(deftest unsatisfied-test
  (testing "positive: unproven laws and a requirement with no law"
    (is (= #{:req/bounded-retries :req/terminates :req/orphan}
           (trace/unsatisfied (db bundle requirements {:requirements [:req/orphan]})))))
  (testing "broken: everything stamped on an old hash leaves every requirement unsatisfied"
    (is (= #{:req/no-overload :req/fenced :req/bounded-retries :req/terminates}
           (trace/unsatisfied (db (assoc bundle :spec-hash old-hash) requirements {}))))))

(deftest unrequired-test
  (testing "positive: the laws no requirement maps to, and only those"
    (is (= #{:outbound/terminal-stays :outbound/admission-thresholds
             :outbound/rejection-before-repeat}
           (trace/unrequired (db)))))
  (testing "positive: derived as every law minus the keys of the requirements"
    (is (= (set (remove (set (keys requirements))
                        (d/q '[:find [?i ...] :where [_ :law/id ?i]] (db))))
           (trace/unrequired (db)))))
  (testing "broken: a requirement on terminal-stays removes it"
    (is (= #{:outbound/admission-thresholds :outbound/rejection-before-repeat}
           (trace/unrequired
            (db bundle (assoc requirements :outbound/terminal-stays #{:req/stays}) {}))))))

(deftest stale-test
  (testing "positive: a bundle on the current hash has no stale obligation"
    (is (= #{} (trace/stale (db)))))
  (testing "broken: a stamp on an old hash is stale"
    (let [stale (trace/stale (db (assoc bundle :spec-hash old-hash) requirements {}))]
      (is (= 85 (count stale)))
      (is (contains? stale (inductive/obligation-id :outbound/message :outbound/capacity ["init"])))))
  (testing "a new current stamp beside the old one clears staleness"
    (let [d (trace/db-of (trace/facts-of artifact (assoc bundle :spec-hash old-hash)
                                         requirements)
                         (trace/facts-of artifact bundle requirements))]
      (is (= #{} (trace/stale d))))))

(deftest example-spec-hash-is-pinned
  (testing "but for :terminal and the names of its priority classes the example equals hive-domain v0.2.24 examples/hive_domain/examples/outbound.cljc (tag commit 9e67735)"
    (is (= [:in [:get [:var :state] :status] #{:sent :failed :cancelled :expired}]
           (get-in outbound/spec [:machines :outbound/message :terminal])))
    (is (= "sha256:224cfc540d67b46490a107bacf1031dcead2e0671442a562211ea06eadfe45ec"
           (evidence/spec-hash (update-in outbound/spec [:machines :outbound/message]
                                          dissoc :terminal))))))

(deftest weakest-test
  (testing "positive: the lowest level among the satisfying laws"
    (is (= {:req/no-overload :model-checked
            :req/fenced :model-checked
            :req/bounded-retries :unproven
            :req/terminates :unproven}
           (trace/weakest (db)))))
  (testing "broken: a requirement whose only law is :unproven is :unproven"
    (is (= :unproven (get (trace/weakest (db)) :req/bounded-retries))))
  (testing "one :unproven law drags a requirement down"
    (is (= :unproven (get (trace/weakest (db bundle (update requirements :outbound/terminal-stays
                                                            (fnil conj #{}) :req/no-overload)
                                             {}))
                          :req/no-overload))))
  (testing "broken: a requirement with no law has no weakest level"
    (is (not (contains? (trace/weakest (db bundle requirements {:requirements [:req/orphan]}))
                        :req/orphan))))
  (testing "broken: an old hash is :stale, below :unproven"
    (is (= :stale (get (trace/weakest (db (assoc bundle :spec-hash old-hash) requirements {}))
                       :req/no-overload)))))

(deftest impact-test
  (testing "positive: a transition of the machine reaches every machine law and its requirements"
    (is (= {:laws #{:outbound/terminal-stays :outbound/attempt-budget
                    :outbound/rejection-before-repeat :outbound/capacity
                    :outbound/admission-thresholds :outbound/fenced-start
                    :outbound/eventually-terminal}
            :requirements #{:req/no-overload :req/fenced :req/bounded-retries
                            :req/terminates}
            :obligations (step-ids :outbound/message :outbound/start-send 2)}
           (trace/impact (db) :outbound/message :outbound/start-send)))
    (is (= 12 (count (:obligations (trace/impact (db) :outbound/message :outbound/start-send))))
        "six obligations of the machine, two indexes each, all on that transition"))
  (testing "broken: laws with no requirement add laws but no requirement"
    (is (= #{} (:requirements (trace/impact (db bundle {} {}) :outbound/message :outbound/admit))))
    (is (= 7 (count (:laws (trace/impact (db bundle {} {}) :outbound/message :outbound/admit)))))
    (is (= 24 (count (:obligations (trace/impact (db bundle {} {}) :outbound/message :outbound/admit))))
        "admit carries four obligation indexes of each of the six invariants"))
  (testing "broken: an unknown transition touches nothing"
    (is (= {:laws #{} :requirements #{} :obligations #{}}
           (trace/impact (db) :outbound/message :outbound/teleport)))))

(deftest level-order
  (is (= trace/levels (sort-by trace/rank (keys trace/rank))))
  (is (= 0 (trace/rank :unproven))))
