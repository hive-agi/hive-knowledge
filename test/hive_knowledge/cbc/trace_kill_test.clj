(ns hive-knowledge.cbc.trace-kill-test
  "The kill list of the trace relation (review round 1 of pull request 218).

   `failures` runs every check against the relation as it is loaded and
   returns the failing checks as data. The real relation must give []. Each
   known wrong relation is a redefinition of one var of the trace namespace;
   under it, `failures` must name at least one check.

   Inputs: one and two machines, :proven with and without certificates, a
   partial certificate set, a nil bundle, a bundle on an old hash, a violated
   run, a law outside every machine's :invariants that has a law-level
   obligation."
  (:require [clojure.test :refer [deftest is testing]]
            [datascript.core :as d]
            [hive-domain.core :as domain]
            [hive-domain.evidence :as evidence]
            [hive-knowledge.cbc.outbound-example :as outbound]
            [hive-knowledge.cbc.trace :as trace]
            [hive-knowledge.cbc.trace-test :as tt]
            [hive-domain.lower.inductive :as inductive]))

;; -----------------------------------------------------------------------------
;; Inputs
;; -----------------------------------------------------------------------------

(defn- db-of [artifact bundle reqs opts]
  (trace/db-of (trace/facts-of artifact bundle reqs opts)))

(defn- set-status [bundle machine law status]
  (assoc-in bundle [:machines machine :invariants law :status] status))

(def proven-bundle
  "capacity on :outbound/message claims :proven, without certificates."
  (set-status tt/bundle :outbound/message :outbound/capacity :proven))

(def capacity-obligations
  (sort (keep #(when (= :outbound/capacity (:subject %)) (:id %))
              (trace/obligations-of tt/artifact))))

(def honest-unfenced
  "Two machines; the unfenced entries say :unproven, as an honest producer
   would, while the message entries stay model-checked."
  (reduce (fn [b law] (assoc-in b [:machines :outbound/unfenced :invariants law]
                                {:kind :invariant :status :unproven}))
          tt/bundle2 [:outbound/capacity :outbound/fenced-start]))

(def forged-crossed-unfenced
  "A FORGED bundle: tt/bundle2 with the unfenced fenced-start entry stamped
   :model-checked by the :outbound/message run, which is :ok and lists the
   law. hive-domain 0.2.24 wrote that cross-machine stamp; 0.3.2 stamps a
   machine only with its own run (evidence.clj machine-entries), so no real
   bundle carries it, `evidence/audit` reports it as unsupported (see
   `the-forged-crossed-stamp-is-flagged-by-audit`), and hive-domain 0.4.1
   and later refuse it in the Bundle schema (valid? is false). The trace
   relation must not trust a stamp it did not derive, so the input stays as
   a forgery."
  (assoc-in tt/bundle2 [:machines :outbound/unfenced :invariants :outbound/fenced-start]
            {:kind :invariant :status :model-checked
             :model-checked {:machine :outbound/message :distinct-states 1200}}))

(def spec-law-level
  "A law :outbound/live-bounded in no machine's :invariants, targeting
   :ansatz, so hive-domain gives it one law-level obligation."
  (assoc-in outbound/spec [:laws :outbound/live-bounded]
            {:kind :invariant :params {:state :outbound/state}
             :assert [:<= [:get [:var :state] :live-count] 4]
             :targets #{:ansatz}}))

(def artifact-law-level (domain/compile-domain spec-law-level))

(def live-law
  "A law of :kind :liveness on the outbound state, built like
   :outbound/eventually-terminal: hive-domain 0.3.2 refuses a machine's
   :liveness entry that names an :invariant law (:liveness-names-invariant)."
  (assoc (get-in spec-law-level [:laws :outbound/live-bounded])
         :kind :liveness :targets #{:recife}))

(def bundle-law-level
  (evidence/bundle artifact-law-level {:module "outbound"
                                       :model-checks tt/checked-message}))

(def artifact-unfenced-capacity
  "Two machines; unfenced declares only capacity (plus its liveness law)."
  (assoc-in tt/artifact2 [:domain :machines :outbound/unfenced :invariants]
            [:outbound/capacity]))

;; Review round 2, blocker R2-B1.

(def run-misses-capacity
  "The message run lists only fenced-start, while the capacity entry still
   claims :model-checked by :outbound/message (rule 1, \"lists the law\")."
  (assoc-in tt/bundle [:model-checks :outbound/message :laws] [:outbound/fenced-start]))

(def artifact-unfenced-capacity-compiled
  "Two machines, compiled from a spec where unfenced declares only capacity."
  (domain/compile-domain
   (assoc-in tt/spec2 [:machines :outbound/unfenced :invariants] [:outbound/capacity])))

(def bundle-unfenced-violated
  "A real bundle: message :ok on capacity and fenced-start, unfenced
   :violated on fenced-start, a law unfenced does not declare (rule 2, \"of
   its machine\")."
  (evidence/bundle artifact-unfenced-capacity-compiled
                   {:module "outbound"
                    :model-checks
                    {:outbound/message {:verdict :ok :distinct-states 1200
                                        :laws [:outbound/capacity :outbound/fenced-start]}
                     :outbound/unfenced {:verdict :violated :distinct-states 9
                                         :laws [:outbound/fenced-start]}}}))

(def ghost-liveness-bundle
  "A :liveness entry for a law the machine does not declare (rule 4)."
  (assoc-in tt/bundle [:machines :outbound/message :liveness :outbound/ghost-live]
            {:kind :liveness :status :unproven}))

(def bundle-law-level-listed
  "A real bundle on `artifact-law-level` whose message run lists
   :outbound/live-bounded, a law the message machine does not declare
   (amendments 1b and 4a). valid? true, audit []."
  (evidence/bundle artifact-law-level
                   {:module "outbound"
                    :model-checks
                    {:outbound/message {:verdict :ok :distinct-states 1200
                                        :laws [:outbound/capacity :outbound/fenced-start
                                               :outbound/live-bounded]}}}))

;; Review round 3, blocker R3-B1 (amendment 2a).

(def artifact-message-declares-live-bounded
  "Two machines; the law-level law :outbound/live-bounded is declared by
   :outbound/message only."
  (domain/compile-domain
   (-> tt/spec2
       (assoc-in [:laws :outbound/live-bounded]
                 (get-in spec-law-level [:laws :outbound/live-bounded]))
       (update-in [:machines :outbound/message :invariants] conj :outbound/live-bounded))))

(def bundle-stray-violated-run
  "A real bundle: message (declares live-bounded) :ok listing it, unfenced
   (does not declare it) :violated listing it. valid? true, audit []."
  (evidence/bundle artifact-message-declares-live-bounded
                   {:module "outbound"
                    :model-checks
                    {:outbound/message {:verdict :ok :distinct-states 50
                                        :laws [:outbound/live-bounded]}
                     :outbound/unfenced {:verdict :violated :distinct-states 5
                                         :laws [:outbound/live-bounded]}}}))

(def bundle-only-stray-violated-run
  "As `bundle-stray-violated-run`, without the message run."
  (evidence/bundle artifact-message-declares-live-bounded
                   {:module "outbound"
                    :model-checks
                    {:outbound/unfenced {:verdict :violated :distinct-states 5
                                         :laws [:outbound/live-bounded]}}}))

;; Review round 3, nit 2: the stamp's machine must declare the law.

(def bundle-stamped-by-non-declaring-machine
  "Both machines run :ok and list live-bounded, but the law-level entry is
   stamped :model-checked by :outbound/unfenced, which does not declare it,
   while the declaring :outbound/message has an :ok run. valid? true; the
   audit flags the entry (claimed :model-checked, supported :unproven)."
  (-> (evidence/bundle artifact-message-declares-live-bounded
                       {:module "outbound"
                        :model-checks
                        {:outbound/message {:verdict :ok :distinct-states 50
                                            :laws [:outbound/live-bounded]}
                         :outbound/unfenced {:verdict :ok :distinct-states 5
                                             :laws [:outbound/live-bounded]}}})
      (assoc-in [:laws :outbound/live-bounded :model-checked :machine] :outbound/unfenced)))

;; Review round 3, nit 1: a law-level law declared in :liveness only.

(def artifact-message-liveness-law
  "Two machines; a law-level law :outbound/live-eventually declared only in
   the message machine's :liveness."
  (domain/compile-domain
   (-> tt/spec2
       (assoc-in [:laws :outbound/live-eventually] live-law)
       (update-in [:machines :outbound/message :liveness] conj :outbound/live-eventually))))

(def bundle-message-liveness-law
  "A real bundle whose message :ok run lists :outbound/live-eventually.
   valid? true, audit []."
  (evidence/bundle artifact-message-liveness-law
                   {:module "outbound"
                    :model-checks
                    {:outbound/message {:verdict :ok :distinct-states 50
                                        :laws [:outbound/live-eventually]}}}))

(defn- live-bounded-view
  "Level, establishment and orphans of :outbound/live-bounded on
   `artifact-message-declares-live-bounded` under required :model-checked."
  [bundle]
  (let [d (db-of artifact-message-declares-live-bounded bundle
                 {:outbound/live-bounded #{:req/lb}}
                 {:required {:outbound/live-bounded :model-checked}})]
    {:level (get (trace/law-levels d) :outbound/live-bounded)
     :established? (contains? (trace/established d) :outbound/live-bounded)
     :orphans (trace/orphans d)}))

;; Review round 4, R4-B1: a violated run of a DECLARING machine refutes a
;; law-level obligation (amendment 2b).

(def bundle-message-liveness-violated
  "As `bundle-message-liveness-law`, but the message run, of the only
   machine declaring :outbound/live-eventually (in :liveness), is :violated
   and lists it. valid? true, audit []."
  (evidence/bundle artifact-message-liveness-law
                   {:module "outbound"
                    :model-checks
                    {:outbound/message {:verdict :violated :distinct-states 9
                                        :laws [:outbound/live-eventually]}}}))

(def artifact-both-declare-liveness-law
  "Two machines; the law-level law :outbound/live-eventually is declared in
   the :liveness of BOTH."
  (domain/compile-domain
   (-> tt/spec2
       (assoc-in [:laws :outbound/live-eventually] live-law)
       (update-in [:machines :outbound/message :liveness] conj :outbound/live-eventually)
       (update-in [:machines :outbound/unfenced :liveness] conj :outbound/live-eventually))))

(def bundle-both-declare-unstamped-violated
  "A real bundle: message :ok and unfenced :violated, both listing
   live-eventually; hive-domain stamps the law-level entry with message.
   valid? true, audit []."
  (evidence/bundle artifact-both-declare-liveness-law
                   {:module "outbound"
                    :model-checks
                    {:outbound/message {:verdict :ok :distinct-states 50
                                        :laws [:outbound/live-eventually]}
                     :outbound/unfenced {:verdict :violated :distinct-states 5
                                         :laws [:outbound/live-eventually]}}}))

(defn- live-eventually-view
  "Level, weakest, establishment, tracing and orphans of
   :outbound/live-eventually (satisfying :req/le) under `required`."
  [artifact bundle required]
  (let [d (db-of artifact bundle {:outbound/live-eventually #{:req/le}}
                 {:required {:outbound/live-eventually required}})]
    {:level (get (trace/law-levels d) :outbound/live-eventually)
     :weakest (get (trace/weakest d) :req/le)
     :established? (contains? (trace/established d) :outbound/live-eventually)
     :traced? (contains? (trace/traced d) :req/le)
     :orphans (trace/orphans d)}))

;; Rule 7b, the clause matrix: inputs for the cells no earlier check filled.

(defn- law-view
  "Level, establishment and orphans of `law` under required `required`."
  [artifact bundle law required]
  (let [d (db-of artifact bundle {} {:required {law required}})]
    {:level (get (trace/law-levels d) law)
     :established? (contains? (trace/established d) law)
     :orphans (trace/orphans d)}))

(defn- runs
  "A real bundle of `artifact` with the model-check runs `checks`."
  [artifact checks]
  (evidence/bundle artifact {:module "outbound" :model-checks checks}))

(def bundle-invariant-declarer-violated
  "The message run, of the machine declaring live-bounded in :invariants,
   is :violated and lists it."
  (runs artifact-message-declares-live-bounded
        {:outbound/message {:verdict :violated :distinct-states 9
                            :laws [:outbound/live-bounded]}}))

(def bundle-liveness-non-declarer-stamped
  "On `artifact-message-liveness-law`: only unfenced runs :ok listing
   live-eventually, and the entry is stamped with unfenced, which declares
   other :liveness laws but not this one."
  (-> (runs artifact-message-liveness-law
            {:outbound/unfenced {:verdict :ok :distinct-states 5
                                 :laws [:outbound/live-eventually]}})
      (assoc-in [:laws :outbound/live-eventually :model-checked :machine] :outbound/unfenced)))

(def bundle-message-liveness-law-non-declarer-violated
  "On `artifact-message-liveness-law`: message :ok and unfenced :violated,
   both listing live-eventually."
  (runs artifact-message-liveness-law
        {:outbound/message {:verdict :ok :distinct-states 50 :laws [:outbound/live-eventually]}
         :outbound/unfenced {:verdict :violated :distinct-states 5
                             :laws [:outbound/live-eventually]}}))

(def bundle-both-declare-only-stamped-run
  "Two declarers; only the stamped message has a run, :ok."
  (runs artifact-both-declare-liveness-law
        {:outbound/message {:verdict :ok :distinct-states 50 :laws [:outbound/live-eventually]}}))

(def bundle-both-declare-unstamped-ok
  "Two declarers; only message runs, :ok listing the law, but the entry is
   stamped with unfenced, the other declarer, which has no run."
  (assoc-in bundle-both-declare-only-stamped-run
            [:laws :outbound/live-eventually :model-checked :machine] :outbound/unfenced))

(def bundle-stamped-non-declarer-violated
  "On `artifact-message-declares-live-bounded`: message :ok and unfenced
   :violated, both listing live-bounded, and the entry stamped with
   unfenced, which does not declare it."
  (assoc-in bundle-stray-violated-run
            [:laws :outbound/live-bounded :model-checked :machine] :outbound/unfenced))

(def bundle-capacity-claims-tested
  "The capacity entry claims :tested while the message run is :ok and lists
   it."
  (set-status tt/bundle :outbound/message :outbound/capacity :tested))

(def bundle-violated-capacity-claims-unproven
  "The message run is :violated and lists capacity, whose entry claims
   :unproven."
  (set-status tt/violated-bundle :outbound/message :outbound/capacity :unproven))

;; Nits N1 and N3 of review round 5: an entry that is absent, and one that
;; claims :model-checked without naming a machine.

(def bundle-no-capacity-entry
  "tt/bundle without the machine-invariant entry of :outbound/capacity; the
   message run still lists capacity (N1). valid? true, audit []."
  (update-in tt/bundle [:machines :outbound/message :invariants]
             dissoc :outbound/capacity))

;; Nit 1 of the first list, decided by the coordinator as "the status bounds
;; the level": certificates under an entry that says :unproven.

(def bundle-unproven-with-certificates
  "tt/bundle with the capacity entry set to :unproven and a certificate for
   every capacity obligation; the entry and its certificates disagree."
  (assoc (set-status tt/bundle :outbound/message :outbound/capacity :unproven)
         :certificates (zipmap capacity-obligations (repeat {}))))

;; Review round 1 nit N-B: a certificate beside each of the other statuses.
(def bundle-model-checked-with-certificates
  (assoc tt/bundle :certificates (zipmap capacity-obligations (repeat {}))))

(def bundle-tested-with-certificates
  (assoc (set-status tt/bundle :outbound/message :outbound/capacity :tested)
         :certificates (zipmap capacity-obligations (repeat {}))))

(def bundle-no-capacity-entry-with-certificates
  (assoc bundle-no-capacity-entry :certificates (zipmap capacity-obligations (repeat {}))))

(def bundle-capacity-no-machine
  "tt/bundle with the :model-checked key of the capacity entry removed, so the
   entry claims :model-checked and names no machine (N3). valid? true; the
   audit names it as claimed :model-checked, supported :tested."
  (update-in tt/bundle [:machines :outbound/message :invariants :outbound/capacity]
             dissoc :model-checked))

;; Nit N2 of review round 5: a violated run refutes an absent entry too.

(def bundle-violated-no-capacity-entry
  "tt/violated-bundle without the capacity entry; the violated message run
   still lists capacity (N2, machine side). valid? true, audit []."
  (update-in tt/violated-bundle [:machines :outbound/message :invariants]
             dissoc :outbound/capacity))

(def artifact-liveness-law-non-declarer-holds-liveness
  "Two machines: the law-level law :outbound/live-eventually (an :invariant
   law, so it gets a law-level obligation from :targets) is declared by
   :outbound/message only, while :outbound/unfenced holds a :liveness list of
   its own naming another law. So `unfenced` HAS liveness and does not declare
   this law, which is what tells the row's clause apart from `any machine with
   a :liveness list`."
  (domain/compile-domain
   (-> tt/spec2
       (assoc-in [:laws :outbound/live-eventually]
                 (get-in spec-law-level [:laws :outbound/live-bounded]))
       (assoc-in [:laws :outbound/live-quiet] live-law)
       (update-in [:machines :outbound/message :invariants] conj :outbound/live-eventually)
       (assoc-in [:machines :outbound/unfenced :liveness] [:outbound/live-quiet]))))

(def bundle-liveness-law-non-declarer-violated
  "The declaring message run :ok, the non-declaring (but liveness-holding)
   unfenced run :violated, both listing :outbound/live-eventually."
  (runs artifact-liveness-law-non-declarer-holds-liveness
        {:outbound/message {:verdict :ok :distinct-states 1200
                            :laws [:outbound/live-eventually]}
         :outbound/unfenced {:verdict :violated :distinct-states 5
                             :laws [:outbound/live-eventually]}}))

(def bundle-message-liveness-violated-no-entry
  "`bundle-message-liveness-violated` without its law-level entry: the
   violated run of the only declaring machine lists the law (N2, law-level
   side). valid? true, audit []."
  (update hive-knowledge.cbc.trace-kill-test/bundle-message-liveness-violated
          :laws dissoc :outbound/live-eventually))

;; Card point 2: a liveness law's evidence is the `[:laws L]` mirror of a
;; `[:machines M :liveness L]` entry, and only a declaring machine's run
;; moves it. :outbound/eventually-terminal is the one genuine :kind :liveness
;; law of the example (a :targets #{:recife} law, so hive-domain gives it no
;; obligation at all without the new arm).

(def artifact-single-liveness-declarer
  "Two machines; the liveness law is declared by :outbound/message only, while
   :outbound/unfenced keeps a :liveness list of its own (a second liveness
   law), so `unfenced` is a machine that HAS liveness but does not declare
   this law. That is what tells a declarer apart from a mere liveness holder."
  (domain/compile-domain
   (-> tt/spec2
       (assoc-in [:laws :outbound/live-quiet]
                 (assoc (get-in tt/spec2 [:laws :outbound/eventually-terminal])
                        :assert [:= [:get [:var :state] :status] :sent]))
       (assoc-in [:machines :outbound/unfenced :liveness] [:outbound/live-quiet]))))

(def liveness-law :outbound/eventually-terminal)

(def bundle-liveness-ok
  "A real bundle: the message run, of the declaring machine, is :ok and lists
   the liveness law; hive-domain writes the law-level mirror :model-checked.
   valid? true, audit []."
  (runs tt/artifact {:outbound/message {:verdict :ok :distinct-states 1200
                                       :laws [:outbound/capacity :outbound/eventually-terminal]}}))

(def bundle-liveness-violated-declarer
  "As `bundle-liveness-ok`, with the declaring machine's run :violated.
   valid? true, audit []."
  (runs tt/artifact {:outbound/message {:verdict :violated :distinct-states 9
                                       :laws [:outbound/eventually-terminal]}}))

(def bundle-liveness-non-declarer
  "On `artifact-single-liveness-declarer`: message runs :ok listing the law,
   unfenced does not declare it, and the mirror entry is stamped :model-checked
   with unfenced. The non-declarer's run is what a relation reading any
   machine's run would believe. valid? true; the audit flags the entry."
  (-> (runs artifact-single-liveness-declarer
            {:outbound/message {:verdict :ok :distinct-states 1200
                                :laws [:outbound/eventually-terminal]}
             :outbound/unfenced {:verdict :ok :distinct-states 5
                                 :laws [:outbound/eventually-terminal]}})
      (assoc-in [:laws liveness-law :model-checked :machine] :outbound/unfenced)))

(def bundle-liveness-non-declarer-violated
  "On `artifact-single-liveness-declarer`: the declaring message run is :ok,
   the non-declaring unfenced run is :violated, both listing the law."
  (runs artifact-single-liveness-declarer
        {:outbound/message {:verdict :ok :distinct-states 1200
                            :laws [:outbound/eventually-terminal]}
         :outbound/unfenced {:verdict :violated :distinct-states 5
                             :laws [:outbound/eventually-terminal]}}))

(def bundle-liveness-no-entry
  "`bundle-liveness-ok` without its `[:laws L]` mirror: the real bundle has no
   `[:machines M :invariants L]` entry for a liveness law either. valid? true,
   audit []."
  (update bundle-liveness-ok :laws dissoc liveness-law))

(def bundle-liveness-forged-certificate
  "`bundle-liveness-ok` with the mirror entry forced to :proven and a
   certificate for the law id: hive-domain builds no certificate for a
   liveness law, so the level is :unknown."
  (-> bundle-liveness-ok
      (assoc-in [:laws liveness-law :status] :proven)
      (assoc :certificates {liveness-law {}})))

(defn- liveness-view
  "Level, establishment and orphans of the liveness law at required
   :model-checked, on `artifact`."
  ([artifact bundle] (liveness-view artifact bundle :model-checked))
  ([artifact bundle required]
   (let [d (db-of artifact bundle {} {:required {liveness-law required}})]
     {:level (get (trace/law-levels d) liveness-law)
      :established? (contains? (trace/established d) liveness-law)
      :obligations (set (keep #(when (and (= :liveness (:kind %))
                                          (= liveness-law (:subject %)))
                                 (:id %))
                              (trace/obligations-of artifact)))
      :orphans (trace/orphans d)})))

(def artifact-liveness-ansatz
  "The example with the liveness law targeting :recife and :ansatz, so
   hive-domain's proof/obligations also returns it as a law-level obligation."
  (domain/compile-domain
   (assoc-in outbound/spec [:laws liveness-law :targets] #{:recife :ansatz})))

(def bundle-liveness-ansatz-forged-certificate
  "A real bundle of `artifact-liveness-ansatz` whose message run is :ok and
   lists the liveness law, with the `[:laws L]` mirror forced to :proven and a
   certificate for the law id."
  (-> (runs artifact-liveness-ansatz
            {:outbound/message {:verdict :ok :distinct-states 1200 :laws [liveness-law]}})
      (assoc-in [:laws liveness-law :status] :proven)
      (assoc :certificates {liveness-law {}})))

;; -----------------------------------------------------------------------------
;; Checks: [id thunk expected]
;; -----------------------------------------------------------------------------

(defn- capacity-steps
  "The capacity step ids of `machine` on `transition`, inputs 1..`n`, sorted."
  [machine transition n]
  (sort (map #(inductive/obligation-id machine :outbound/capacity ["step" transition %])
             (range 1 (inc n)))))

(def checks
  [[:established/base
    #(trace/established (@#'tt/db)) #{:outbound/capacity :outbound/fenced-start}]
   [:established/old-hash
    #(trace/established (db-of tt/artifact (assoc tt/bundle :spec-hash tt/old-hash)
                               tt/requirements {}))
    #{}]
   [:stale/old-hash
    #(count (trace/stale (db-of tt/artifact (assoc tt/bundle :spec-hash tt/old-hash)
                                tt/requirements {})))
    85]
   [:stale/base #(trace/stale (@#'tt/db)) #{}]
   [:unsatisfied/declared-orphan
    #(trace/unsatisfied (db-of tt/artifact tt/bundle tt/requirements
                               {:requirements [:req/orphan]}))
    #{:req/bounded-retries :req/terminates :req/orphan}]
   [:traced/base #(trace/traced (@#'tt/db)) #{:req/no-overload :req/fenced}]
   [:established/required-proven
    #(trace/established (db-of tt/artifact tt/bundle tt/requirements
                               {:required {:outbound/capacity :proven}}))
    #{:outbound/fenced-start}]
   [:established/two-machines
    #(trace/established (@#'tt/db2)) #{:outbound/capacity}]
   [:established/two-machines-forged-crossed-stamp
    #(trace/established (db-of tt/artifact2 forged-crossed-unfenced tt/requirements {}))
    #{:outbound/capacity}]
   [:levels/honest-unfenced
    #(trace/law-levels (db-of tt/artifact2 honest-unfenced tt/requirements {}))
    {:outbound/terminal-stays :unproven :outbound/attempt-budget :unproven
     :outbound/rejection-before-repeat :unproven :outbound/capacity :unproven
     :outbound/admission-thresholds :unproven :outbound/fenced-start :unproven
     :outbound/eventually-terminal :unproven}]
   [:levels/proven-without-certificate
    #(get (trace/law-levels (db-of tt/artifact proven-bundle tt/requirements {}))
          :outbound/capacity)
    :unproven]
   [:levels/proven-with-certificates
    #(get (trace/law-levels
           (db-of tt/artifact
                  (assoc proven-bundle :certificates
                         (zipmap capacity-obligations (repeat {})))
                  tt/requirements {}))
          :outbound/capacity)
    :proven]
   [:unrequired/base
    #(trace/unrequired (db-of tt/artifact tt/bundle tt/requirements {}))
    #{:outbound/terminal-stays :outbound/admission-thresholds :outbound/rejection-before-repeat}]
   [:levels/unproven-status-bounds-the-certificates
    #(get (trace/law-levels (db-of tt/artifact bundle-unproven-with-certificates
                                   tt/requirements {}))
          :outbound/capacity)
    :unproven]
   [:levels/model-checked-status-bounds-the-certificates
    #(get (trace/law-levels (db-of tt/artifact bundle-model-checked-with-certificates
                                   tt/requirements {}))
          :outbound/capacity)
    :model-checked]
   [:levels/tested-status-bounds-the-certificates
    #(get (trace/law-levels (db-of tt/artifact bundle-tested-with-certificates
                                   tt/requirements {}))
          :outbound/capacity)
    :tested]
   [:levels/absent-entry-ignores-the-certificates
    #(get (trace/law-levels (db-of tt/artifact bundle-no-capacity-entry-with-certificates
                                   tt/requirements {}))
          :outbound/capacity)
    :unproven]
   [:established/partial-certificates
    #(contains? (trace/established
                 (db-of tt/artifact
                        (assoc proven-bundle :certificates
                               {(first capacity-obligations) {}})
                        tt/requirements {:required {:outbound/capacity :proven}}))
                :outbound/capacity)
    false]
   [:levels/partial-certificates-model-checked
    #(get (trace/law-levels
           (db-of tt/artifact
                  (assoc tt/bundle :certificates {(first capacity-obligations) {}})
                  tt/requirements {}))
          :outbound/capacity)
    :model-checked]
   [:levels/nil-bundle
    #(frequencies (vals (trace/law-levels (db-of tt/artifact nil tt/requirements {}))))
    {:unproven 7}]
   [:levels/violated
    #(get (trace/law-levels (db-of tt/artifact tt/violated-bundle tt/requirements {}))
          :outbound/capacity)
    :refuted]
   [:established/law-level-obligation
    #(contains? (trace/established
                 (db-of artifact-law-level bundle-law-level {}
                        {:required {:outbound/live-bounded :unproven}}))
                :outbound/live-bounded)
    true]
   [:impact/law-outside-invariants
    #(contains? (:laws (trace/impact (db-of artifact-law-level bundle-law-level {} {})
                                     :outbound/message :outbound/admit))
                :outbound/live-bounded)
    false]
   [:impact/per-machine
    #(:laws (trace/impact (db-of artifact-unfenced-capacity tt/bundle2 {} {})
                          :outbound/unfenced :outbound/start-send))
    #{:outbound/capacity :outbound/eventually-terminal}]
   [:facts/obligation-transition-machine
    ;; the machine an obligation id is made for is the machine of its transition
    #(set (for [[oid law tm] (d/q '[:find ?oid ?law ?tm
                                    :where [?o :obligation/transition ?tid]
                                    [?t :transition/id ?tid] [?t :transition/machine ?tm]
                                    [?o :obligation/subject ?law]
                                    [?o :obligation/id ?oid]]
                                  (@#'tt/db2))
                m [:outbound/message :outbound/unfenced]
                :when (tt/about? m law oid)]
            [m tm]))
    #{[:outbound/message :outbound/message] [:outbound/unfenced :outbound/unfenced]}]
   [:levels/run-must-list-the-law
    #(get (trace/law-levels (db-of tt/artifact run-misses-capacity tt/requirements {}))
          :outbound/capacity)
    :tested]
   [:established/run-must-list-the-law
    #(trace/established (db-of tt/artifact run-misses-capacity tt/requirements
                               {:required {:outbound/capacity :model-checked}}))
    #{:outbound/fenced-start}]
   [:established/violated-run-of-another-machine
    #(trace/established (db-of artifact-unfenced-capacity-compiled bundle-unfenced-violated
                               tt/requirements {}))
    #{:outbound/fenced-start}]
   [:levels/violated-run-of-another-machine
    #(get (trace/law-levels (db-of artifact-unfenced-capacity-compiled
                                   bundle-unfenced-violated tt/requirements {}))
          :outbound/fenced-start)
    :model-checked]
   [:orphans/liveness-entry
    #(trace/orphans (db-of tt/artifact ghost-liveness-bundle tt/requirements {}))
    {:bundle-entry #{[:outbound/message :outbound/ghost-live]}}]
   [:orphans/run-lists-a-law-its-machine-does-not-declare
    #(trace/orphans (db-of artifact-law-level bundle-law-level-listed {} {}))
    {:model-check #{[:outbound/message :outbound/live-bounded]}}]
   [:established/timeout-run-supports-nothing
    #(trace/established (db-of tt/artifact
                               (assoc-in tt/bundle [:model-checks :outbound/message :verdict]
                                         :timeout)
                               tt/requirements {}))
    #{:outbound/capacity}]
   [:levels/run-without-verdict-supports-nothing
    #(get (trace/law-levels
           (db-of tt/artifact
                  (update-in tt/bundle [:model-checks :outbound/message] dissoc :verdict)
                  tt/requirements {}))
          :outbound/fenced-start)
    :unproven]
   [:levels/law-level-run-of-a-non-declaring-machine
    #(get (trace/law-levels (db-of artifact-law-level bundle-law-level-listed {} {}))
          :outbound/live-bounded)
    :unproven]
   ;; Amendment 2a: refutation is bound to a declaring machine.
   [:law-level/violated-run-of-a-non-declaring-machine
    #(live-bounded-view bundle-stray-violated-run)
    {:level :model-checked :established? true
     :orphans {:model-check #{[:outbound/unfenced :outbound/live-bounded]}}}]
   [:law-level/only-a-violated-run-of-a-non-declaring-machine
    #(live-bounded-view bundle-only-stray-violated-run)
    {:level :unproven :established? false
     :orphans {:model-check #{[:outbound/unfenced :outbound/live-bounded]}}}]
   ;; Nit 1 of round 3: :declared-by reads :liveness as well as :invariants.
   [:law-level/declared-in-liveness
    #(let [d (db-of artifact-message-liveness-law bundle-message-liveness-law {}
                    {:required {:outbound/live-eventually :model-checked}})]
       {:level (get (trace/law-levels d) :outbound/live-eventually)
        :established? (contains? (trace/established d) :outbound/live-eventually)
        :orphans (trace/orphans d)})
    {:level :model-checked :established? true :orphans {}}]
   ;; Nit 2 of round 3: evidence bound to its subject, the stamp's machine.
   [:law-level/stamped-by-a-non-declaring-machine
    #(live-bounded-view bundle-stamped-by-non-declaring-machine)
    {:level :unproven :established? false
     :orphans {:model-check #{[:outbound/unfenced :outbound/live-bounded]}}}]
   ;; Symmetry audit of round 3: a refuting run must list the law, as a
   ;; supporting run must.
   [:levels/violated-run-refutes-only-the-laws-it-lists
    #(select-keys (trace/law-levels
                   (db-of tt/artifact
                          (-> tt/bundle
                              (assoc-in [:model-checks :outbound/message :verdict] :violated)
                              (assoc-in [:model-checks :outbound/message :laws]
                                        [:outbound/fenced-start]))
                          tt/requirements {}))
                  [:outbound/capacity :outbound/fenced-start])
    {:outbound/capacity :tested :outbound/fenced-start :refuted}]
   ;; Review round 4, R4-B1 (amendment 2b): a violated run of a declaring
   ;; machine refutes a law-level obligation.
   [:law-level/violated-run-of-the-liveness-declarer-refutes
    #(live-eventually-view artifact-message-liveness-law bundle-message-liveness-violated
                           :unproven)
    {:level :refuted :weakest :refuted :established? false :traced? false :orphans {}}]
   [:law-level/violated-run-of-an-unstamped-declarer-refutes
    #(live-eventually-view artifact-both-declare-liveness-law
                           bundle-both-declare-unstamped-violated :model-checked)
    {:level :refuted :weakest :refuted :established? false :traced? false :orphans {}}]
   ;; Rule 7b: checks for the cells of the clause matrix no earlier check filled.
   [:law-level/violated-run-of-the-invariant-declarer-refutes
    ;; live-bounded also has 14 machine obligations of message, which the
    ;; same run refutes; the stamp of the law-level obligation itself is read.
    #(assoc (live-bounded-view bundle-invariant-declarer-violated)
            :law-level-stamp
            (d/q '[:find ?lv . :where [?s :stamp/obligation :outbound/live-bounded]
                   [?s :stamp/level ?lv]]
                 (db-of artifact-message-declares-live-bounded
                        bundle-invariant-declarer-violated {} {})))
    {:level :refuted :established? false :orphans {} :law-level-stamp :refuted}]
   [:law-level/liveness-stamped-by-a-non-declaring-machine
    #(law-view artifact-message-liveness-law bundle-liveness-non-declarer-stamped
               :outbound/live-eventually :model-checked)
    {:level :unproven :established? false
     :orphans {:model-check #{[:outbound/unfenced :outbound/live-eventually]}}}]
   ;; The declarer declares the law in :liveness; the non-declarer's violated
   ;; run does not refute it.
   [:law-level/violated-run-of-a-non-declarer-beside-a-liveness-declarer
    #(law-view artifact-message-liveness-law bundle-message-liveness-law-non-declarer-violated
               :outbound/live-eventually :model-checked)
    {:level :model-checked :established? true
     :orphans {:model-check #{[:outbound/unfenced :outbound/live-eventually]}}}]
   [:law-level/violated-run-of-a-liveness-non-declarer
    ;; the non-declarer HOLDS liveness (another law), so a relation keyed on
    ;; `any machine with a :liveness list` lets its violated run refute
    #(law-view artifact-liveness-law-non-declarer-holds-liveness
               bundle-liveness-law-non-declarer-violated
               :outbound/live-eventually :model-checked)
    ;; the declaring machine's own :ok run still supports it; the
    ;; liveness-holding non-declarer's run is an orphan and does not refute
    {:level :model-checked :established? true
     :orphans {:model-check #{[:outbound/unfenced :outbound/live-eventually]}}}]
   [:law-level/ok-run-of-the-stamped-declarer-supports
    #(law-view artifact-both-declare-liveness-law bundle-both-declare-only-stamped-run
               :outbound/live-eventually :model-checked)
    {:level :model-checked :established? true :orphans {}}]
   [:law-level/ok-run-of-an-unstamped-declarer-does-not-support
    #(law-view artifact-both-declare-liveness-law bundle-both-declare-unstamped-ok
               :outbound/live-eventually :model-checked)
    {:level :unproven :established? false :orphans {}}]
   [:law-level/violated-run-of-a-stamped-non-declarer
    #(live-bounded-view bundle-stamped-non-declarer-violated)
    {:level :unproven :established? false
     :orphans {:model-check #{[:outbound/unfenced :outbound/live-bounded]}}}]
   [:levels/claimed-tested-with-a-supporting-run
    #(get (trace/law-levels (db-of tt/artifact bundle-capacity-claims-tested tt/requirements {}))
          :outbound/capacity)
    :tested]
   ;; N3: an entry that claims :model-checked and names no machine does not
   ;; fall back to the obligation's own machine.
   [:levels/claimed-model-checked-without-a-machine
    #(let [d (db-of tt/artifact bundle-capacity-no-machine tt/requirements
                    {:required {:outbound/capacity :model-checked}})]
       {:level (get (trace/law-levels d) :outbound/capacity)
        :established? (contains? (trace/established d) :outbound/capacity)})
    {:level :tested :established? false}]
   ;; N1: an :ok run of the obligation's own machine that lists the law does
   ;; not support an obligation with NO bundle entry.
   [:levels/no-entry-at-all
    #(let [d (db-of tt/artifact bundle-no-capacity-entry tt/requirements
                    {:required {:outbound/capacity :model-checked}})]
       {:level (get (trace/law-levels d) :outbound/capacity)
        :established? (contains? (trace/established d) :outbound/capacity)})
    {:level :unproven :established? false}]
   [:levels/violated-refutes-whatever-the-entry-claims
    #(get (trace/law-levels (db-of tt/artifact bundle-violated-capacity-claims-unproven
                                   tt/requirements {}))
          :outbound/capacity)
    :refuted]
   ;; N2: a violated run refutes with NO bundle entry at all.
   [:levels/violated-refutes-an-absent-entry
    #(get (trace/law-levels (db-of tt/artifact bundle-violated-no-capacity-entry
                                   tt/requirements {}))
          :outbound/capacity)
    :refuted]
   [:law-level/violated-refutes-an-absent-entry
    #(live-eventually-view artifact-message-liveness-law
                           bundle-message-liveness-violated-no-entry :unproven)
    {:level :refuted :weakest :refuted :established? false :traced? false :orphans {}}]
   [:levels/violated-beats-certificates
    #(get (trace/law-levels
           (db-of tt/artifact
                  (assoc tt/violated-bundle :certificates (zipmap capacity-obligations (repeat {})))
                  tt/requirements {}))
          :outbound/capacity)
    :refuted]
   ;; L-a again, from the other side: with no [:laws L] mirror at all the
   ;; liveness law has no evidence, and specifically no [:machines M
   ;; :invariants L] entry to fall back on.
   [:levels/liveness-no-entry
    #(liveness-view tt/artifact bundle-liveness-no-entry)
    {:level :unproven :established? false :obligations #{:outbound/eventually-terminal}
     :orphans {}}]
   ;; L-e: a certificate never makes a liveness law :proven (hive-domain builds
   ;; no certificate for one). The gate sends a forged :proven past the only
   ;; branch that could have honoured the certificate, so it reads :unknown.
   ;; Item 6a: a crossed stamp. The entry names :outbound/unfenced as its
   ;; :model-checked machine, whose run does NOT list capacity, while the
   ;; obligation's own machine's run does.
   [:levels/crossed-model-checked-stamp-does-not-support
    (fn []
      (let [crossed (var-get (ns-resolve 'hive-knowledge.cbc.trace-test
                                         'crossed-model-checked-bundle))
            d (db-of tt/artifact crossed tt/requirements
                     {:required {:outbound/capacity :model-checked}})]
        {:level (get (trace/law-levels d) :outbound/capacity)
         :established? (contains? (trace/established d) :outbound/capacity)
         :audit-rows (count (hive-domain.evidence/audit crossed))}))
    {:level :tested :established? false :audit-rows 1}]
   ;; Item 6a: a :refuted key naming unfenced, added to an entry that has
   ;; none (valid? refused it on 0.2.24 and accepts it on 0.3.2); the message
   ;; run refutes either way.
   [:levels/crossed-refuted-stamp-changes-nothing
    (fn []
      (let [crossed (var-get (ns-resolve 'hive-knowledge.cbc.trace-test
                                         'added-refuted-bundle))
            d (db-of tt/artifact crossed tt/requirements {})]
        {:level (get (trace/law-levels d) :outbound/capacity)
         :audit-rows (count (hive-domain.evidence/audit crossed))}))
    {:level :refuted :audit-rows 0}]
   [:levels/liveness-certificate-does-not-prove
    #(liveness-view tt/artifact bundle-liveness-forged-certificate)
    {:level :unknown :established? false :obligations #{:outbound/eventually-terminal}
     :orphans {}}]
   ;; A liveness law that also targets :ansatz: one obligation for its id, and
   ;; a forged :proven with a certificate does not prove it.
   [:levels/liveness-law-with-an-ansatz-target-has-one-obligation
    #(let [d (db-of artifact-liveness-ansatz bundle-liveness-ansatz-forged-certificate {}
                    {:required {liveness-law :unproven}})]
       {:obligations (count (filter (fn [ob] (= liveness-law (:id ob)))
                                    (trace/obligations-of artifact-liveness-ansatz)))
        :level (get (trace/law-levels d) liveness-law)
        :established? (contains? (trace/established d) liveness-law)})
    {:obligations 1 :level :unknown :established? false}]
   [:levels/violated-on-an-old-hash-is-stale
    #(get (trace/law-levels (db-of tt/artifact (assoc tt/violated-bundle :spec-hash tt/old-hash)
                                   tt/requirements {}))
          :outbound/capacity)
    :stale]
   ;; Card point 3: the stamps a change to a transition invalidates.
   [:impact/obligations-on-a-transition
    (fn []
      (let [d (@#'tt/db)
            cap-on (fn [t] (sort (filter (fn [o] (tt/about? :outbound/message :outbound/capacity o))
                                         (:obligations (trace/impact d :outbound/message t)))))
            admit (cap-on :outbound/admit)
            start (cap-on :outbound/start-send)]
        {:start start :admit admit
         :disjoint? (empty? (keep (set admit) start))}))
    {:start (capacity-steps :outbound/message :outbound/start-send 2)
     :admit (capacity-steps :outbound/message :outbound/admit 4)
     :disjoint? true}]
   [:impact/obligations-on-a-transition-of-another-machine
    #(sort (filter (fn [o] (some (fn [m] (tt/about? m :outbound/capacity o))
                                 [:outbound/message :outbound/unfenced]))
                   (:obligations (trace/impact (@#'tt/db2) :outbound/unfenced
                                               :outbound/start-send))))
    (capacity-steps :outbound/unfenced :outbound/start-send 2)]
   ;; T-d (design 20261205203359-5d213765): unfenced declares only capacity,
   ;; so a law it does not declare has no obligation on its transition, and
   ;; capacity has only the two on that transition.
   [:fact-shape/one-obligation-per-transition
    #(let [d (db-of artifact-unfenced-capacity-compiled bundle-unfenced-violated
                    tt/requirements {})
           on (trace/obligations-on d :outbound/unfenced :outbound/start-send)]
       {:unknown-transition (:obligations (trace/impact (@#'tt/db) :outbound/message
                                                        :outbound/teleport))
        :undeclared-law (set (filter (fn [o] (tt/about? :outbound/unfenced :outbound/fenced-start o)) on))
        :on-transition (sort on)})
    {:unknown-transition #{}
     :undeclared-law #{}
     :on-transition (capacity-steps :outbound/unfenced :outbound/start-send 2)}]
   ;; Card point 2, row :liveness-evidence. L-a: the entry is NOT read from
   ;; [:machines M :invariants L] (a liveness law has none there).
   [:law-level/liveness-entry-supports
    #(liveness-view tt/artifact bundle-liveness-ok)
    {:level :model-checked :established? true :obligations #{:outbound/eventually-terminal}
     :orphans {}}]
   ;; L-b: a non-declaring machine's :ok run does not support it.
   [:law-level/liveness-entry-of-a-non-declaring-machine
    #(liveness-view artifact-single-liveness-declarer bundle-liveness-non-declarer)
    {:level :unproven :established? false :obligations #{:outbound/eventually-terminal}
     :orphans {:model-check #{[:outbound/unfenced :outbound/eventually-terminal]}}}]
   ;; L-c: the mirror entry IS consulted, so a violated run of the declarer
   ;; refutes, though the machine-side liveness entry itself stays :unproven.
   [:law-level/liveness-violated-run-of-the-declarer
    #(liveness-view tt/artifact bundle-liveness-violated-declarer :unproven)
    {:level :refuted :established? false :obligations #{:outbound/eventually-terminal}
     :orphans {}}]
   ;; L-d: a non-declarer's :violated run does not refute it.
   [:law-level/liveness-violated-run-of-a-non-declarer
    ;; the declaring machine's own :ok run still supports the law; the
    ;; non-declarer's violated run only orphans
    #(liveness-view artifact-single-liveness-declarer bundle-liveness-non-declarer-violated)
    {:level :model-checked :established? true :obligations #{:outbound/eventually-terminal}
     :orphans {:model-check #{[:outbound/unfenced :outbound/eventually-terminal]}}}]])

(defonce ^:private harness-lock (Object.))

(defn failures
  "Every failing check of the relation as loaded, as
   {:check id :expected v :actual v} (or :error message). [] when all hold.
   Rebinds var roots of the trace namespace (directly or through its callers)
   under a private lock; do not run this namespace in parallel with another
   namespace that calls the trace relation."
  []
  (locking harness-lock
    (vec (keep (fn [[id thunk expected]]
                 (let [actual (try (thunk)
                                   (catch Exception e {:error (ex-message e)}))]
                   (when (not= expected actual)
                     {:check id :expected expected :actual actual})))
               checks))))

;; -----------------------------------------------------------------------------
;; Wrong relations
;; -----------------------------------------------------------------------------

(defn- replace-rule
  "`trace/rules` with every clause whose head is `head` replaced by `clauses`."
  [head & clauses]
  (vec (concat (remove #(= head (first (first %))) trace/rules) clauses)))

(def ^:private bundle-level @#'trace/bundle-level)

(def ^:private run-supports? @#'trace/run-supports?)

(defn- entry-of [bundle {:keys [subject machine]}]
  (if machine
    (get-in bundle [:machines machine :invariants subject])
    (get-in bundle [:laws subject])))

(defn- drop-violated-runs
  "`bundle` without the :violated runs of the machines `pred` selects."
  [bundle pred]
  (update bundle :model-checks
          #(into {} (remove (fn [[m run]] (and (= :violated (:verdict run)) (pred m)))) %)))

(def wrong-relations
  "[name {var replacement}]: the 17 wrong relations of review round 1, then
   one or more per rule or amendment added since, up to c4, c5 and c8 of
   review round 4."
  [["ignores the hash"
    {#'trace/rules (replace-rule 'on-current '[(on-current ?s ?o) [?s :stamp/obligation ?o]])}]
   ["drops the declared orphan requirement"
    {#'trace/requirement-facts
     (let [f @#'trace/requirement-facts] (fn [a r _] (f a r nil)))}]
   ["established = every law"
    {#'trace/rules (replace-rule 'established '[(established ?l) [?e :law/id ?l]])}]
   ["traced = every requirement"
    {#'trace/rules (replace-rule 'traced '[(traced ?q) [?e :requirement/id ?q]])}]
   ["stale despite a current stamp"
    {#'trace/rules (replace-rule 'stale '[(stale ?o) [?s :stamp/obligation ?o]])}]
   ["traced without established"
    {#'trace/rules (replace-rule 'traced '[(traced ?q) [?l :law/satisfies ?q]])}]
   ["meets ignores the rank"
    {#'trace/rules (replace-rule 'meets '[(meets ?o ?rr) (on-current ?s ?o) [(some? ?rr)]])}]
   [":proven without certificate counts as proven"
    {#'trace/bundle-level
     (fn [b ob] (if (= :proven (:status (entry-of b ob))) :proven (bundle-level b ob)))}]
   ["law entry read from any machine"
    {#'trace/bundle-level
     (fn [b ob]
       (let [m (some (fn [[m e]] (when (get-in e [:invariants (:subject ob)]) m))
                     (sort-by (comp str key) (:machines b)))]
         (bundle-level b (cond-> ob (:machine ob) (assoc :machine m)))))}]
   ["law entry read from the domain-level entry"
    {#'trace/bundle-level (fn [b ob] (bundle-level b (dissoc ob :machine)))}]
   ["one obligation meeting is enough"
    {#'trace/rules (replace-rule 'established
                                 '[(established ?l)
                                   [?e :law/id ?l] [?oe :obligation/subject ?l] [?oe :obligation/id ?o]
                                   (required-rank ?l ?rr) (meets ?o ?rr)])}]
   ["certificates ignored"
    {#'trace/bundle-level (fn [b ob] (bundle-level (dissoc b :certificates) ob))}]
   ["any certificate proves all"
    {#'trace/bundle-level
     (fn [b ob] (if (and (seq (:certificates b)) (entry-of b ob)) :proven (bundle-level b ob)))}]
   ["an unstamped obligation is :proven"
    {#'trace/rules (replace-rule 'ob-rank
                                 '[(ob-rank ?o ?r) (stamp-rank ?o ?r)]
                                 '[(ob-rank ?o ?r) (stale ?o) [(ground -1) ?r]]
                                 '[(ob-rank ?o ?r) [?oe :obligation/id ?o]
                                   (not [?s :stamp/obligation ?o]) [(ground 3) ?r]])}]
   ["every law targets every transition"
    {#'trace/targets-by-law
     (fn [a] (let [ts (set (for [[m mach] (:machines a) t (keys (:transitions mach))] [m t]))]
               (zipmap (keys (:laws a)) (repeat ts))))}]
   ["law-level obligations dropped"
    {#'trace/obligations-of
     (let [f @#'trace/obligations-of] (fn [a] (filter :machine (f a))))}]
   ["T-a: :obligation/transition dropped"
    {#'trace/obligation-facts
     (let [f @#'trace/obligation-facts]
       (fn [module obs] (mapv #(dissoc % :obligation/transition) (f module obs))))}]
   ["extra: model-check status read without its machine or run"
    {#'trace/bundle-level
     (fn [b ob] (if (= :model-checked (:status (entry-of b ob)))
                  :model-checked (bundle-level b ob)))}]
   ["extra: a violated verdict ignored"
    {#'trace/bundle-level
     (fn [b ob] (bundle-level (update b :model-checks update-vals
                                      #(assoc % :verdict :ok))
                              ob))}]
   ;; Review round 2, R2-B1: one wrong relation per clause added in round 1.
   ["N7: a supporting run need not list the law"
    {#'trace/run-supports?
     (fn [b m _law] (let [run (get-in b [:model-checks m])]
                      (boolean (and run (not= :violated (:verdict run))))))}]
   ["N6: a violated run of any machine refutes"
    {#'trace/refuted?
     (fn [b _m law] (boolean (some (fn [[_ run]] (and (= :violated (:verdict run))
                                                     (some #{law} (:laws run))))
                                   (:model-checks b))))}]
   ["N9: orphans ignore :liveness entries"
    {#'trace/orphan-rows
     (let [f @#'trace/orphan-rows]
       (fn [a b r obs]
         (f a (when b (update b :machines update-vals #(dissoc % :liveness))) r obs)))}]
   ;; Amendment 4a.
   ["N10: model-check orphans judged against all domain laws"
    {#'trace/orphan-rows
     (let [f @#'trace/orphan-rows]
       (fn [a b r obs]
         (let [laws (set (keys (:laws a)))]
           (remove (fn [[class subject]]
                     (and (= :model-check class)
                          (let [[m l] subject] (and (some? m) (laws l)))))
                   (f a b r obs)))))}]
   ;; Amendment 1a.
   ["any verdict but :violated supports"
    {#'trace/run-supports?
     (fn [b m law] (let [run (get-in b [:model-checks m])]
                     (boolean (and run (not= :violated (:verdict run))
                                   (some #{law} (:laws run))))))}]
   ;; Amendment 1b.
   ["a law-level obligation is model-checked from any machine's run"
    {#'trace/bundle-level
     (fn [b ob] (bundle-level b (cond-> ob (nil? (:machine ob))
                                  (assoc :declared-by (set (keys (:model-checks b)))))))}]
   ;; Amendment 2a.
   ["a violated run of any machine refutes a law-level obligation"
    {#'trace/bundle-level
     (fn [b ob]
       (if (and (nil? (:machine ob))
                (some (fn [[_ run]] (and (= :violated (:verdict run))
                                         (some #{(:subject ob)} (:laws run))))
                      (:model-checks b)))
         :refuted
         (bundle-level b ob)))}]
   ;; Round 3, nit 1.
   ["W1: :declared-by read from :invariants only"
    {#'trace/obligations-of
     (let [f @#'trace/obligations-of]
       (fn [a]
         (map (fn [ob]
                (if (:machine ob)
                  ob
                  (assoc ob :declared-by
                         (set (for [[m _] (:machines a)
                                    :when (some #{(:subject ob)}
                                                (get-in a [:domain :machines m :invariants]))]
                                m)))))
              (f a))))}]
   ;; Round 3, nit 2.
   ["W7: a law-level obligation ignores the stamp's machine"
    {#'trace/bundle-level
     (fn [b ob]
       (if (:machine ob)
         (bundle-level b ob)
         (let [m (some (fn [m] (when (get-in b [:model-checks m]) m))
                       (sort-by str (:declared-by ob)))]
           (bundle-level (cond-> b
                           (and m (get-in b [:laws (:subject ob) :model-checked]))
                           (assoc-in [:laws (:subject ob) :model-checked :machine] m))
                         ob))))}]
   ;; Symmetry audit of round 3: the refute half of "lists the law".
   ["a violated run refutes laws it does not list"
    {#'trace/refuted?
     (fn [b machines _law]
       (boolean (some (fn [[m run]] (and (contains? machines m)
                                         (= :violated (:verdict run))))
                      (:model-checks b))))}]
   ;; Review round 4, R4-B1: the R+ cells of the law-level clauses.
   ["c4: a violated run never refutes a law-level obligation"
    {#'trace/bundle-level
     (fn [b ob] (bundle-level (cond-> b (nil? (:machine ob)) (drop-violated-runs any?)) ob))}]
   ["c5: the refute side reads the declaring machines from :invariants only"
    {#'trace/obligations-of
     (let [f @#'trace/obligations-of]
       (fn [a]
         (map (fn [ob]
                (if (:machine ob)
                  ob
                  (assoc ob :refute-by
                         (set (for [[m _] (:machines a)
                                    :when (some #{(:subject ob)}
                                                (get-in a [:domain :machines m :invariants]))]
                                m)))))
              (f a))))
     #'trace/bundle-level
     (fn [b ob] (bundle-level (cond-> b (nil? (:machine ob))
                                (drop-violated-runs (complement (:refute-by ob #{}))))
                              ob))}]
   ["c8: only the run of the machine the entry is stamped with refutes"
    {#'trace/bundle-level
     (fn [b ob]
       (let [stamp (get-in b [:laws (:subject ob) :model-checked :machine])]
         (bundle-level (cond-> b (nil? (:machine ob)) (drop-violated-runs #(not= stamp %)))
                       ob)))}]
   ;; Card point 4: a query for the laws no requirement reaches.
   ["unrequired returns every law"
    {#'trace/unrequired
     (fn [db] (set (map first (d/q '[:find ?id :where [?l :law/id ?id]] db))))}]
   ;; Point 1, decided: the entry's status bounds the level, a certificate
   ;; beside a status other than :proven changes nothing (the old clause order).
   ["a certificate beats the status"
    {#'trace/bundle-level
     (fn [b ob] (let [lv (bundle-level b ob)] (if (and (some? lv) (not= :refuted lv) (contains? (:certificates b) (:id ob))) :proven lv)))}]
   ;; Card point 2, L-e: a certificate makes a liveness law :proven.
   ["L-e: a certificate makes a liveness law :proven"
    {#'trace/bundle-level
     (fn [b ob]
       (if (and (= :liveness (:kind ob)) (contains? (:certificates b) (:id ob)))
         :proven
         (bundle-level b ob)))}]
   ;; Review round 5, N3: a :model-checked entry naming no machine falls back
   ;; to the obligation's own machine.
   ["N3: an entry that claims :model-checked but names no machine falls back to its own machine"
    {#'trace/bundle-level
     (fn [b ob]
       (let [e (entry-of b ob)]
         (if (= :model-checked (:status e))
           (bundle-level (assoc-in b [:machines (:machine ob) :invariants (:subject ob)
                                     :model-checked :machine]
                                   (:machine ob))
                         ob)
           (bundle-level b ob))))}]
   ;; Review round 5, N2: a violated run refutes only when an entry exists.
   ["N2: a violated run refutes only when an entry exists"
    {#'trace/bundle-level
     (fn [b ob] (if (nil? (entry-of b ob)) nil (bundle-level b ob)))}]
   ;; Review round 5, N1: no entry at all, yet the obligation's own machine
   ;; runs :ok and lists the law (the `(nil? status) nil` branch).
   ["N1: an :ok run of the obligation's machine supports an obligation with no entry"
    {#'trace/bundle-level
     (fn [b ob]
       (let [lv (bundle-level b ob)]
         (if (and (nil? (entry-of b ob))
                  (some (fn [m] (run-supports? b m (:subject ob)))
                        (if (:machine ob) #{(:machine ob)} (:declared-by ob #{}))))
           :model-checked lv)))}]])

;; Rule 7b: wrong relations for the cells of the clause matrix that no wrong
;; relation above fills. Each breaks one clause in one direction only.

(def ^:private refuted? @#'trace/refuted?)

(def ^:private with-declarer-sets
  "obligations-of, a law-level obligation also carrying :inv-by and
   :live-by (its declarers through :invariants and :liveness) and :any-live
   (every machine declaring some :liveness law)."
  (let [f @#'trace/obligations-of]
    (fn [a]
      (map (fn [ob]
             (if (:machine ob)
               ob
               (let [by (fn [k] (set (for [[m _] (:machines a)
                                           :when (some #{(:subject ob)}
                                                       (get-in a [:domain :machines m k]))]
                                       m)))]
                 (assoc ob :inv-by (by :invariants) :live-by (by :liveness)
                        :any-live (set (for [[m _] (:machines a)
                                             :when (seq (get-in a [:domain :machines m :liveness]))]
                                         m))))))
           (f a)))))

(defn- law-level-support-from
  "bundle-level, a law-level obligation supported only from (`k` ob)."
  [k]
  {#'trace/obligations-of with-declarer-sets
   #'trace/bundle-level
   (fn [b ob]
     (let [lv (bundle-level b ob)]
       (if (or (:machine ob) (= :refuted lv))
         lv
         (bundle-level (drop-violated-runs b (complement (:declared-by ob)))
                       (assoc ob :declared-by (k ob))))))})

(defn- law-level-refute-from
  "bundle-level, a law-level obligation refuted only from (`k` ob)."
  [k]
  {#'trace/obligations-of with-declarer-sets
   #'trace/bundle-level
   (fn [b ob]
     (let [lv (bundle-level b ob)]
       (cond
         (:machine ob) lv
         (= :refuted lv) (bundle-level (drop-violated-runs b (complement (k ob))) ob)
         (refuted? b (k ob) (:subject ob)) :refuted
         :else lv)))})

(defn- drop-ok-run [b machine]
  (update b :model-checks
          #(into {} (remove (fn [[m run]] (and (= m machine) (= :ok (:verdict run))))) %)))

(def matrix-wrong-relations
  "[name {var replacement}]: one wrong relation per matrix cell that the
   wrong relations above leave empty."
  [["M1: a machine obligation is never supported by its own machine's run"
    {#'trace/bundle-level
     (fn [b ob] (bundle-level (cond-> b (:machine ob) (drop-ok-run (:machine ob))) ob))}]
   ["M2 (forged cross-machine stamp): a machine obligation is supported by the run its entry names, of any machine"
    {#'trace/bundle-level
     (fn [b ob]
       (let [lv (bundle-level b ob) e (entry-of b ob) m (get-in e [:model-checked :machine])]
         (if (and (:machine ob) (= :model-checked (:status e)) (not= :refuted lv) m
                  (run-supports? b m (:subject ob)))
           :model-checked lv)))}]
   ["M3: a run supports only the first law it lists"
    {#'trace/run-supports?
     (fn [b m law] (let [run (get-in b [:model-checks m])]
                     (boolean (and run (= :ok (:verdict run)) (= law (first (:laws run)))))))}]
   ["M4: a violated run refutes only the last law it lists"
    {#'trace/refuted?
     (fn [b ms law] (boolean (some (fn [[m run]] (and (contains? ms m) (= :violated (:verdict run))
                                                      (= law (last (:laws run)))))
                                   (:model-checks b))))}]
   ["M5: a law-level obligation is supported only through :liveness declarers"
    (law-level-support-from :live-by)]
   ["M6: a law-level obligation is refuted only through :liveness declarers"
    (law-level-refute-from :live-by)]
   ["M7: any machine with a :liveness list supports a law-level obligation"
    (law-level-support-from #(into (:declared-by %) (:any-live %)))]
   ["M8: any machine with a :liveness list refutes a law-level obligation"
    (law-level-refute-from #(into (:declared-by %) (:any-live %)))]
   ["M9: an :ok verdict does not support"
    {#'trace/run-supports? (constantly false)}]
   ["M10: any verdict but :ok refutes"
    {#'trace/refuted?
     (fn [b ms law] (boolean (some (fn [[m run]] (and (contains? ms m) (not= :ok (:verdict run))
                                                      (some #{law} (:laws run))))
                                   (:model-checks b))))}]
   ["M11: a law-level obligation needs an :ok run of every declarer"
    {#'trace/bundle-level
     (fn [b ob] (let [lv (bundle-level b ob)]
                  (if (and (nil? (:machine ob)) (= :model-checked lv)
                           (not-every? #(run-supports? b % (:subject ob)) (:declared-by ob)))
                    :unproven lv)))}]
   ["M12: the stamped machine's violated run refutes, declarer or not"
    {#'trace/bundle-level
     (fn [b ob] (let [m (get-in b [:laws (:subject ob) :model-checked :machine])]
                  (if (and (nil? (:machine ob)) m (refuted? b #{m} (:subject ob)))
                    :refuted (bundle-level b ob))))}]
   ["M13: a supporting run lifts any claim to :model-checked"
    {#'trace/bundle-level
     (fn [b ob] (let [lv (bundle-level b ob) m (get-in (entry-of b ob) [:model-checked :machine])]
                  (if (and (:machine ob) (#{:tested :unproven} lv) (= m (:machine ob))
                           (run-supports? b m (:subject ob)))
                    :model-checked lv)))}]
   ["M14: a :model-checked claim counts at most :tested"
    {#'trace/bundle-level (fn [b ob] (let [lv (bundle-level b ob)] (if (= :model-checked lv) :tested lv)))}]
   ["M15: only a :model-checked claim can be refuted"
    {#'trace/bundle-level
     (fn [b ob] (let [lv (bundle-level b ob)]
                  (if (and (= :refuted lv) (not= :model-checked (:status (entry-of b ob))))
                    (bundle-level (drop-violated-runs b any?) ob) lv)))}]
   ["M16: a certificate overrides a violated run"
    {#'trace/bundle-level
     (fn [b ob] (if (contains? (:certificates b) (:id ob)) :proven (bundle-level b ob)))}]
   ["M17: a :refuted stamp counts on any hash"
    {#'trace/rules (conj trace/rules '[(ob-rank ?o ?r) [?s :stamp/obligation ?o]
                                       [?s :stamp/level :refuted] [(ground -2) ?r]])}]
   ;; Card point 3, the cells of row :obligation-on-transition.
   ["T-b: obligations-on returns every obligation of the law, not only those on the transition"
    {#'trace/obligations-on
     (fn [db m t]
       (set (d/q '[:find [?oid ...] :in $ ?tid
                   :where [?e :law/targets ?tid] [?e :law/id ?l]
                   [?o :obligation/subject ?l] [?o :obligation/id ?oid]]
                 db [m t])))}]
   ["T-c: obligations-on ignores the machine"
    {#'trace/obligations-on
     (fn [db _m t]
       (set (d/q '[:find [?oid ...] :in $ ?t
                   :where [?tr :transition/name ?t] [?tr :transition/id ?tid]
                   [?o :obligation/transition ?tid]
                   [?o :obligation/id ?oid]]
                 db t)))}]
   ["T-d: obligations-on ignores the transition"
    {#'trace/obligations-on
     (fn [db m _t]
       (set (d/q '[:find [?oid ...] :in $ ?m
                   :where [?tr :transition/machine ?m] [?tr :transition/id ?tid]
                   [?o :obligation/transition ?tid]
                   [?o :obligation/id ?oid]]
                 db m)))}]
   ;; Card point 2, the cells of row :liveness-evidence.
   ["L-a: a liveness law's entry is read from [:machines M :invariants L]"
    {#'trace/bundle-level
     (fn [b ob]
       (if (= :liveness (:kind ob))
         (bundle-level b (assoc ob :machine (first (sort-by str (:declared-by ob)))))
         (bundle-level b ob)))}]
   ["L-b: any machine's :ok run supports a liveness law"
    {#'trace/bundle-level
     (fn [b ob]
       (if (= :liveness (:kind ob))
         (when-let [m (some (fn [[m run]] (when (= :ok (:verdict run))
                                           (when (some #{(:subject ob)} (:laws run)) m)))
                            (:model-checks b))]
           (bundle-level (assoc-in b [:laws (:subject ob) :model-checked :machine] m) ob))
         (bundle-level b ob)))}]
   ["L-c: the mirror entry of a liveness law is never consulted"
    ;; whatever the run says, only the mirror entry's own :refuted key (which
    ;; hive-domain 0.2.24 never writes for a liveness law) may refute
    {#'trace/bundle-level
     (fn [b ob]
       (let [lv (bundle-level b ob)
             entry (get-in b [:laws (:subject ob)])]
         (if (and (= :liveness (:kind ob)) (= :refuted lv)
                  (not (contains? entry :refuted)))
           (or (:status entry) :unproven)
           lv)))}]
   ["L-d: any :violated run refutes a liveness law"
    {#'trace/refuted?
     (fn [b _machines law]
       (boolean (some (fn [[_ run]] (and (= :violated (:verdict run))
                                         (some #{law} (:laws run))))
                      (:model-checks b))))}]
   ;; Item 6a, the two crossed-stamp relations.
   ["the entry's :model-checked :machine wins over the run's"
    {#'trace/bundle-level
     (fn [b ob]
       (if (:machine ob)
         (bundle-level b (assoc ob :machine (:machine (:model-checked (entry-of b ob)))))
         (bundle-level b ob)))}]
   ["the entry's :refuted :machine decides refutation"
    {#'trace/bundle-level
     (fn [b ob]
       (let [lv (bundle-level b ob)
             m (:machine (:refuted (entry-of b ob)))]
         (cond
           (nil? m) lv
           (refuted? b #{m} (:subject ob)) :refuted
           (= :refuted lv) (bundle-level (drop-violated-runs b any?) ob)
           :else lv)))}]
   ;; Item 6a: the fallback half. Once a crossed :model-checked stamp fails,
   ;; the entry must still reach its own :tested; a relation that answers
   ;; :unproven instead loses capacity's test evidence.
   ["a crossed :model-checked stamp falls to :unproven, dropping the entry's :tested"
    {#'trace/bundle-level
     (fn [b ob]
       (let [lv (bundle-level b ob)
             e (entry-of b ob)
             crossed? (and (:machine ob) (some? (:machine (:model-checked e)))
                           (not= (:machine ob) (:machine (:model-checked e))))]
         (if (and crossed? (= :tested lv)) :unproven lv)))}]
   ["M18: a :refuted stamp is never current"
    {#'trace/rules (replace-rule 'stamp-rank
                                 '[(stamp-rank ?o ?r)
                                   (on-current ?s ?o) [?s :stamp/level ?lv]
                                   [(not= ?lv :refuted)] [?le :level/id ?lv] [?le :level/rank ?r]])}]])

(defn- cell [checks wrong] {:checks checks :wrong wrong})

(def clause-matrix
  "Rule 7b. One row per clause of trace.clj that restricts which rows support
   or refute; four cells: :s+ supports when the clause holds, :s- does not
   support when it fails, :r+ refutes when it holds, :r- does not refute when
   it fails."
  [[:run-of-this-machine "machine obligation: only its own machine's run"
    {:s+ (cell [:established/base] ["M1: a machine obligation is never supported by its own machine's run"])
     :s- (cell [:established/two-machines :established/two-machines-forged-crossed-stamp
                :levels/claimed-model-checked-without-a-machine
                :levels/crossed-model-checked-stamp-does-not-support]
               ["M2 (forged cross-machine stamp): a machine obligation is supported by the run its entry names, of any machine"
                "extra: model-check status read without its machine or run"
                "N3: an entry that claims :model-checked but names no machine falls back to its own machine"
                "the entry's :model-checked :machine wins over the run's"
                "a crossed :model-checked stamp falls to :unproven, dropping the entry's :tested"])
     :r+ (cell [:levels/violated] ["extra: a violated verdict ignored"])
     :r- (cell [:established/violated-run-of-another-machine :levels/violated-run-of-another-machine]
               ["N6: a violated run of any machine refutes"])}]
   [:run-lists-the-law "the run lists the law"
    {:s+ (cell [:established/base] ["M3: a run supports only the first law it lists"])
     :s- (cell [:levels/run-must-list-the-law :established/run-must-list-the-law]
               ["N7: a supporting run need not list the law"])
     :r+ (cell [:levels/violated] ["M4: a violated run refutes only the last law it lists"])
     :r- (cell [:levels/violated-run-refutes-only-the-laws-it-lists]
               ["a violated run refutes laws it does not list"])}]
   [:declarer-through-invariants "law-level: a machine declaring the law in :invariants"
    {:s+ (cell [:law-level/violated-run-of-a-non-declaring-machine]
               ["M5: a law-level obligation is supported only through :liveness declarers"])
     :s- (cell [:levels/law-level-run-of-a-non-declaring-machine :law-level/stamped-by-a-non-declaring-machine]
               ["a law-level obligation is model-checked from any machine's run"])
     :r+ (cell [:law-level/violated-run-of-the-invariant-declarer-refutes]
               ["M6: a law-level obligation is refuted only through :liveness declarers"])
     :r- (cell [:law-level/violated-run-of-a-non-declaring-machine
                :law-level/only-a-violated-run-of-a-non-declaring-machine]
               ["a violated run of any machine refutes a law-level obligation"])}]
   [:declarer-through-liveness "law-level: a machine declaring the law in :liveness"
    {:s+ (cell [:law-level/declared-in-liveness] ["W1: :declared-by read from :invariants only"])
     :s- (cell [:law-level/liveness-stamped-by-a-non-declaring-machine]
               ["M7: any machine with a :liveness list supports a law-level obligation"])
     :r+ (cell [:law-level/violated-run-of-the-liveness-declarer-refutes]
               ["c5: the refute side reads the declaring machines from :invariants only"
                "c4: a violated run never refutes a law-level obligation"])
     :r- (cell [:law-level/violated-run-of-a-non-declarer-beside-a-liveness-declarer
                :law-level/violated-run-of-a-liveness-non-declarer]
               ["M8: any machine with a :liveness list refutes a law-level obligation"])}]
   [:verdict "support needs :ok, refutation needs :violated"
    {:s+ (cell [:established/base] ["M9: an :ok verdict does not support"])
     :s- (cell [:established/timeout-run-supports-nothing :levels/run-without-verdict-supports-nothing]
               ["any verdict but :violated supports"])
     :r+ (cell [:levels/violated :levels/violated-run-refutes-only-the-laws-it-lists]
               ["extra: a violated verdict ignored"])
     :r- (cell [:established/timeout-run-supports-nothing :levels/run-without-verdict-supports-nothing]
               ["M10: any verdict but :ok refutes"])}]
   [:stamped-machine-against-any-declarer "rule 2b: support from the stamped declarer, refutation from any declarer"
    {:s+ (cell [:law-level/ok-run-of-the-stamped-declarer-supports]
               ["M11: a law-level obligation needs an :ok run of every declarer"])
     :s- (cell [:law-level/ok-run-of-an-unstamped-declarer-does-not-support]
               ["W7: a law-level obligation ignores the stamp's machine"])
     :r+ (cell [:law-level/violated-run-of-an-unstamped-declarer-refutes]
               ["c8: only the run of the machine the entry is stamped with refutes"])
     :r- (cell [:law-level/violated-run-of-a-stamped-non-declarer]
               ["M12: the stamped machine's violated run refutes, declarer or not"])}]
   [:claimed-model-checked "the entry claims :model-checked (else :tested or :unproven stands)"
    {:s+ (cell [:levels/partial-certificates-model-checked] ["M14: a :model-checked claim counts at most :tested"])
     :s- (cell [:levels/claimed-tested-with-a-supporting-run :levels/no-entry-at-all]
               ["M13: a supporting run lifts any claim to :model-checked"
                "N1: an :ok run of the obligation's machine supports an obligation with no entry"])
     :r+ {:not-applicable "the claim does not restrict refutation; row :refutation-overrides-the-entry holds it"}
     :r- {:not-applicable "the claim does not restrict refutation; row :refutation-overrides-the-entry holds it"}}]
   [:certificate ":proven counts only with a certificate for this obligation"
    {:s+ (cell [:levels/proven-with-certificates] ["certificates ignored"])
     :s- (cell [:levels/proven-without-certificate :established/partial-certificates
                :levels/unproven-status-bounds-the-certificates
                :levels/model-checked-status-bounds-the-certificates
                :levels/tested-status-bounds-the-certificates
                :levels/absent-entry-ignores-the-certificates
                :levels/liveness-certificate-does-not-prove]
               [":proven without certificate counts as proven" "any certificate proves all"
                "a certificate beats the status"
                "L-e: a certificate makes a liveness law :proven"])
     :r+ (cell [:levels/violated-beats-certificates] ["M16: a certificate overrides a violated run"])
     :r- {:not-applicable "a missing certificate never refutes; it only lowers :proven to :unproven (:s-)"}}]
   [:refutation-overrides-the-entry "rule 2: a refuting run refutes whatever the entry says"
    {:s+ {:not-applicable "this clause decides refutation only"}
     :s- {:not-applicable "this clause decides refutation only"}
     :r+ (cell [:levels/violated-refutes-whatever-the-entry-claims
                :levels/violated-refutes-an-absent-entry
                :law-level/violated-refutes-an-absent-entry
                :levels/crossed-refuted-stamp-changes-nothing]
               ["M15: only a :model-checked claim can be refuted"
                "N2: a violated run refutes only when an entry exists"
                "the entry's :refuted :machine decides refutation"])
     :r- {:not-applicable "when no refuting run exists the entry decides; the R- cells of the run rows hold it"}}]
   [:obligation-on-transition "the fact records which transition an obligation sits on"
    {:s+ (cell [:impact/obligations-on-a-transition]
               ["T-a: :obligation/transition dropped"
                "T-b: obligations-on returns every obligation of the law, not only those on the transition"])
     :s- (cell [:impact/obligations-on-a-transition-of-another-machine]
               ["T-c: obligations-on ignores the machine"])
     :r+ (cell [:fact-shape/one-obligation-per-transition]
               ["T-d: obligations-on ignores the transition"])
     :r- {:not-applicable "the fact carries no verdict, so it has no refute half; the stamp rows hold it"}}]
   [:liveness-evidence "a liveness law's evidence is the [:laws L] mirror of a [:machines M :liveness L] entry, and only a declaring machine's run moves it"
    {:s+ (cell [:law-level/liveness-entry-supports]
               ["L-a: a liveness law's entry is read from [:machines M :invariants L]"])
     :s- (cell [:law-level/liveness-entry-of-a-non-declaring-machine
                :levels/liveness-no-entry]
               ["L-b: any machine's :ok run supports a liveness law"
                "law-level obligations dropped"])
     :r+ (cell [:law-level/liveness-violated-run-of-the-declarer]
               ["L-c: the mirror entry of a liveness law is never consulted"])
     :r- (cell [:law-level/liveness-violated-run-of-a-non-declarer]
               ["L-d: any :violated run refutes a liveness law"])}]
   [:current-hash "a stamp counts only on the current spec hash"
    {:s+ (cell [:established/base :traced/base :stale/base] ["stale despite a current stamp"])
     :s- (cell [:established/old-hash :stale/old-hash] ["ignores the hash"])
     :r+ (cell [:levels/violated] ["M18: a :refuted stamp is never current"])
     :r- (cell [:levels/violated-on-an-old-hash-is-stale] ["M17: a :refuted stamp counts on any hash"])}]])

(defn- cell-failures
  "The failing checks among `ids`, as `failures` gives them."
  [ids]
  (let [ids (set ids)]
    (vec (keep (fn [[id thunk expected]]
                 (when (ids id)
                   (let [actual (try (thunk) (catch Exception e {:error (ex-message e)}))]
                     (when (not= expected actual) id))))
               checks))))

(defn matrix-table
  "One row per cell of `clause-matrix`: {:row :cell :checks :wrong
   [[name killed-count]] :problems [...]} or {:row :cell :not-applicable
   reason}. A problem is an empty cell, an unknown check id, an unknown
   wrong relation, or one not killed by a check of its own cell.
   Rebinds var roots of the trace namespace (directly or through its callers)
   under a private lock; do not run this namespace in parallel with another
   namespace that calls the trace relation."
  []
  (locking harness-lock
    (let [check-ids (set (map first checks))
          wrong (into {} (concat wrong-relations matrix-wrong-relations))]
      (vec (for [[row _ cells] clause-matrix
                 k [:s+ :s- :r+ :r-]
                 :let [{:keys [checks not-applicable] ws :wrong :as c} (get cells k)]]
             (if not-applicable
               {:row row :cell k :not-applicable not-applicable}
               (let [killed (for [w ws]
                              [w (when-let [redefs (wrong w)]
                                   (count (with-redefs-fn redefs #(cell-failures checks))))])]
                 {:row row :cell k :checks checks :wrong (vec killed)
                  :problems (cond-> []
                              (or (nil? c) (empty? checks) (empty? ws)) (conj :empty)
                              (seq (remove check-ids checks))
                              (conj [:unknown-checks (vec (remove check-ids checks))])
                              :always
                              (into (for [[w n] killed :when (not (pos? (or n 0)))]
                                      (if (nil? n) [:unknown-wrong w] [:not-killed-in-cell w]))))})))))))

(defn kill-table
  "[{:wrong name :killed-by [check ids]}] for every wrong relation.
   Rebinds var roots of the trace namespace (directly or through its callers)
   under a private lock; do not run this namespace in parallel with another
   namespace that calls the trace relation."
  []
  (locking harness-lock
    (mapv (fn [[nm redefs]]
            {:wrong nm
             :killed-by (mapv :check (with-redefs-fn redefs failures))})
          wrong-relations)))

;; -----------------------------------------------------------------------------
;; Tests
;; -----------------------------------------------------------------------------

(deftest law-level-needs-a-declaring-machine
  (testing "amendment 1b: the message run lists live-bounded, which message does not declare"
    (is (evidence/valid? bundle-law-level-listed))
    (is (= [] (evidence/audit bundle-law-level-listed)))
    (let [d (db-of artifact-law-level bundle-law-level-listed {} {})]
      (testing "the law is not model-checked from that run"
        (is (= :unproven (get (trace/law-levels d) :outbound/live-bounded)))
        (is (= #{:outbound/capacity :outbound/fenced-start} (trace/established d))))
      (testing "the row is reported once, as an orphan"
        (is (= {:model-check #{[:outbound/message :outbound/live-bounded]}}
               (trace/orphans d)))))))

(deftest a-violated-run-of-a-declaring-machine-refutes
  (testing "amendment 2b: the inputs of R4-B1 are real, valid, unaudited bundles"
    (doseq [b [bundle-message-liveness-violated bundle-both-declare-unstamped-violated]]
      (is (evidence/valid? b))
      (is (= [] (evidence/audit b)))))
  (testing "the two-declarer entry is stamped with message, whose run is :ok"
    (is (= :outbound/message
           (get-in bundle-both-declare-unstamped-violated
                   [:laws :outbound/live-eventually :model-checked :machine])))))

(deftest the-forged-crossed-stamp-is-flagged-by-audit
  (testing "since hive-domain 0.4.1 the Bundle schema itself refuses M2's input: a stamp names its own machine"
    (is (not (evidence/valid? forged-crossed-unfenced))))
  (testing "the real bundle has no cross-machine stamp and nothing to audit"
    (is (= [] (evidence/audit tt/bundle2))))
  (testing "audit reports exactly the forged entry: its own machine's runs support no :model-checked"
    (is (= [{:path [:machines :outbound/unfenced :invariants :outbound/fenced-start]
             :claimed :model-checked :supported :unproven}]
           (evidence/audit forged-crossed-unfenced)))))

(deftest the-relation-passes-every-check
  (is (= [] (failures))))

(deftest every-wrong-relation-is-killed
  (let [table (kill-table)]
    (is (= 38 (count table)))
    (doseq [{:keys [wrong killed-by]} table]
      (testing wrong
        (is (seq killed-by) (str wrong " survives every check"))))))

(deftest the-clause-matrix-is-closed
  (testing "rule 7b: every cell names checks and wrong relations its own checks kill"
    (let [table (matrix-table)]
      (is (= 48 (count table)))
      (doseq [{:keys [row cell wrong problems not-applicable]} table]
        (println (format "%-38s %-3s %s" row cell
                         (or (some->> not-applicable (str "n/a: "))
                             (pr-str (mapv second wrong)))))
        (testing (str row " " cell)
          (if not-applicable
            (is (and (string? not-applicable) (seq not-applicable)))
            (is (= [] problems))))))))
