(ns hive-knowledge.cbc.trace
  "The trace relation of one compiled hive-domain artifact and its evidence
   bundle, as Datascript facts (plan CbC kit, section D4).

   Pure: `facts-of` turns data into transaction data; the rules are plain rule
   vectors held in vars; every query takes the db alone, which holds the
   CURRENT spec hash of each module. No store, no global db.

   Facts (one entity per map, ids are the domain's own keywords):
     level        {:level/id :tested :level/rank 1}           the lattice
     law          {:law/id L :law/kind K :law/required LV
                   :law/targets #{T} :law/satisfies #{R}}
     transition   {:transition/id T :transition/machine M}
     requirement  {:requirement/id R}
     obligation   {:obligation/id O :obligation/subject L
                   :obligation/module M :obligation/transition T?}
     current      {:current/module M :current/hash H}      one per module
     stamp        {:stamp/id \"O@hash\" :stamp/obligation O
                   :stamp/level LV :stamp/hash H}

   Where they come from:
   - law, kind: `(:laws artifact)`.
   - transition: `(:transitions machine)` of every compiled machine.
   - targets: a law listed in a machine's declared :invariants or :liveness
     targets every transition of that machine.
   - obligation: `[:machines M :ansatz :obligations]` (subject `:invariant`,
     transition `:transition`) plus `hive-domain.proof/obligations` (law-level
     obligations, id = the law id), plus one law-level obligation per law of
     kind :liveness whose declaring machines are non-empty.
   - stamp: the bundle entry of the subject law, `[:machines M :invariants L]`
     for a machine obligation, `[:laws L]` for a law-level one (liveness
     included: its entry is the mirror of `[:machines M :liveness L]`); its
     `:status` is the level, `:spec-hash` the hash. `:proven` is kept only for
     an obligation whose id has a certificate in `:certificates`, and never
     for a liveness obligation.
   - requirement, satisfies: the side map `requirements` {law-id #{req-id}},
     the only source. The law's own `:satisfies` (a vector of strings in the
     LawDef schema of hive-domain 0.3.2) is not read.

   Not traced yet (plan 20261203194939-6b7049c4 section D4): the carto facts
   `code(F)` a symbol, `implements(F, T or operation)` and `covers(X, T)` that
   the untraced-code and gap queries want. Nothing here names them and no
   fixture carries a carto attribute, so they get no row and no check. The
   fact a later slice needs first is a symbol-to-transition link, and
   `:transition/name` with `:transition/machine` are the only join keys it can
   use today."
  (:require [datascript.core :as d]
            [hive-domain.evidence :as ev]
            [hive-domain.proof :as proof]))

;; -----------------------------------------------------------------------------
;; Level lattice
;; -----------------------------------------------------------------------------

(def levels
  "Assurance levels, weakest first. Below :unproven: `:stale` (a stamp on
   another spec hash), `:refuted` (a violated model-check run names the law)
   and `:unknown` (a bundle status outside this lattice). None of the three
   ever meets a required level."
  [:unknown :refuted :stale :unproven :tested :model-checked :proven])

(def rank
  "Level -> integer rank: :unknown -3, :refuted -2, :stale -1, :unproven 0
   ... :proven 3."
  (zipmap levels (range -3 (- (count levels) 3))))

(def level-of
  "Rank -> level."
  (zipmap (vals rank) (keys rank)))

(def default-required
  "Level a law requires when nothing says otherwise."
  :tested)

;; -----------------------------------------------------------------------------
;; Schema
;; -----------------------------------------------------------------------------

(def schema
  "Datascript schema of the trace facts. No attribute is a ref: a fact names
   another by the value of its id."
  {:level/id       {:db/unique :db.unique/identity}
   :law/id         {:db/unique :db.unique/identity}
   :law/targets    {:db/cardinality :db.cardinality/many}
   :law/satisfies  {:db/cardinality :db.cardinality/many}
   :transition/id  {:db/unique :db.unique/identity}
   :requirement/id {:db/unique :db.unique/identity}
   :obligation/id  {:db/unique :db.unique/identity}
   :stamp/id       {:db/unique :db.unique/identity}
   :orphan/id      {:db/unique :db.unique/identity}
   :current/module {:db/unique :db.unique/identity}})

;; -----------------------------------------------------------------------------
;; Facts
;; -----------------------------------------------------------------------------

(defn- level-facts []
  (mapv (fn [lv] {:level/id lv :level/rank (rank lv)}) levels))

(defn- transition-facts [artifact]
  (vec (for [[machine-id machine] (:machines artifact)
             [t-id _] (:transitions machine)]
         {:transition/id [machine-id t-id]
          :transition/name t-id
          :transition/machine machine-id})))

(defn- targets-by-law
  "law id -> #{[machine transition]}: each law declared in a machine's
   :invariants or :liveness targets every transition of THAT machine."
  [artifact]
  (apply merge-with into {}
         (for [[machine-id machine] (:machines artifact)
               :let [declared (get-in artifact [:domain :machines machine-id])
                     ts (set (map (fn [t] [machine-id t]) (keys (:transitions machine))))]
               law-id (concat (:invariants declared) (:liveness declared))]
           {law-id ts})))

(defn- law-facts [artifact requirements required]
  (let [targets (targets-by-law artifact)]
    (vec (for [[law-id law] (:laws artifact)]
           (cond-> {:law/id law-id
                    :law/kind (:kind law)
                    :law/required (get required law-id default-required)}
             (seq (targets law-id)) (assoc :law/targets (set (targets law-id)))
             (seq (get requirements law-id))
             (assoc :law/satisfies (set (get requirements law-id))))))))

(defn- requirement-facts
  "Every requirement id named anywhere: in `declared` and in `requirements`,
   including those mapped only to an undeclared law (an orphan, which can
   never be traced and so stays unsatisfied)."
  [artifact requirements declared]
  (let [ids (into (set declared) (mapcat val) requirements)
        laws (set (keys (:laws artifact)))
        undeclared (into #{} (comp (remove (comp laws key)) (mapcat val)) requirements)]
    (mapv (fn [r] (cond-> {:requirement/id r}
                    (undeclared r) (assoc :requirement/undeclared-law true)))
          (sort-by str ids))))

(def no-hash
  "The hash a stamp carries when its bundle has no :spec-hash; it never
   equals a real hash, so such a stamp is stale."
  "none")

(defn- module-of
  "The module an artifact's facts belong to: its domain id."
  [artifact]
  (get-in artifact [:domain :domain/id]))

(defn- current-facts [artifact]
  [{:current/module (module-of artifact)
    :current/hash (ev/spec-hash (:domain artifact))}])

(def ^:private liveness-kinds
  "Law kinds whose law-level obligation is a liveness obligation."
  #{:liveness :leads-to :always-eventually})

(defn- declared-by
  "The compiled machines of `artifact` that declare `law-id` in :invariants or
   :liveness."
  [artifact law-id]
  (set (for [[machine-id _] (:machines artifact)
             :let [declared (get-in artifact [:domain :machines machine-id])]
             :when (some #{law-id} (concat (:invariants declared) (:liveness declared)))]
         machine-id)))

(defn obligations-of
  "Every obligation of `artifact` as {:id :subject :transition? :machine? :kind?},
   plus, for a law-level obligation, :declared-by: the set of compiled
   machines that declare the law in :invariants or :liveness (the only
   machines whose run may model-check it).

   Law-level obligations: one per id of `hive-domain.proof/obligations`, and
   one per law of a liveness kind (:liveness, :leads-to, :always-eventually)
   with a declaring machine. A law of a liveness kind has exactly one
   law-level obligation, carrying :kind :liveness, whichever of the two
   sources yields it."
  [artifact]
  (let [proof-ids (map first (proof/obligations artifact))
        liveness? (fn [law-id] (contains? liveness-kinds (get-in artifact [:laws law-id :kind])))]
    (concat
     (for [[_ machine] (:machines artifact)
           [o-id o] (get-in machine [:ansatz :obligations])]
       (cond-> {:id o-id :subject (:invariant o) :machine (:machine o)}
         (:transition o) (assoc :transition (:transition o))))
     (for [law-id proof-ids]
       (cond-> {:id law-id :subject law-id :declared-by (declared-by artifact law-id)}
         (liveness? law-id) (assoc :kind :liveness)))
     (for [[law-id _] (:laws artifact)
           :when (and (liveness? law-id) (not (some #{law-id} proof-ids)))
           :let [by (declared-by artifact law-id)]
           :when (seq by)]
       {:id law-id :subject law-id :kind :liveness :declared-by by}))))

(defn- runs-of
  "The runs of one model-check result: the result itself and, when it has
   one, its :recheck, the run of the same machine without the laws the
   first run refuted."
  [result]
  (cons result (some-> (:recheck result) list)))

(defn- run-supports?
  "True when a run of the bundle's model-check result for `machine` (the
   result itself or its :recheck) has verdict :ok and lists `law`. Any other
   verdict, or none, gives no support."
  [bundle machine law]
  (boolean (some (fn [run]
                   (and (= :ok (:verdict run))
                        (some #{law} (:laws run))))
                 (runs-of (get-in bundle [:model-checks machine])))))

(defn- refuted-laws
  "The laws a :violated `run` refutes: the laws its :violated list names,
   plus every law it lists that `recheck` (its run again without the laws it
   refuted; nil for none) does not list again."
  [run recheck]
  (into (set (:violated run)) (remove (set (:laws recheck))) (:laws run)))

(defn- refuted?
  "True when a :violated run of a machine in `machines` refutes `law`
   (`refuted-laws`): the model-check result, read against its :recheck, or
   the :recheck itself. `machines` is #{machine} for a machine
   obligation and the :declared-by set for a law-level one, the same
   machines whose run may support it (amendment 2a): a :violated run of any
   other machine refutes nothing and is only an orphan."
  [bundle machines law]
  (boolean (some (fn [[m result]]
                   (and (contains? machines m)
                        (some (fn [[run recheck]]
                                (and (= :violated (:verdict run))
                                     (some #{law} (refuted-laws run recheck))))
                              [[result (:recheck result)] [(:recheck result) nil]])))
                 (:model-checks bundle))))

(defn- bundle-level
  "The level the bundle gives obligation `ob`, or nil when it says nothing.

   The entry's :status is read against what it is about:
   - a :violated run refuting the law (`refuted-laws`; the result or its
     :recheck) makes it :refuted, whatever the entry says, when the run is
     of the obligation's machine (for a law-level
     obligation, of a machine that declares the law). Support and refutation
     read the same machines, so one row is never both evidence and an orphan.
   - :proven counts only with a certificate for THIS obligation; without one
     it is :unproven. A certificate counts only when the entry's status is
     :proven; beside any other status the status decides. A liveness
     obligation (:kind :liveness) is never :proven: its entry is the `[:laws L]`
     mirror, hive-domain never builds a certificate for one, and only a
     declaring machine's run supports or refutes it. A :proven status on
     such an entry gives :unknown, with or without a certificate.
   - :model-checked counts only when the entry's run is of the obligation's
     own machine (for a law-level obligation, of a machine that declares the
     law, so one row is never both evidence and an orphan) and a run in
     `[:model-checks machine]` (the result or its :recheck) has verdict :ok
     and lists the law. Otherwise
     the entry falls back to :tested when it carries test evidence, else
     :unproven.
   - a status outside the lattice is :unknown."
  [bundle {:keys [id subject machine] :as ob}]
  (let [entry (if machine
                (get-in bundle [:machines machine :invariants subject])
                (get-in bundle [:laws subject]))
        status (:status entry)
        run-machine (:machine (:model-checked entry))
        checked? (and run-machine
                      (if machine
                        (= machine run-machine)
                        (contains? (:declared-by ob) run-machine))
                      (run-supports? bundle run-machine subject))]
    (cond
      (refuted? bundle (if machine #{machine} (:declared-by ob #{})) subject) :refuted
      (nil? status) nil
      (and (= :proven status) (not= :liveness (:kind ob)))
      (if (contains? (:certificates bundle) id) :proven :unproven)
      (= :model-checked status) (cond checked? :model-checked
                                      (:tested entry) :tested
                                      :else :unproven)
      (contains? #{:tested :unproven} status) status
      :else :unknown)))

(defn- obligation-facts [module obligations]
  (mapv (fn [{:keys [id subject transition machine]}]
          (cond-> {:obligation/id id :obligation/subject subject :obligation/module module}
            transition (assoc :obligation/transition [machine transition])))
        obligations))

(defn- stamp-facts [bundle obligations]
  (when-let [h (and bundle (or (:spec-hash bundle) no-hash))]
    (vec (for [ob obligations
               :let [lv (bundle-level bundle ob)]
               :when lv]
           {:stamp/id (str (:id ob) "@" h)
            :stamp/obligation (:id ob)
            :stamp/level lv
            :stamp/hash h}))))

(defn- declared-laws
  "machine id -> #{law id} the machine declares in :invariants or :liveness."
  [artifact]
  (into {} (for [[machine-id _] (:machines artifact)
                 :let [declared (get-in artifact [:domain :machines machine-id])]]
             [machine-id (set (concat (:invariants declared) (:liveness declared)))])))

(defn- orphan-rows
  "Every input row that names something the artifact does not declare, as
   [class subject]:
     :requirement-law  [requirement law]   law undeclared
     :bundle-entry     [machine law]       machine undeclared (law nil), law
                                           not declared by that machine, or a
                                           law-level entry of an undeclared
                                           law (machine nil)
     :model-check      [machine law]       same reading, for a run and its
                                           :recheck
     :certificate      obligation id       no such obligation"
  [artifact bundle requirements obligations]
  (let [laws (set (keys (:laws artifact)))
        by-machine (declared-laws artifact)
        machine-rows (fn [machine law-ids]
                       (if-let [declared (by-machine machine)]
                         (for [l law-ids :when (not (declared l))] [machine l])
                         [[machine nil]]))
        ob-ids (set (map :id obligations))]
    (concat
     (for [[law-id reqs] requirements :when (not (laws law-id))
           r reqs]
       [:requirement-law [r law-id]])
     (for [[m entry] (:machines bundle)
           row (machine-rows m (concat (keys (:invariants entry)) (keys (:liveness entry))))]
       [:bundle-entry row])
     (for [[l _] (:laws bundle) :when (not (laws l))]
       [:bundle-entry [nil l]])
     (for [[m result] (:model-checks bundle)
           row (machine-rows m (distinct (mapcat :laws (runs-of result))))]
       [:model-check row])
     (for [[o _] (:certificates bundle) :when (not (ob-ids o))]
       [:certificate o]))))

(defn- orphan-facts [artifact bundle requirements obligations]
  (mapv (fn [[class subject]]
          {:orphan/id (pr-str [class subject])
           :orphan/class class
           :orphan/subject subject})
        (distinct (orphan-rows artifact bundle requirements obligations))))

(defn facts-of
  "Datascript transaction data for the trace relation of `compiled-domain`
   (a `hive-domain.core/compile-domain` artifact) and `evidence-bundle` (a
   `hive-domain.evidence/bundle`, or nil for no evidence).

   `requirements` is {law-id #{requirement-id}}; entries for laws the artifact
   does not declare are ignored. `opts`:
     :requirements  extra requirement ids that no law satisfies (yet)
     :required      {law-id level}, default `default-required`"
  ([compiled-domain evidence-bundle requirements]
   (facts-of compiled-domain evidence-bundle requirements {}))
  ([compiled-domain evidence-bundle requirements {:keys [required] :as opts}]
   (let [obligations (obligations-of compiled-domain)]
     (vec (concat (level-facts)
                  (current-facts compiled-domain)
                  (transition-facts compiled-domain)
                  (requirement-facts compiled-domain requirements (:requirements opts))
                  (law-facts compiled-domain requirements required)
                  (obligation-facts (module-of compiled-domain) obligations)
                  (stamp-facts evidence-bundle obligations)
                  (orphan-facts compiled-domain evidence-bundle requirements
                                obligations))))))

(defn shared-ids
  "{law-id #{module}} of the laws that more than one module of `tx-datas`
   declares. Facts join by id, so such a law would keep one module's
   requirement and be judged by the other's stamps."
  [tx-datas]
  (let [declared (for [facts tx-datas
                       :let [module (some :current/module facts)]
                       law (keep :law/id facts)]
                   {law #{module}})]
    (into {} (filter #(< 1 (count (val %)))) (apply merge-with into {} declared))))

(defn db-of
  "A fresh Datascript db holding `tx-data`, or several tx-data in order, of
   one module or of several. Throws when two modules declare one law."
  [& tx-datas]
  (when-let [ids (not-empty (shared-ids tx-datas))]
    (throw (ex-info "Two modules declare one law" {:error ::shared-ids :ids ids})))
  (reduce #(d/db-with %1 %2) (d/empty-db schema) tx-datas))

;; -----------------------------------------------------------------------------
;; Rules. The CURRENT spec hash is a fact per module, {:current/module M
;; :current/hash H}, which `facts-of` derives as (ev/spec-hash (:domain
;; artifact)); the rules join it through the obligation's module, and no caller
;; passes it.
;; -----------------------------------------------------------------------------

(def rules
  "Datascript rules of the trace relation. ?o, ?l and ?q are the ids of an
   obligation, a law and a requirement, never entities; ?s is a stamp entity.

   (on-current ?s ?o)    stamp ?s is of obligation ?o, on the current hash of
                         ?o's module
   (stamp-rank ?o ?r)    ?o has a current stamp of rank ?r
   (stale ?o)            ?o has a stamp, none of them current
   (ob-rank ?o ?r)       effective rank: current stamp, else -1 when stale,
                         else 0 (no stamp is :unproven)
   (required-rank ?l ?rr) rank law ?l requires
   (meets ?o ?rr)        ?o has a current stamp of rank >= ?rr
   (established ?l)      ?l has at least one obligation and every one meets
                         the law's required rank
   (traced ?q)           every law that satisfies requirement ?q is
                         established, and there is one
   (unsatisfied ?q)      requirement ?q is not traced
   (law-rank ?l ?r)      ?r is the rank of one obligation of ?l, or 0 when ?l
                         has no obligation (min over ?r is the law's level)"
  '[[(on-current ?s ?o)
     [?s :stamp/obligation ?o] [?s :stamp/hash ?h]
     [?oe :obligation/id ?o] [?oe :obligation/module ?m]
     [?c :current/module ?m] [?c :current/hash ?h]]
    [(stamp-rank ?o ?r)
     (on-current ?s ?o) [?s :stamp/level ?lv]
     [?le :level/id ?lv] [?le :level/rank ?r]]
    [(stale ?o)
     [?s :stamp/obligation ?o]
     (not-join [?o] (on-current ?s2 ?o))]
    [(ob-rank ?o ?r)
     (stamp-rank ?o ?r)]
    [(ob-rank ?o ?r)
     (stale ?o) [(ground -1) ?r]]
    [(ob-rank ?o ?r)
     [?oe :obligation/id ?o] (not [?s :stamp/obligation ?o]) [(ground 0) ?r]]
    [(required-rank ?l ?rr)
     [?e :law/id ?l] [?e :law/required ?lv] [?le :level/id ?lv] [?le :level/rank ?rr]]
    [(meets ?o ?rr)
     (stamp-rank ?o ?r) [(>= ?r ?rr)]]
    [(established ?l)
     [?e :law/id ?l] [?oe :obligation/subject ?l]
     (required-rank ?l ?rr)
     (not-join [?l ?rr]
       [?oe2 :obligation/subject ?l] [?oe2 :obligation/id ?o2]
       (not-join [?o2 ?rr] (meets ?o2 ?rr)))]
    [(traced ?q)
     [?e :law/satisfies ?q]
     [?qe :requirement/id ?q]
     (not [?qe :requirement/undeclared-law])
     (not-join [?q]
       [?e2 :law/satisfies ?q] [?e2 :law/id ?l2]
       (not-join [?l2] (established ?l2)))]
    [(req-rank ?q ?r)
     [?e :law/satisfies ?q] [?e :law/id ?l] (law-rank ?l ?r)]
    [(req-rank ?q ?r)
     [?qe :requirement/undeclared-law] [?qe :requirement/id ?q] [(ground -3) ?r]]
    [(unsatisfied ?q)
     [?qe :requirement/id ?q] (not-join [?q] (traced ?q))]
    [(law-rank ?l ?r)
     [?oe :obligation/subject ?l] [?oe :obligation/id ?o] (ob-rank ?o ?r)]
    [(law-rank ?l ?r)
     [?e :law/id ?l] (not [?oe :obligation/subject ?l]) [(ground 0) ?r]]])

;; -----------------------------------------------------------------------------
;; Queries
;; -----------------------------------------------------------------------------

(def queries
  "The relation's views as data: name -> one query over `$` and `%` (the
   `rules`), with no other input. The current hashes are facts of the db."
  '{:established [:find ?id :in $ % :where (established ?id)]
    :traced [:find ?id :in $ % :where (traced ?id)]
    :unsatisfied [:find ?id :in $ % :where (unsatisfied ?id)]
    :stale [:find ?id :in $ % :where (stale ?id)]
    :law-ranks [:find ?id (min ?r) :in $ % :where (law-rank ?id ?r)]
    :requirement-ranks [:find ?id (min ?r) :in $ % :where (req-rank ?id ?r)]})

(defn- ids
  "The ids query `view` of `queries` answers over `db`."
  [db view]
  (into #{} (map first) (d/q (queries view) db rules)))

(defn current-hashes
  "{module hash}: the current spec hash of each module of `db`, the hash of
   the artifact its facts were made from."
  [db]
  (into {} (d/q '[:find ?m ?h :where [?c :current/module ?m] [?c :current/hash ?h]] db)))

(defn established
  "Law ids established on the current hash of their module."
  [db]
  (ids db :established))

(defn traced
  "Requirement ids whose every law is established (and none is undeclared)."
  [db]
  (ids db :traced))

(defn unsatisfied
  "Requirement ids that are not traced."
  [db]
  (ids db :unsatisfied))

(defn unrequired
  "Law ids that satisfy no requirement: the other direction of tracing, the
   code no requirement reaches. A law with no `:law/satisfies` fact."
  [db]
  (set (d/q '[:find [?id ...] :where [?l :law/id ?id] (not [?l :law/satisfies])] db)))

(defn stale
  "Obligation ids stamped only on a hash other than the current one (a
   bundle without a hash included)."
  [db]
  (ids db :stale))

(defn- id-levels [db view]
  (into {} (map (fn [[id r]] [id (level-of r)])) (d/q (queries view) db rules)))

(defn law-levels
  "{law-id level}: the lowest effective level among a law's obligations
   (:unproven for a law with none)."
  [db]
  (id-levels db :law-ranks))

(defn weakest
  "{requirement-id level}: per requirement, the lowest level among the laws
   it maps to; :unknown when one of them is undeclared. A requirement that
   maps to no law has no entry."
  [db]
  (id-levels db :requirement-ranks))

(defn orphans
  "{class #{subject}} of every input row naming something the artifact does
   not declare. Classes: :requirement-law [requirement law], :bundle-entry
   [machine law], :model-check [machine law] (law nil when the machine itself
   is undeclared; machine nil for a law-level entry), :certificate
   obligation-id. Empty map when there is none."
  [db]
  (reduce (fn [acc [class subject]] (update acc class (fnil conj #{}) subject))
          {}
          (d/q '[:find ?c ?s :where [?o :orphan/class ?c] [?o :orphan/subject ?s]] db)))

(defn obligations-on
  "Obligation ids that sit on transition `transition-id` of `machine-id`: the
   stamps a change to that transition invalidates."
  [db machine-id transition-id]
  (set (d/q '[:find [?o ...] :in $ ?t
              :where [?oe :obligation/transition ?t] [?oe :obligation/id ?o]]
            db [machine-id transition-id])))

(defn impact
  "What a change to transition `transition-id` of machine `machine-id`
   touches: the laws that target it, the requirements those laws satisfy, and
   the obligation ids that sit on the transition (the stamps a change to it
   invalidates). A transition's identity is [machine transition]."
  [db machine-id transition-id]
  (let [tid [machine-id transition-id]]
    {:laws (set (d/q '[:find [?l ...] :in $ ?t
                       :where [?e :law/targets ?t] [?e :law/id ?l]]
                     db tid))
     :requirements (set (d/q '[:find [?q ...] :in $ ?t
                               :where [?e :law/targets ?t] [?e :law/satisfies ?q]]
                             db tid))
     :obligations (obligations-on db machine-id transition-id)}))
