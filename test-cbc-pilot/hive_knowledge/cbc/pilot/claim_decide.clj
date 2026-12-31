(ns hive-knowledge.cbc.pilot.claim-decide
  "CBC-PILOT: hive-mcp's kanban claim decision
   `hive-mcp.tools.kanban.claim/decide`, produced end to end by the CbC kit.

   requirements  six requirement ids, one per verdict, as data
   laws          one law per requirement: a closed Expr over the decide
                 argument map `:input` and the result `:refine/ret`
   tree          the refinement tree: two calls by contract (owner-key on the
                 owner and on the holder), then the decide `cond` as a
                 `cond->case` (first true clause wins); Q is the conjunction
                 of the six laws
   generated     `defrefined` expansion of the tree, `(defn decide [input] ...)`,
                 the form checked into hive-mcp with its gensyms numbered;
                 each call names its function by the contract's `:impl`
   bundle        the hive-domain evidence bundle: one law per requirement and
                 one per side condition (its expression is the law's
                 `:assert`, so the spec hash binds what was checked), each
                 `:tested` by an exhaustive check over the finite domain
                 below, never `:proven`
   kernel        hive-ansatz's certificate of the eight refinement rules:
                 its bytes hash to the address hive-domain pins, and each of
                 the eight soundness theorems states exactly the statement of
                 `hive-ansatz.cbc.soundness/statements` and re-verifies
                 (`hive-domain.tools/artifact-verdict`)
   trace         requirement -> law -> side conditions -> stamps -> code, read
                 with the rules of `hive-knowledge.cbc.trace`

   The code checked is hive-mcp's claim.clj at the commit `hive-mcp-pin`
   names (or the file of the system property `cbc.pilot.claim-source`): it
   is loaded into the JVM, so the laws are checked against the decide
   hive-mcp carries, not against the older hive-mcp jar of the test alias.

   The finite domain is the fact sheet's value sets:
   eight owners (nil, two blank strings, two lanes of one coordinator, a second
   coordinator, two lings), thirteen claims (none, or six holders times two
   since values), and nil/false/true for each of steal?, holder-live? and
   same-lineage?: 2808 argument maps.

   `-main` is the one command: it prints the trace report and exits 1 when a
   requirement is unsatisfied, a side condition or law fails, a stamp is not
   `:tested` on proven rules, the rules certificate is not the pinned one or
   one of its eight theorems is absent, misstated or not re-verified, or
   hive-mcp's decide is not the expansion."
  (:require [clojure.java.io :as io]
            [clojure.pprint :as pp]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [hive-domain.core :as domain]
            [hive-domain.evidence :as ev]
            [hive-domain.examples.refine :as rf]
            [hive-domain.expr :as expr]
            [hive-domain.refine.lower :as lower]
            [hive-domain.tools :as tools]
            [hive-knowledge.cbc.trace :as trace]))

;; ---------------------------------------------------------- hive-mcp's code

(def hive-mcp-pin
  "The hive-mcp commit whose claim.clj carries the generated decide (pull
   request 837, decide regenerated with hive-domain 0.4.3)."
  {:repo "hive-agi/hive-mcp"
   :sha "56c0b783c411b58e12546ea6eedb6421d362b3c0"
   :path "src/hive_mcp/tools/kanban/claim.clj"})

(defn claim-source
  "hive-mcp's claim.clj: the file named by the system property
   `cbc.pilot.claim-source`, else the file of `hive-mcp-pin`, fetched once
   into target/cbc-pilot/."
  []
  (if-let [p (System/getProperty "cbc.pilot.claim-source")]
    (io/file p)
    (let [{:keys [repo sha path]} hive-mcp-pin
          f (io/file "target" "cbc-pilot" (str "claim-" sha ".clj"))]
      (when-not (.isFile f)
        (io/make-parents f)
        (with-open [in (io/input-stream
                        (java.net.URL. (str "https://raw.githubusercontent.com/" repo "/" sha "/" path)))]
          (io/copy in f)))
      f)))

(def ^:private loaded-source (atom nil))

(defn load-claim!
  "Load hive-mcp's claim namespace from `claim-source` into this JVM, once
   per file, and return the file."
  []
  (let [f (claim-source)
        path (.getCanonicalPath (io/file f))]
    (when (not= path @loaded-source)
      (load-file path)
      (reset! loaded-source path))
    f))

;; -------------------------------------------------------------- the domain

(defn- v [x] [:var x])

(def owner-keys
  "owner -> `owner-key` of it, over the owners of the domain. The contract of
   the `owner-key` call reads this table; `owner-key-agrees?` checks it
   against hive-mcp's function on every owner."
  {nil nil "" nil "  " nil
   "coordinator:7" "coordinator:7" "coordinator:7-hive" "coordinator:7"
   "coordinator:8" "coordinator:8" "ling-a" "ling-a" "ling-b" "ling-b"})

(def owners (vec (keys owner-keys)))

(def holders ["" "coordinator:7" "coordinator:7-hive" "coordinator:8" "ling-a" "ling-b"])

(def sinces [nil "t1"])

(def claims (into [nil] (for [h holders s sinces] {:owner h :since s})))

(def flags [nil false true])

(def inputs
  "Every decide argument map of the finite domain."
  (vec (for [o owners c claims st flags lv flags ln flags]
         {:claim c :owner o :steal? st :holder-live? lv :same-lineage? ln})))

(def refusals
  "holder -> since -> the refusal map: the bounded `:result` of the `refusal`
   contract (Expr has no map constructor)."
  (reduce (fn [m [h s]] (assoc-in m [h s] {:refused true :holder h :since s}))
          {} (for [h holders s sinces] [h s])))

;; --------------------------------------------------------- requirements

(def requirements
  "Requirement id -> what decide must do. Ids are scoped by the pilot card."
  {"CLAIM-R1" "No known owner (nil or blank): :skip, nothing recorded or checked."
   "CLAIM-R2" "A known owner and no claim holder: :take."
   "CLAIM-R3" "The owner holds the claim under its owner key, or works in the holder's lineage: :keep."
   "CLAIM-R4" "A foreign holder (not the owner, not its lineage) and steal? truthy: :steal."
   "CLAIM-R5" "A foreign holder, no steal, holder-live? exactly false: :reclaim."
   "CLAIM-R6" "A foreign holder, no steal, holder not known dead: refused, echoing the raw holder and since."})

;; ------------------------------------------------------------------ laws

(def ret (v rf/ret-var))
(def owner-in [:get (v :input) :owner])
(def holder-in [:get [:get (v :input) :claim] :owner])
(def since-in [:get [:get (v :input) :claim] :since])

(defn- truthy
  "Clojure truthiness of `e`, as two decided comparisons: Expr's Kleene
   `:and`/`:or` would read a nil flag as undecided."
  [e]
  [:and [:not= e nil] [:not= e false]])

(def O [:get owner-keys owner-in])
(def H [:get owner-keys holder-in])
(def lineage (truthy [:get (v :input) :same-lineage?]))
(def steal (truthy [:get (v :input) :steal?]))
(def dead [:= [:get (v :input) :holder-live?] false])
(def foreign [:and [:not= O nil] [:not= H nil] [:not= O H] [:not lineage]])

(def laws
  "Law id -> {:satisfies [requirement] :assert Expr}."
  {:claim.decide/skip-without-owner
   {:satisfies ["CLAIM-R1"] :assert [:implies [:= O nil] [:= ret :skip]]}
   :claim.decide/take-unclaimed
   {:satisfies ["CLAIM-R2"] :assert [:implies [:and [:not= O nil] [:= H nil]] [:= ret :take]]}
   :claim.decide/keep-own
   {:satisfies ["CLAIM-R3"]
    :assert [:implies [:and [:not= O nil] [:not= H nil] [:or [:= O H] lineage]] [:= ret :keep]]}
   :claim.decide/steal-on-request
   {:satisfies ["CLAIM-R4"] :assert [:implies [:and foreign steal] [:= ret :steal]]}
   :claim.decide/reclaim-dead
   {:satisfies ["CLAIM-R5"] :assert [:implies [:and foreign [:not steal] dead] [:= ret :reclaim]]}
   :claim.decide/refuse-live-foreign
   {:satisfies ["CLAIM-R6"]
    :assert [:implies [:and foreign [:not steal] [:not dead]]
             [:and [:= [:get ret :refused] true]
              [:= [:get ret :holder] holder-in]
              [:= [:get ret :since] since-in]]]}})

;; -------------------------------------------------------------- contracts

(def contracts
  "The two operations the tree calls, by contract, each with the hive-mcp
   function the lowered call applies. Each is checked against that function
   on its whole domain (the contract tests)."
  {:owner-key {:params [:o] :pre true :post [:= ret [:get owner-keys (v :o)]]
               :frame #{} :result [:get owner-keys (v :o)]
               :impl 'hive-mcp.tools.kanban.claim/owner-key}
   :refusal {:params [:holder :since] :pre true
             :post [:and [:= [:get ret :refused] true]
                    [:= [:get ret :holder] (v :holder)]
                    [:= [:get ret :since] (v :since)]]
             :frame #{} :result [:get [:get refusals (v :holder)] (v :since)]
             :impl 'hive-mcp.tools.kanban.claim/refusal}})

;; ------------------------------------------------------------------ tree

(def K (v :k))
(def Hv (v :h))

(def clauses
  "The cond of decide (claim.clj), clause for clause, over the bound owner
   keys k and h."
  [[[:= K nil] [:assign {:v :skip}]]
   [[:= Hv nil] [:assign {:v :take}]]
   [[:or [:= K Hv] lineage] [:assign {:v :keep}]]
   [steal [:assign {:v :steal}]]
   [dead [:assign {:v :reclaim}]]
   [:else [:call :refusal {:holder holder-in :since since-in} :into :v]]])

(defn tree-of
  "The refinement tree over `clauses`."
  [clauses]
  {:pre [:in (v :input) (set inputs)]
   :post (apply rf/conjunction (map :assert (vals (into (sorted-map) laws))))
   :result (v :v)
   :frame #{:k :h :v}
   :stmt [:seq [:call :owner-key {:o owner-in} :into :k] [:= K O]
          [:seq [:call :owner-key {:o holder-in} :into :h] [:and [:= K O] [:= Hv H]]
           (rf/cond->case clauses)]]})

(def tree (tree-of clauses))

(def values
  "Var -> the values the bounded check ranges over: the input domain, every
   owner key, every verdict, and the parameters of the two contracts."
  {:input inputs
   :k (vec (distinct (vals owner-keys)))
   :h (vec (distinct (vals owner-keys)))
   :v (into [:skip :take :keep :steal :reclaim]
            (for [h holders s sinces] (get-in refusals [h s])))
   :o owners
   :holder holders
   :since sinces})

(def rules-proof
  "The refinement rules' proof: hive-ansatz's certificate, named as
   hive-domain pins it, for the current rule table."
  {:rule-table-hash (lower/rule-table-hash) :certificate lower/rules-certificate})

(def options {:contracts contracts :rules-proof rules-proof})

;; ------------------------------------------------------- bounded checks

(defn conditions
  "Every side condition of `triple`: the rules' conditions, then one effect
   condition per called operation (hive-domain's own list, the one
   `defrefined` checks and stamps)."
  [triple]
  (#'lower/all-conditions triple options))

(defn- states-over [vars]
  (reduce (fn [acc x] (for [s acc d (values x)] (assoc s x d))) [{}] (sort vars)))

(defn check-condition
  "Evaluate side condition `c` on every state of its variables:
   {:id :expression :states :counterexample}."
  [{:keys [id expression]}]
  (let [ss (states-over (expr/variables-in expression))]
    {:id id :expression expression :states (count ss)
     :counterexample (first (remove #(true? (expr/evaluate expression %)) ss))}))

(defn check-tree
  "Every side condition of `triple`, checked; a refusal is a failed row."
  [triple]
  (mapv (fn [c] (if (:refusal c) {:id (:id c) :refusal (:refusal c)} (check-condition c)))
        (conditions triple)))

(defn law-holds-on
  "The inputs on which law `id` fails for function `f`."
  [f id]
  (let [e (get-in laws [id :assert])]
    (vec (remove #(true? (expr/evaluate e {:input % rf/ret-var (f %)})) inputs))))

;; ------------------------------------------------------------ expansion

(defn expansion
  "`defrefined` of the tree as data, refusing as the macro does. hive-mcp's
   claim namespace is loaded first: the calls lower through its functions."
  ([] (expansion tree))
  ([triple]
   (load-claim!)
   (lower/expansion 'decide triple (assoc options :values values :require-stamp :unproven))))

(defn numbered
  "`form` with every gensym (`state-arg123`, `mid45`, `result67`) renamed to
   its stem and its order of first appearance, so the expansion is stable."
  [form]
  (let [seen (atom {})
        gensym? #(and (symbol? %) (nil? (namespace %)) (re-matches #"(state-arg|mid|result)(\d+)" (name %)))]
    (walk/postwalk
     (fn [x]
       (if-let [[_ stem] (gensym? x)]
         (or (@seen x)
             (let [n (inc (count (filter #(str/starts-with? (name %) stem) (vals @seen))))
                   s (symbol (str stem n))]
               (swap! seen assoc x s) s))
         x))
     (walk/prewalk (fn [x] (if (and (seq? x) (= 'clojure.core/defn (first x))) (cons 'defn (rest x)) x))
                   form))))

(defn generated-form
  "The checked-in form of the generated decide: the expansion's defn,
   gensyms numbered. Expanded without `:values`: the form does not depend on
   the bounded check, which `check-tree` runs once on its own."
  []
  (load-claim!)
  (numbered (second (:form (lower/expansion 'decide tree (assoc options :require-stamp :unproven))))))

(defn defn-decide-in
  "The `(defn decide ...)` form of hive-mcp's claim namespace at `source`
   (default `claim-source`), docstring dropped, or nil."
  ([] (defn-decide-in (claim-source)))
  ([source]
   (when source
     (with-open [rdr (java.io.PushbackReader. (io/reader source))]
       (binding [*read-eval* false]
         (loop []
           (let [f (read {:eof ::eof :read-cond :allow} rdr)]
             (cond (= ::eof f) nil
                   (and (seq? f) (= 'defn (first f)) (= 'decide (second f)))
                   (let [[d n & more] f]
                     (apply list d n (if (string? (first more)) (rest more) more)))
                   :else (recur)))))))))

(defn code-generated?
  "True when hive-mcp's decide (`claim-source`) is the generated form."
  []
  (= (generated-form) (defn-decide-in)))

;; --------------------------------------------------------------- bundle

(def spec
  "The DomainSpec the laws live in; its hash binds every stamp. Each side
   condition of the tree is a law here too, its expression the `:assert`,
   so a stamp names what was checked and a changed condition is a changed
   hash."
  {:domain/id :claim/decide :domain/version "2"
   :types {:claim/input {:schema :map} :claim/any {:schema :any}}
   :operations {} :machines {}
   :laws (merge
          (into {} (map (fn [[id {:keys [satisfies assert]}]]
                          [id {:kind :relation :params {:input :claim/input} :assert assert
                               :targets #{:sample} :satisfies satisfies :assurance :tested}]))
                laws)
          (into {} (map (fn [{:keys [id expression]}]
                          [id {:kind :relation
                               :params (into (sorted-map) (map (fn [x] [x :claim/any]))
                                             (expr/variables-in expression))
                               :assert expression :targets #{:sample} :assurance :tested}]))
                (conditions tree)))})

(defn bundle
  "The evidence bundle: a `:tested` entry for each side condition whose check
   found no counterexample and for each law that held on every input, with
   the number of states checked as its trials. Nothing is `:proven`."
  [checks law-failures]
  (let [normalized (domain/normalize spec)
        artifact {:domain normalized :laws (:laws normalized) :machines {}}
        tests (merge (into {} (keep (fn [{:keys [id states counterexample refusal]}]
                                      (when (and (nil? counterexample) (nil? refusal))
                                        [id {:seeds [0] :trials states}])))
                           checks)
                     (into {} (keep (fn [[id fails]]
                                      (when (empty? fails) [id {:seeds [0] :trials (count inputs)}])))
                           law-failures))]
    (ev/bundle artifact {:module "hive-mcp.tools.kanban.claim/decide" :tests tests})))

(defn stamps
  "The stamps defrefined records with `b` against the spec."
  [b]
  (load-claim!)
  (:stamps (lower/expansion 'decide tree (assoc options :values values :domain spec :bundle b
                                                :require-stamp :tested))))

;; ---------------------------------------------------------------- kernel

(def rule-theorems
  "Refinement rule -> the soundness theorem of hive-ansatz's certificate."
  (into (sorted-map)
        (map (fn [r] [r (symbol (str "hs-cbc-" (name r) "-sound"))]))
        [:skip :assign :seq :case :loop :call :weaken :strengthen]))

(defn kernel
  "The hive-ansatz ports and the live Ansatz kernel, in the shape
   `hive-domain.tools/artifact-verdict` reads, storing artifacts under
   `store`; nil when hive-ansatz or the kernel is not on the classpath."
  [store]
  (when-let [fns (#'tools/resolve-ports @#'tools/ansatz-symbols)]
    (let [env ((:live-env fns))
          {:keys [elab-signature parse-params kernel-env present?]} fns]
      {:fns (assoc fns
                   :type-of (fn [decl] (.type decl))
                   :statement-of (fn [params prop]
                                   (present? env "Nat")
                                   (:type-ansatz (elab-signature (kernel-env) (parse-params params) prop))))
       :env env :codec ((:cbor-codec fns)) :store (io/file store)})))

(defn store-certificate!
  "Store the certificate `bytes` in `k`'s store under their content address
   and import them into the kernel (the statements name its definitions).
   The address and the import report."
  [{:keys [fns env codec store]} ^bytes bytes]
  (let [address ((:address-of fns) bytes)
        file (io/file store ((:file-of fns) address))]
    (io/make-parents file)
    (io/copy bytes file)
    {:address address
     :import (try ((:import! fns) env env codec (.getPath file))
                  (catch Throwable t {:error (ex-message t)}))}))

(defn theorem-verdicts
  "Theorem -> `artifact-verdict` of the certificate at `address` for the
   statement hive-ansatz states for its rule: `true`, or the reason."
  [k address]
  (let [statements @(requiring-resolve 'hive-ansatz.cbc.soundness/statements)]
    (into (sorted-map)
          (map (fn [[rule theorem]]
                 (let [{:keys [paramv prop]} (get statements rule)]
                   [theorem (tools/artifact-verdict k address theorem paramv prop)])))
          rule-theorems)))

(defn certificate-bytes
  "The bytes of hive-ansatz's rules certificate on the classpath, or nil."
  []
  (when-let [r (io/resource (:certificate/resource lower/rules-certificate))]
    (with-open [in (io/input-stream r)] (.readAllBytes in))))

(defn rules-certificate
  "The rules certificate checked: its address against the sha256 hive-domain
   pins, each of the eight theorems against its statement and the kernel,
   and the lockstep of hive-domain's rule table with the kernel's. nil when
   ansatz is not on the classpath."
  []
  (let [bytes (certificate-bytes)
        k (kernel (io/file "target" "cbc-pilot" "store"))]
    (when (and bytes k)
      (let [{:keys [address import]} (store-certificate! k bytes)
            snapshot ((requiring-resolve 'hive-ansatz.cbc.lockstep/read-snapshot))
            problems (requiring-resolve 'hive-ansatz.cbc.lockstep/problems)
            sha (requiring-resolve 'hive-ansatz.cbc.lockstep/table-sha256)]
        {:address address
         :pinned (:certificate/sha256 lower/rules-certificate)
         :imported (count (filter val (:results import)))
         :theorems (theorem-verdicts k address)
         :domain-table-sha (sha rf/rule-premises)
         :pinned-sha (:snapshot/sha256 snapshot)
         :lockstep-problems (problems snapshot)}))))

(defn kernel-ok?
  "True when the certificate is the pinned one, holds the eight theorems
   hive-domain names, each stating its statement and re-verified, and the
   rule tables agree."
  [{:keys [address pinned theorems lockstep-problems]}]
  (and (some? address) (= address pinned)
       (= (set (map str (:certificate/theorems lower/rules-certificate)))
          (set (map str (keys theorems))))
       (= 8 (count theorems))
       (every? true? (vals theorems))
       (empty? lockstep-problems)))

;; ----------------------------------------------------------------- trace

(defn trace-facts
  "Facts of `hive-knowledge.cbc.trace`'s schema: every law is established by
   its own exhaustive check and by every side condition of the tree (Q is
   their conjunction, so each needs the whole tree)."
  [b]
  (let [h (:spec-hash b)
        conds (map :id (conditions tree))
        level (fn [id] (get-in b [:laws id :status]))]
    (concat
     (map (fn [lv] {:level/id lv :level/rank (trace/rank lv)}) trace/levels)
     [{:trace/id :current :trace/hash h}]
     (map (fn [r] {:db/id (str "req|" r) :requirement/id r}) (keys requirements))
     (for [[law {:keys [satisfies]}] laws]
       {:db/id (str "law|" law) :law/id law :law/kind :relation :law/required :tested
        :law/satisfies (mapv #(str "req|" %) satisfies)})
     (for [[law _] laws
           o (cons law conds)
           :let [oid [law o]]]
       {:db/id (str "ob|" (pr-str oid)) :obligation/id oid :obligation/subject (str "law|" law)})
     (for [[law _] laws
           o (cons law conds)
           :let [lv (level o)]
           :when lv]
       {:stamp/id (str (pr-str [law o]) "@" h) :stamp/obligation (str "ob|" (pr-str [law o]))
        :stamp/level lv :stamp/hash h}))))

(defn trace-db [b] (trace/db-of (vec (trace-facts b))))

(defn report
  "The whole pilot report as data."
  []
  (let [source (load-claim!)
        decide @(requiring-resolve 'hive-mcp.tools.kanban.claim/decide)
        checks (check-tree tree)
        law-failures (into {} (map (fn [id] [id (law-holds-on decide id)])) (keys laws))
        b (bundle checks law-failures)
        db (trace-db b)
        st (stamps b)
        generated? (code-generated?)]
    {:requirements (count requirements)
     :traced (trace/traced db)
     :unsatisfied (trace/unsatisfied db)
     :weakest (trace/weakest db)
     :established (trace/established db)
     :side-conditions (mapv #(select-keys % [:id :states :counterexample :refusal]) checks)
     :failed-conditions (vec (filter #(or (:counterexample %) (:refusal %)) checks))
     :law-failures (into {} (filter (comp seq val)) law-failures)
     :bundle-statuses (frequencies (map :status (vals (:laws b))))
     :stamps (frequencies (map (juxt :status :rules) (vals st)))
     :tree-hash (first (distinct (map :tree-hash (vals st))))
     :proven-stamps (count (filter #(= :proven (:status %)) (vals st)))
     :spec-hash (:spec-hash b)
     :audit (ev/audit b)
     :hive-domain (or (tools/artifact-version "io.github.hive-agi" "hive-domain")
                      (str (io/resource "hive_domain/refine/lower.clj")))
     :code {:var 'hive-mcp.tools.kanban.claim/decide
            :source (str source)
            :hive-mcp-pin (when-not (System/getProperty "cbc.pilot.claim-source") (:sha hive-mcp-pin))
            :generated? generated?
            :untraced (if generated? [] ['hive-mcp.tools.kanban.claim/decide])}
     :kernel (rules-certificate)}))

(defn ok?
  "True when the report has nothing open: every requirement traced, every
   side condition and law holding, every stamp `:tested` on proven rules,
   the kernel certificate as `kernel-ok?` reads it, and hive-mcp's decide
   the expansion."
  [{:keys [unsatisfied failed-conditions law-failures audit stamps kernel code]}]
  (and (empty? unsatisfied) (empty? failed-conditions) (empty? law-failures) (empty? audit)
       (seq stamps) (= #{[:tested :proof]} (set (keys stamps)))
       (some? kernel) (kernel-ok? kernel)
       (true? (:generated? code)) (empty? (:untraced code))))

(defn -main
  "The trace report, one command:
     clojure -M:test:cbc-pilot -m hive-knowledge.cbc.pilot.claim-decide"
  [& _]
  (let [r (report)]
    (println "CBC-PILOT trace report: hive-mcp.tools.kanban.claim/decide")
    (println (str "  hive-domain " (:hive-domain r)))
    (println (str "  hive-mcp claim.clj " (get-in r [:code :source])
                  (when-let [s (get-in r [:code :hive-mcp-pin])] (str " (pin " s ")"))))
    (println (str "  requirements " (:requirements r) ", traced " (count (:traced r))
                  ", unsatisfied " (sort (:unsatisfied r))))
    (println (str "  weakest level per requirement " (into (sorted-map) (:weakest r))))
    (println (str "  side conditions " (count (:side-conditions r)) ", failed " (count (:failed-conditions r))
                  ", states checked " (reduce + (keep :states (:side-conditions r)))))
    (println (str "  stamps " (:stamps r) " (proven: " (:proven-stamps r) "), spec-hash " (:spec-hash r)
                  ", tree-hash " (:tree-hash r)))
    (println (str "  kernel: certificate " (get-in r [:kernel :address])
                  " pinned " (= (get-in r [:kernel :address]) (get-in r [:kernel :pinned]))
                  ", theorems " (get-in r [:kernel :theorems])
                  ", lockstep problems " (count (get-in r [:kernel :lockstep-problems]))))
    (println (str "  code generated: " (get-in r [:code :generated?])
                  ", untraced " (get-in r [:code :untraced])))
    (binding [*print-namespace-maps* false] (pp/pprint (dissoc r :side-conditions :established)))
    (println (if (ok? r) "RESULT ok" "RESULT FAILED"))
    (shutdown-agents)
    (System/exit (if (ok? r) 0 1))))
