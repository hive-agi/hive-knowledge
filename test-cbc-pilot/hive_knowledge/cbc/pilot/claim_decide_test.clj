(ns hive-knowledge.cbc.pilot.claim-decide-test
  "CBC-PILOT acceptance for hive-mcp's
   `claim/decide`: the tree is complete; every side condition holds on the
   whole finite domain; the generated function meets every law and equals the
   handwritten one; each guard negated in turn does not compile and names the
   failed side condition with its counterexample; hive-mcp's decide is the
   expansion; the rules certificate is refused when its bytes or a statement
   are changed; every verdict of decide is the one verdict whose guard holds
   in the card-claim model of `hive-knowledge.kanban.claim-model`."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-domain.examples.refine :as rf]
            [hive-domain.expr :as expr]
            [hive-domain.refine.lower :as lower]
            [hive-domain.tools :as tools]
            [hive-knowledge.cbc.pilot.claim-decide :as p]
            [hive-knowledge.kanban.claim-model :as model]))

(defn- claim-fn
  "hive-mcp's claim function `sym`, from the claim.clj the pilot checks."
  [sym]
  (p/load-claim!)
  @(requiring-resolve (symbol "hive-mcp.tools.kanban.claim" (name sym))))

(defn- generated-decide
  "The generated function, evaluated from the expansion as an anonymous fn
   in hive-mcp's claim namespace (its calls name that namespace's functions,
   `refusal` a private one, by qualified symbol); nothing is interned."
  []
  (let [[_ _ args & body] (p/generated-form)]
    (p/load-claim!)
    (binding [*ns* (the-ns 'hive-mcp.tools.kanban.claim)]
      (eval (list* 'fn args body)))))

(defn- handwritten-decide
  "decide as written by hand before it was generated (hive-mcp staging
   130bf077, claim.clj:67-85)."
  [{:keys [claim owner steal? holder-live? same-lineage?]}]
  (let [owner-key (claim-fn 'owner-key)
        owner (owner-key owner)
        holder (owner-key (:owner claim))]
    (cond
      (nil? owner)                         :skip
      (nil? holder)                        :take
      (or (= owner holder) same-lineage?)  :keep
      steal?                               :steal
      (false? holder-live?)                :reclaim
      :else {:refused true :holder (:owner claim) :since (:since claim)})))

(deftest the-tree-is-complete-and-names-its-requirements
  (is (rf/complete? p/tree p/options))
  (is (= (set (keys p/requirements)) (set (mapcat :satisfies (vals p/laws)))))
  (is (= 2808 (count p/inputs)))
  (testing "twelve rule conditions and one effect condition per called operation"
    (is (= 12 (count (rf/side-conditions p/tree p/options))))
    (is (= 14 (count (p/conditions p/tree))))
    (is (= #{:refine/op.owner-key.effect :refine/op.refusal.effect}
           (set (map :id (filter #(= :contract (:rule %)) (p/conditions p/tree))))))))

(deftest the-contracts-hold-for-the-real-operations
  (testing "owner-key's table is hive-mcp's owner-key on every owner"
    (doseq [o p/owners]
      (is (= ((claim-fn 'owner-key) o) (get p/owner-keys o)) (pr-str o))))
  (testing "every claim holder and since of the domain has hive-mcp's refusal"
    (doseq [c (remove nil? p/claims)]
      (is (= ((claim-fn 'refusal) (:owner c) (:since c))
             (get-in p/refusals [(:owner c) (:since c)]))))))

(deftest every-side-condition-holds-on-the-whole-domain
  (let [checks (p/check-tree p/tree)]
    (is (= 14 (count checks)))
    (is (empty? (filter #(or (:counterexample %) (:refusal %)) checks)))
    (is (< 1000000 (reduce + (keep :states checks))))))

(deftest the-bundle-binds-each-condition-by-its-expression
  (testing "each side condition is a law of the spec whose :assert is its expression"
    (doseq [c (p/conditions p/tree)]
      (is (= (:expression c) (get-in p/spec [:laws (:id c) :assert])) (str (:id c)))))
  (testing "so a changed condition changes the spec hash every stamp is bound to"
    (let [checks (p/check-tree p/tree)
          h (:spec-hash (p/bundle checks {}))
          c (first (p/conditions p/tree))
          changed (assoc-in p/spec [:laws (:id c) :assert] true)]
      (with-redefs [p/spec changed]
        (is (not= h (:spec-hash (p/bundle checks {}))))))))

(deftest every-stamp-is-tested-on-proven-rules
  (let [checks (p/check-tree p/tree)
        decide (claim-fn 'decide)
        law-failures (into {} (map (fn [id] [id (p/law-holds-on decide id)])) (keys p/laws))
        st (p/stamps (p/bundle checks law-failures))]
    (is (= 14 (count st)))
    (is (= #{[:tested :proof]} (set (map (juxt :status :rules) (vals st)))))
    (testing "an effect stamp names the trusted function"
      (is (= '[hive-mcp.tools.kanban.claim/refusal]
             (get-in st [:refine/op.refusal.effect :trusted-impls]))))))

(deftest the-generated-function-meets-every-law
  (doseq [[label decide] [["generated" (generated-decide)] ["hive-mcp" (claim-fn 'decide)]]
          id (keys p/laws)]
    (is (empty? (p/law-holds-on decide id)) (str label " " id))))

(deftest differential-probe-generated-against-handwritten
  (let [decide (generated-decide)
        diffs (remove #(= (handwritten-decide %) (decide %)) p/inputs)]
    (is (empty? diffs) (pr-str (take 3 diffs)))
    (testing "and hive-mcp's decide agrees too"
      (is (empty? (remove #(= (handwritten-decide %) ((claim-fn 'decide) %)) p/inputs))))))

(defn- negated-at
  "The tree with guard `i` of the decide cond negated."
  [i]
  (p/tree-of (update-in p/clauses [i 0] (fn [g] [:not g]))))

(defn- refusal-in
  "The ex-data carrying `:reason` in the cause chain of `t`."
  [t]
  (some #(when (:reason (ex-data %)) (ex-data %)) (take-while some? (iterate ex-cause t))))

(deftest each-guard-negated-does-not-compile
  (doseq [i (range 5)
          :let [wrong (negated-at i)
                named (keyword "refine" (str "s.3.3." (inc i) ".assign"))
                refusal (try (p/expansion wrong) nil
                             (catch clojure.lang.ExceptionInfo e (ex-data e)))
                ce (:counterexample refusal)]]
    (testing (str "guard " i " negated: defrefined refuses, naming " named " and a counterexample")
      (is (= :refine-lower/refuted (:reason refusal)))
      (is (= named (:obligation refusal)))
      (is (some? ce))
      (testing "the counterexample is real: the named side condition is false there"
        (let [e (some #(when (= (:obligation refusal) (:id %)) (:expression %))
                      (p/conditions wrong))]
          (is (false? (expr/evaluate e ce)) (pr-str ce))))))
  (testing "and the macro itself refuses at compile time (steal guard negated)"
    (let [wrong (negated-at 3)
          ce (:counterexample (try (p/expansion wrong) nil
                                   (catch clojure.lang.ExceptionInfo e (ex-data e))))
          thrown (try (binding [*ns* (create-ns 'hive-knowledge.cbc.pilot.claim-decide-test.wrong)]
                        (refer-clojure)
                        (eval (list `lower/defrefined 'decide-wrong wrong
                                    (assoc p/options :values p/values :require-stamp :unproven))))
                      nil
                      (catch Throwable t (refusal-in t)))]
      (is (= :refine-lower/refuted (:reason thrown)))
      (is (= :refine/s.3.3.4.assign (:obligation thrown)))
      (is (= ce (:counterexample thrown))))))

(deftest hive-mcp-decide-is-the-expansion
  (testing "hive-mcp's decide (the pinned claim.clj, or cbc.pilot.claim-source) is the defrefined expansion"
    (is (p/code-generated?) (str (p/claim-source)))))

(deftest the-rules-certificate-is-bound-to-its-statements
  (let [r (p/rules-certificate)]
    (is (some? r) "hive-ansatz and the kernel are on the :cbc-pilot classpath")
    (is (p/kernel-ok? r) (pr-str (dissoc r :lockstep-problems)))
    (is (= (:certificate/sha256 lower/rules-certificate) (:address r)))
    (is (= 8 (count (filter true? (vals (:theorems r))))))))

(deftest a-tampered-certificate-is-refused
  (let [k (p/kernel (io/file "target" "cbc-pilot" "tamper-store"))
        bytes (p/certificate-bytes)
        {:keys [address]} (p/store-certificate! k bytes)
        statements @(requiring-resolve 'hive-ansatz.cbc.soundness/statements)
        verdict (fn [theorem rule]
                  (let [{:keys [paramv prop]} (get statements rule)]
                    (tools/artifact-verdict k address theorem paramv prop)))]
    (is (true? (verdict 'hs-cbc-assign-sound :assign)))
    (testing "a theorem checked against another rule's statement"
      (is (= :artifact-statement-mismatch (verdict 'hs-cbc-assign-sound :skip))))
    (testing "a name the certificate does not hold"
      (is (= :artifact-theorem-absent (verdict 'hs-cbc-assign-sound-forged :assign))))
    (testing "one byte of the stored certificate changed"
      (let [file (io/file (:store k) ((get-in k [:fns :file-of]) address))
            changed (aclone ^bytes bytes)
            i (quot (alength changed) 2)]
        (aset-byte changed i (unchecked-byte (bit-xor 1 (aget changed i))))
        (io/copy changed file)
        (is (= :artifact-hash-mismatch (verdict 'hs-cbc-assign-sound :assign)))
        (is (not (p/kernel-ok? {:address ((get-in k [:fns :address-of]) changed)
                                :pinned (:certificate/sha256 lower/rules-certificate)
                                :theorems (zipmap (vals p/rule-theorems) (repeat true))
                                :lockstep-problems []})))))))

(defn- model-state
  "The card-claim model's state and attempt for the decide argument `in`:
   the owner is :a, the holder :a when its owner key is the owner's, else
   :b; holder-live? false is :dead, true :live, anything else
   :unmeasurable."
  [{:keys [claim owner steal? holder-live? same-lineage?]}]
  (let [o (get p/owner-keys owner)
        h (get p/owner-keys (:owner claim))
        holder (cond (nil? h) :none (= o h) :a :else :b)
        live (cond (false? holder-live?) :dead (true? holder-live?) :live :else :unmeasurable)]
    {:state {:holder holder :a-live (if (= :a holder) live :live) :b-live (if (= :b holder) live :live)}
     :input {:owner (if (nil? o) :none :a) :steal? (boolean steal?) :lineage? (boolean same-lineage?)}}))

(deftest conformance-with-the-claim-model
  (testing "for every input, decide's verdict is the one verdict whose guard holds in the model"
    (let [decide (claim-fn 'decide)
          guard (fn [verdict] (into [:and] (#'model/verdict-guard verdict {:reclaim-needs-dead? true})))
          verdicts [:skip :take :keep :steal :reclaim :refused]
          mismatches (remove (fn [in]
                               (let [r (decide in)
                                     v (if (map? r) :refused r)
                                     env (model-state in)
                                     enabled (filter #(true? (expr/evaluate (guard %) env)) verdicts)]
                                 (= [v] enabled)))
                             p/inputs)]
      (is (empty? mismatches) (pr-str (take 3 mismatches)))
      (is (= (set verdicts) (set (map #(let [r (decide %)] (if (map? r) :refused r)) p/inputs)))))))
