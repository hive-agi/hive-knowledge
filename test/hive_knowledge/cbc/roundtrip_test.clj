(ns hive-knowledge.cbc.roundtrip-test
  "Round trip of the decision fragment (card 20261204125430-41ffa963).

   Two real targets, each with its tree checked in as EDN, each conformance
   test green: `hive-test.evidence/verdict-of` called as it stands, and the
   `cond` of `hive-mcp.tools.kanban.claim/decide` with its two owner-key
   results taken as inputs. Then one refusal test per reason, and a generative
   property test that the extractor never answers a tree for a form it did not
   fully cover."
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing are]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-domain.expr :as expr]
            [hive-knowledge.cbc.roundtrip :as rt]
            [hive-knowledge.kanban.claim-model :as model]
            [hive-mcp.tools.kanban.claim :as claim]
            [hive-test.evidence :as evidence]))

(def ^:private root
  "Repository root: the nearest ancestor of the working directory holding
   deps.edn, so the tests find their targets whether kaocha or a bare REPL
   started them."
  (loop [d (.getCanonicalFile (io/file (System/getProperty "user.dir")))]
    (cond
      (nil? d) (throw (ex-info "no deps.edn above the working directory" {}))
      (.exists (io/file d "deps.edn")) (str d)
      :else (recur (.getParentFile d)))))

(def ^:private targets
  "The checked-in target facts, read from beside this file."
  (:targets (read-string (slurp (str root "/test/hive_knowledge/cbc/roundtrip_targets.edn")))))

(defn- source-of
  "Source text of the classpath resource `relative`, read from the pinned jar
   that carries it."
  [relative]
  (if-let [res (io/resource relative)]
    (slurp res)
    (throw (ex-info "target source is not on the classpath" {:resource relative}))))

(defn- tree-of
  "The tree the extractor finds in the body of `function` in `relative`."
  [relative function]
  (:tree (rt/extract-named (source-of relative) function)))

(def ^:private verdict-of
  "The target is private in hive-test; take its value once."
  @#'evidence/verdict-of)

(def ^:private evidence-src "hive_test/evidence.cljc")
(def ^:private claim-src
  "The handwritten `decide`, frozen: hive-mcp generates the live one since 1.21.
   `decide-conforms` still runs the tree against the live function."
  "hive_knowledge/cbc/fixtures/claim_decide_handwritten.txt")

(defn- target [k] (get targets k))

(defn- domain-of
  "The bounded input domain of target `k`, as the cartesian product of its
   `:domain` map, in key order."
  [k]
  (let [d (:domain (target k))]
    (reduce (fn [rows i]
              (for [row rows v (get d i)] (assoc row i v)))
            [{}]
            (:inputs (target k)))))

;; ------------------------------------------------------------------- targets

(deftest targets-are-what-the-check-in-says
  ;; `roundtrip_targets.edn` records the refusal reasons and holes each target
  ;; is expected to produce. A widening of the scope shrinks these; a
  ;; regression grows them. Either way the number moves here first.
  (doseq [[k {:keys [source function refusals holes]}] targets]
    (let [found (rt/extract-named (source-of source) function)]
      (testing (name k)
        (is (= refusals (mapv :reason (:refused found))))
        (is (= holes (:holes found)))
        ;; a refusal is not fatal: a tree still comes back for what WAS
        ;; covered, so a tree is nil only when nothing at all was
        (is (or (some? (:tree found)) (seq refusals))
            "a tree or a reason, never silence")))))

(deftest verdict-of-tree-is-what-the-source-says
  ;; An edit to a target that silently changes its decisions must fail here
  ;; instead of passing under a stale tree.
  (let [checked (tree-of evidence-src "verdict-of")]
    (is (= [:case [[:and [:= [:var :want] :present] [:= [:var :observed] :ok]]
                   [:assign {:ret [:literal [:passed nil]]}]]]
           (subvec (:stmt checked) 0 2))
        "the first clause is the present/ok pass, as the source reads")
    (is (= 8 (count (rest (:stmt checked))))
        "8 clauses: 7 guards and the :else fall-through")
    (is (= '#{want observed :refine/ret} (:frame checked)))))

(deftest decide-tree-is-what-the-source-says
  (let [checked (tree-of claim-src "decide")]
    (is (= [[:= [:var :owner] nil] [:assign {:ret :skip}]]
           (first (rest (:stmt checked))))
        "the first clause tests the owner for nil")
    (is (= 6 (count (rest (:stmt checked))))
        "6 clauses, the last an :else fall-through")
    (is (= '#{owner holder steal? same-lineage? holder-live? :refine/ret}
           (:frame checked)) "the five inputs and the result variable")))

(deftest every-input-is-a-frame-variable
  ;; A guard may only name something the triple declares, or the tree reads an
  ;; unbound variable.
  (doseq [[relative f] [[evidence-src "verdict-of"] [claim-src "decide"]]]
    (let [{:keys [tree frame]} (rt/extract-named (source-of relative) f)
          named (set (mapcat (fn walk [e]
                               (when (vector? e)
                                 (cons (when (= :var (first e)) (second e))
                                       (mapcat walk (rest e)))))
                             [(:stmt tree)]))]
      (is (empty? (set/difference (disj (set named) nil) frame))
          (str f " declares every variable it reads")))))

;; -------------------------------------------------------------- conformance

(deftest verdict-of-conforms
  (let [tree (tree-of (:source (target :verdict-of)) (:function (target :verdict-of)))
        domain (domain-of :verdict-of)
        r (rt/conform (:stmt tree)
                      (fn [{:keys [want observed]}]
                        (verdict-of want observed))
                      domain)]
    (is (= 8 (count domain)) "the domain is the 2 x 4 product")
    (is (= 8 (:agree r)) "every input of the domain is decided")
    (is (empty? (:differ r)) "the tree and the function never disagree")
    (is (empty? (:holes r)))
    (is (empty? (:faults r)))))

(defn- decide-with-owner-keys
  "The real `hive-mcp.tools.kanban.claim/decide` called on one tree input:
   the owner as a string id and the holder as the owner of a claim map."
  [{:keys [owner holder steal? same-lineage? holder-live?]}]
  (claim/decide {:claim (when holder {:owner (name holder)})
                 :owner (some-> owner name)
                 :steal? steal?
                 :same-lineage? same-lineage?
                 :holder-live? holder-live?}))

(defn- decide-domain []
  (let [d (:domain (target :decide))]
    (for [o (get d :owner) h (get d :holder) s (get d :steal?)
          l (get d :same-lineage?) hl (get d :holder-live?)]
      {:owner o :holder h :steal? s :same-lineage? l :holder-live? hl})))

(deftest decide-conforms
  (let [tree (tree-of (:source (target :decide)) (:function (target :decide)))
        domain (decide-domain)
        r (rt/conform (:stmt tree) decide-with-owner-keys domain)]
    (is (= 227 (:agree r)) "every input the tree decides agrees with the function")
    (is (empty? (:differ r)))
    (is (empty? (:faults r)))
    (is (= 16 (count (:holes r)))
        "the 16 inputs reaching the map branch are the only undecided ones")
    (is (every? #(= :M1 (:hole %)) (:holes r)))))

;; ------------------------------------------ the claim model, guard by guard

(defn- model-guard
  "The guard the hand-written machine `hive-knowledge.kanban.claim-model`
   states for the `claim.move-to-doing/<verdict>` transition."
  [verdict]
  (get-in model/spec [:machines :claim/card :transitions
                      (keyword "claim.move-to-doing" (name verdict)) :guard]))

(defn- model-env
  "The model's environment for one tree input. The model reads the owner and
   the flags as `[:get [:var :input] k]` and the holder as a STATE field, so
   the input is wrapped and the holder promoted into the state."
  [{:keys [owner holder steal? lineage? holder-live]}]
  {:input {:owner owner :steal? steal? :lineage? lineage?}
   :state {:holder holder :a-live (if (= holder-live :live) :live :dead)
           :b-live (if (= holder-live :live) :live :dead)}})

(defn- model-holds? [verdict input]
  (true? (expr/evaluate (model-guard verdict) (model-env input))))

(def ^:private model-inputs
  "Owner and holder over nil, `:none`, `:a` and `:b`, crossed with the flags,
   each flag under both the tree's key (`:same-lineage?`, `:holder-live?`) and
   the model's (`:lineage?`, `:holder-live`)."
  (for [o [nil :none :a :b] h [nil :none :a :b] s [false true] l [false true]
        hl [:live :dead]]
    {:owner o :holder h :steal? s
     :same-lineage? l :lineage? l
     :holder-live hl :holder-live? (= hl :live)}))

(def ^:private verdicts [:skip :take :keep :steal :reclaim :refused])

(defn- absent?
  "True when the owner or the holder of model input `m` is nil or `:none`."
  [m]
  (or (nil? (:owner m)) (nil? (:holder m))
      (= :none (:owner m)) (= :none (:holder m))))

(defn- model-differences
  "Every `{:verdict :input :tree :model}` row of `verdicts` x `model-inputs`
   on which the statement `stmt` decides and its verdict and the model's
   matching guard disagree."
  [stmt]
  (for [v verdicts
        m model-inputs
        :let [got (rt/interpret stmt m)
              want (model-holds? v m)]
        :when (and (not (:hole got)) (not= want (= (:ret got) v)))]
    {:verdict v :input m :tree got :model want}))

(deftest every-verdict-is-decided-on-a-present-owner-and-holder
  (let [tree (tree-of claim-src "decide")
        decided (frequencies
                 (for [m model-inputs :when (not (absent? m))
                       :let [got (rt/interpret (:stmt tree) m)]
                       :when (not (:hole got))]
                   (:ret got)))]
    (is (= #{:keep :steal :reclaim} (set (keys decided)))
        "the tree decides :keep, :steal and :reclaim where both are present")
    (is (every? (fn [v] (some #(model-holds? v %) model-inputs)) verdicts)
        "the model enables every verdict on some input")))

(deftest a-reclaim-mutant-of-decide-differs-from-the-model
  (let [src (source-of claim-src)
        find "(false? holder-live?)"
        mutant (str/replace-first src find "(true? holder-live?)")
        tree (:tree (rt/extract-named mutant "decide"))]
    (is (= 1 (count (re-seq (re-pattern (java.util.regex.Pattern/quote find)) src))))
    (is (seq (remove (comp absent? :input) (model-differences (:stmt tree))))
        "the mutant disagrees with the model where owner and holder are present")))

(deftest decide-tree-guards-against-the-claim-model
  ;; The two were written independently. Where the tree decides, its verdict
  ;; and the model's matching guard must agree; the only difference allowed is
  ;; the nil-versus-:none spelling (the next test), so every OTHER row is named.
  (let [tree (tree-of claim-src "decide")
        rows (model-differences (:stmt tree))
        other (remove (comp absent? :input) rows)]
    (testing "on an owner and holder that are both present, the guards agree"
      (is (empty? other)
          (str "differences where neither side is absent: "
               (pr-str (take 3 other)))))
    (testing "the spelling difference is found, and only on an absent one"
      (is (seq rows) "a difference exists and is reported, not hidden")
      (is (every? (comp absent? :input) rows)))
    (testing "every row is a consequence of the absence, not of another guard"
      (is (every? #(or (nil? (:owner (:input %))) (nil? (:holder (:input %)))
                       (= :none (:owner (:input %))) (= :none (:holder (:input %))))
                  rows)))))

(deftest the-two-spellings-of-an-absent-owner-agree-on-every-verdict
  ;; Not a difference in a guard but in a NAME: the model writes the absent
  ;; owner and holder `:none`, the tree (taken from the code) writes nil. Mark
  ;; the two witnesses here so a later card can make them one spelling.
  (let [tree (tree-of claim-src "decide")
        flags {:steal? false :same-lineage? false :lineage? false
               :holder-live? true :holder-live :live}
        nil-input (assoc flags :owner nil :holder nil)
        ;; the same state with the absent owner and holder spelled the model's way
        none-input (assoc flags :owner :none :holder :none)
        holds model-holds?]
    (testing "on nil the code decides :skip, and only :skip"
      (is (= :skip (:ret (rt/interpret (:stmt tree) nil-input)))))
    (testing "on :none the model enables :skip, and only :skip"
      (is (= [:skip] (filterv #(holds % none-input) verdicts))))
    (testing "off the diagonal: each side reads the other's spelling as a present owner"
      (is (= :keep (:ret (rt/interpret (:stmt tree) (assoc none-input :same-lineage? false
                                                           :holder-live? true))))
          "the tree on :none and :none sees one owner holding its own claim")
      (is (= [:keep] (filterv #(holds % nil-input) verdicts))
          "the model on nil and nil sees one owner holding its own claim"))
    (testing "and one step in: a known owner and no holder takes the card"
      (is (= :take (:ret (rt/interpret (:stmt tree) (assoc nil-input :owner :a)))))
      (is (= [:take] (filterv #(holds % (assoc none-input :owner :a)) verdicts))))
    (testing "one step in, off the diagonal"
      (is (= :M1 (:hole (rt/interpret (:stmt tree) (assoc nil-input :owner :a :holder :none))))
          "the tree on holder :none reaches the refused map branch")
      (is (= [:refused] (filterv #(holds % (assoc none-input :owner :a :holder nil)) verdicts))
          "the model on holder nil refuses"))))

;; --------------------------------------------------------------- refusals

(defn- reason-of [source] (mapv :reason (:refused (rt/extract-string source))))

(defn- refused-for? [reason source]
  (is (some #{reason} (reason-of source))
      (str "expected :" (name reason) " for " (pr-str source))))

(deftest refusal-per-reason
  (testing "a let binding of a call" (refused-for? :let "(let [y (f)] y)"))
  (testing "destructuring: a keyword read off a map"
    (refused-for? :destructuring "(if (:a m) 1 2)"))
  (testing "a map built as a value" (refused-for? :map-literal "(if a {:r 1} nil)"))
  (testing "a vector that is not constant" (refused-for? :vector-literal "(if a [x] nil)"))
  (testing "a set built as a value" (refused-for? :set-literal "(if a #{x} nil)"))
  (testing "quote" (refused-for? :quote "(if a 'sym nil)"))
  (testing "a reader macro" (refused-for? :reader-macro "(if a #\"re\" nil)"))
  (testing "loop and recur"
    (refused-for? :loop "(loop [i 0] i)")
    (refused-for? :recur "(loop [i 0] (recur i))"))
  (testing "reduce" (refused-for? :reduce "(reduce + xs)"))
  (testing "a higher-order call" (refused-for? :higher-order-call "(sort-by :a xs)"))
  (testing "interop"
    (refused-for? :interop "(.size x)")
    (refused-for? :interop "(String/valueOf 1)"))
  (testing "a call where a guard is needed" (refused-for? :call "(cond (live? x) :a :else :b)"))
  (testing "a macro head"
    (refused-for? :macro "(-> x inc)")
    (refused-for? :macro "(when-let [y x] y)"))
  (testing "a case with no default: it throws, it does not fall through"
    (refused-for? :case-without-default "(case x 1 :a 2 :b)"))
  (testing "a case test that is not a literal" (refused-for? :case-test-not-literal "(case x y 1 2)"))
  (testing "an odd cond" (refused-for? :cond-odd-clauses "(cond a)"))
  (testing "arity"
    (refused-for? :arity "(if a)")
    (refused-for? :arity "(if (= a) 1 2)"))
  (testing "a multi-form when body" (refused-for? :multi-form-body "(when a 1 2)"))
  (testing "an unsupported literal" (refused-for? :unsupported-literal "(if a 1.5 nil)"))
  (testing "source that does not read"
    (refused-for? :unreadable "(if a")
    (is (nil? (:tree (rt/extract-string "(if a")))))
  (testing "and, or, not as an operand of a comparison"
    (refused-for? :and-or-not-as-value "(if (= (and a b) b) :y :n)")))

(deftest a-missing-function-is-not-found
  (let [r (rt/extract-named "(defn f [a] (if a 1 2))" "g")]
    (is (nil? (:tree r)))
    (is (= [:not-found] (mapv :reason (:refused r))))
    (is (= "g" (:form (first (:refused r)))))))

(deftest every-reason-has-a-test
  ;; A reason with no construct behind it is dead vocabulary; a construct that
  ;; nests inside the scope must still be refused.
  (let [covered (set (mapcat #(reason-of (str "(if a " % " nil)"))
                             ["(let [y (f)] y)" "(f)" "(.size x)" "(reduce + xs)"
                              "(sort-by :a xs)" "{:a 1}" "#{1}" "(case a 1 2)"
                              "1.5" "'q" "#\"r\"" "(loop [i 0] i)" "(recur i)"
                              "(let [y m] y)" "[x]" "(String/valueOf 1)"
                              "(when-let [y x] y)" "(cond a)" "(if a)"
                              "(when a 1 2)" "(if (= a) 1 2)"]))]
    (is (empty? (set/difference rt/refusal-reasons
                                (-> covered
                                    (into (reason-of "(if a"))
                                    (into (reason-of "(if (= (and a b) b) 1 2)"))
                                    (into (map :reason (:refused (rt/extract-named "(defn f [])" "g"))))
                                    (conj :destructuring :unexpressible-value
                                          :case-test-not-literal)))))))

(deftest a-refusal-still-emits-what-it-covers
  ;; A refusal is not fatal: the covered skeleton survives with a hole, so a
  ;; tree is never silently partial about the parts it does cover.
  (let [{:keys [tree refused holes]}
        (rt/extract-string "(cond (nil? a) :skip (= b 1) (f) :else :keep)")]
    (is (= #{:call :unexpressible-value} (set (mapv :reason refused)))
        "the call, and the value it left undecidable")
    (is (= [:M1] holes))
    (is (= :skip (:ret (rt/interpret (:stmt tree) {:a nil}))))
    (is (= :M1 (:hole (rt/interpret (:stmt tree) {:a 1 :b 1}))))
    (is (= :keep (:ret (rt/interpret (:stmt tree) {:a 1 :b 2}))))))

(deftest forms-outside-the-scope-are-refused
  (are [source] (or (nil? (:tree (rt/extract-string source)))
                    (seq (:refused (rt/extract-string source))))
    "(let [a (f)] a)" "(loop [i 0] i)" "(.size x)" "(reduce + xs)"
    "{:a 1}" "[a b]" "#{1}" "'sym" "(cond a)"))

;; ------------------------------------------------------ generative property

(def ^:private literal
  (gen/one-of [gen/small-integer gen/boolean (gen/return nil)
               (gen/elements [:a :b :skip :take])]))

(def ^:private var (gen/elements ['a 'b 'c]))

(defn- fmt [x] (pr-str x))

(def ^:private guard
  (gen/one-of
   [literal
    var
    (gen/let [op (gen/elements ['= 'not= '< '<= '> '>=])
              l (gen/one-of [literal var])
              r (gen/one-of [literal var])]
      (list op l r))
    (gen/let [v var] (list 'nil? v))
    (gen/let [v var] (list 'true? v))]))

(def ^:private value
  (gen/one-of [literal var]))

(defn- covered-form
  "A form strictly inside the scope: a comparison guard over scalars, nil and
   keywords, and a branch returning a literal or a var."
  [depth]
  (if (zero? depth)
    (gen/fmap fmt value)
    (gen/one-of
     ;; `gen/let` hands the body VALUES, so the string is built there directly
     [(gen/let [pairs (gen/vector (gen/tuple guard value) 1 3) d value]
        (str "(cond "
             (str/join " " (map (fn [[g v]] (str (fmt g) " " (fmt v))) pairs))
             " :else " (fmt d) ")"))
      (gen/let [pairs (gen/vector (gen/tuple literal value) 1 3) d value]
        (str "(case a "
             (str/join " " (map (fn [[k v]] (str (fmt k) " " (fmt v))) pairs))
             " " (fmt d) ")"))
      (gen/let [g guard t value e value]
        (str "(if " (fmt g) " " (fmt t) " " (fmt e) ")"))
      (gen/let [g guard t value e value]
        (str "(if-not " (fmt g) " " (fmt t) " " (fmt e) ")"))
      (gen/let [g guard t value]
        (str "(when " (fmt g) " " (fmt t) ")"))])))

(defn- uncovered-form
  "A form outside the scope, alone or wrapping a covered one."
  [depth]
  (gen/one-of
   (concat
    (map gen/return ["(let [y (f)] y)" "(loop [i 0] i)" "(.size x)"
                     "(reduce + xs)" "(sort-by :a xs)" "{:a 1}" "#{1}"
                     "(case a 1 :x)" "(cond a)"])
    (when (pos? depth)
      [(gen/let [f (covered-form (dec depth))]
         (str "(if " f " 1 2)"))]))))

(def ^:private any-form (gen/one-of [(covered-form 2) (uncovered-form 1)]))

(deftest extractor-never-trees-what-it-did-not-cover
  ;; Acceptance of the card: the extractor never answers a tree for a form it
  ;; does not fully cover, and does not claim coverage where it left a hole.
  ;; It must also RUN: on every input either it decides, or it names the hole
  ;; it stopped at, or it throws exactly what the form throws.
  (let [runs (atom 0)
        decided (atom 0)
        p (prop/for-all [source any-form]
              (swap! runs inc)
              (let [{:keys [tree refused holes]} (rt/extract-string source)]
                (and (or tree (seq refused))
                     (or (seq refused) (nil? tree) (empty? holes))
                     (or (nil? tree)
                         (some (fn [env]
                                 (let [r (try (rt/interpret (:stmt tree) env)
                                              (catch Exception _ ::threw))]
                                   (when (map? r) (swap! decided inc))
                                   (or (not (map? r)) (not (:hole r)))))
                               [{:a 1 :b 2 :c 3} {:a nil} {:a :a}])))))]
    (is (:pass? (tc/quick-check 300 p)))
    (is (pos? @runs))
    (is (pos? @decided) "and some of them are actually decided, not all holes")))

(deftest a-form-inside-the-scope-comes-back-fully-covered
  (let [p (prop/for-all [source (covered-form 2)]
            (let [{:keys [tree refused]} (rt/extract-string source)]
              (and (some? tree) (empty? refused))))]
    (is (:pass? (tc/quick-check 200 p)))))

;; `gen/let` needs generators on the right of a vector, which the nested
;; templates above satisfy; this guards the property helpers themselves.
(deftest the-property-helpers-are-generators
  (is (every? gen/generator? [literal var guard value]))
  (is (some? (gen/sample (covered-form 2) 5)))
  (is (some? (gen/sample (uncovered-form 1) 5))))

;; ------------------------------------------ and, or and not as truth values

(deftest and-or-not-under-a-comparison-are-refused
  (testing "as an operand of a comparison, of nil?, true?, false? or contains?"
    (are [source] (some #{:and-or-not-as-value} (reason-of source))
      "(if (= (and a b) b) :y :n)"
      "(if (not= (or c nil) (not= b 1)) :y :n)"
      "(cond (= (not a) b) :y :else :n)"
      "(when (nil? (and a b)) :y)"
      "(if (contains? #{1 2} (or a b)) :y :n)"))
  (testing "where a truth value is read they stay covered"
    (are [source] (empty? (reason-of source))
      "(if (or a b) :y :n)"
      "(when (and a (not b)) :y)"
      "(cond (not (or (= a 1) b)) :y :else :n)")))

(def ^:private eval-envs
  "The env grid a generated form and its tree are compared on."
  (for [a [nil false true 0 1 2 :a :b] b [nil false 1 :a] c [nil true :b]]
    {:a a :b b :c c}))

(defn- outcome
  "`{:ret v}` for the value of `thunk`, `{:threw class}` when it throws."
  [thunk]
  (try {:ret (thunk)} (catch Exception e {:threw (class e)})))

(defn- tree-against-eval
  "`{:refused [...] :differ [...]}` for `source`: its refusals, and every env
   of `eval-envs` on which its tree and `source` evaluated as a function of
   `{a b c}` disagree. A hole counts as a disagreement unless the form has a
   refusal. nil when `source` does not compile."
  [source]
  (let [f (try (eval (read-string (str "(fn [{:keys [a b c]}] " source ")")))
               (catch Exception _ nil))
        {:keys [tree refused]} (rt/extract-string source)]
    (when f
      {:refused refused
       :differ (if-not tree
                 []
                 (vec (for [env eval-envs
                            :let [want (outcome #(f env))
                                  got (try (rt/interpret (:stmt tree) env)
                                           (catch Exception e {:threw (class e)}))]
                            :when (not (or (and (:threw want) (:threw got))
                                           (and (:hole got) (seq refused))
                                           (and (contains? want :ret) (contains? got :ret)
                                                (= (:ret want) (:ret got)))))]
                        {:env env :want want :got got})))})))

(deftest the-shrunk-counterexample-is-refused
  (let [r (tree-against-eval "(if (= (and 0 0) (= a 0)) (case a 1 0 0) (cond 0 -1))")]
    (is (some? r) "the source compiles")
    (is (some #{:and-or-not-as-value} (mapv :reason (:refused r))))
    (is (empty? (:differ r)) (pr-str (take 3 (:differ r))))))

(def ^:private truth-guard
  "A guard over a, b and c whose and, or and not stand both where a truth
   value is read and as operands of =, not=, nil?, true?, false? and contains?."
  (gen/recursive-gen
   (fn [inner]
     (gen/one-of
      [(gen/let [op (gen/elements ['= 'not=]) l inner r inner] (list op l r))
       (gen/let [op (gen/elements ['and 'or]) xs (gen/vector inner 1 3)] (apply list op xs))
       (gen/let [x inner] (list 'not x))
       (gen/let [op (gen/elements ['nil? 'true? 'false?]) x inner] (list op x))
       (gen/let [s (gen/set (gen/elements [1 2 :a :b]) {:min-elements 1 :max-elements 3})
                 x inner]
         (list 'contains? s x))]))
   (gen/one-of [literal var])))

(defn- truth-form
  "A cond, case, if, if-not or when over `truth-guard`, nested `depth` deep."
  [depth]
  (if (zero? depth)
    (gen/one-of [literal var])
    (let [sub (truth-form (dec depth))]
      (gen/one-of
       [(gen/let [ps (gen/vector (gen/tuple truth-guard sub) 1 3) e sub els gen/boolean]
          (apply list 'cond (concat (mapcat identity ps) (when els [:else e]))))
        (gen/let [ps (gen/vector (gen/tuple (gen/elements [1 2 :a :b nil true]) sub) 1 3)
                  e sub]
          (apply list 'case 'a (concat (mapcat identity (into {} ps)) [e])))
        (gen/let [g truth-guard x sub y sub] (list 'if g x y))
        (gen/let [g truth-guard x sub] (list 'if g x))
        (gen/let [g truth-guard x sub y sub] (list 'if-not g x y))
        (gen/let [g truth-guard x sub] (list 'when g x))]))))

(deftest every-tree-over-and-or-not-is-refused-or-agrees
  (let [stats (atom {:compiled 0 :covered 0 :as-value 0})
        p (prop/for-all [form (gen/one-of [(truth-form 1) (truth-form 2)])]
            (let [r (tree-against-eval (pr-str form))]
              (when r
                (swap! stats update :compiled inc)
                (when (empty? (:refused r)) (swap! stats update :covered inc))
                (when (some #{:and-or-not-as-value} (map :reason (:refused r)))
                  (swap! stats update :as-value inc)))
              (or (nil? r) (empty? (:differ r)))))
        res (tc/quick-check 300 p :seed 42)]
    (is (:pass? res) (pr-str (select-keys res [:seed :num-tests :shrunk])))
    (is (pos? (:compiled @stats)))
    (is (pos? (:covered @stats)) "some forms are fully covered")
    (is (pos? (:as-value @stats)) "some forms are refused for and, or, not as a value")))
