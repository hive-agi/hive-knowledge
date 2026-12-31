(ns hive-knowledge.cbc.indexed-domain
  "Domain membership by hash lookup for hive-domain's three-arity
   transition/enabled?, transition/step and transition/in-state-domain?.

   hive-domain 0.3.2 calls those arities from deadlock (the dead-end check of
   compile-domain, and dead-end? behind stateful/machine's
   no-undeclared-dead-end invariant) with no domain index, so every guard test
   scans the state-domain vector. With the 4878 states of the card-triple
   machine one compile takes minutes. Inside `with-indexed-domains` the
   three-arity calls build `transition/domain-index` once per domain and pass
   it to the four-arity, which hive-domain itself uses for lowered machines.
   Membership stays Clojure equality, so every answer is the scan's answer.
   Outside it every call goes to hive-domain unchanged.

   The same holds for expr/evaluate, which re-checks expr/expression? (a walk
   of the whole subtree) at every node it visits, so one evaluation is
   quadratic in the expression's size. Inside the binding, expression?
   remembers its answer per expression object; the expression is immutable
   data, so the answer cannot change."
  (:require [hive-domain.check-machine :as check-machine]
            [hive-domain.expr :as expr]
            [hive-domain.transition :as transition]
            [malli.core :as m]))

(def ^:dynamic ^:private *indexes*
  "Inside `with-indexed-domains`, a java.util.IdentityHashMap of domain
   collection -> hash set. Keyed by identity: an equality lookup of a
   4878-state vector would cost the scan it replaces."
  nil)

(defn- index-of
  "The hash set of the `role` domain of `transition`, built once per domain
   object."
  [^java.util.IdentityHashMap indexes transition role]
  (let [domain (get transition role)]
    (locking indexes
      (or (.get indexes domain)
          (let [members (into #{} domain)]
            (.put indexes domain members)
            members)))))

(defn- domain-index
  [indexes transition]
  {:state-domain (index-of indexes transition :state-domain)
   :input-domain (index-of indexes transition :input-domain)})

(defn- indexing-enabled? [original]
  (fn
    ([t state input]
     (if-let [indexes *indexes*]
       (original t (domain-index indexes t) state input)
       (original t state input)))
    ([t index state input] (original t index state input))))

(defn- indexing-step [original]
  (fn
    ([t state input]
     (if-let [indexes *indexes*]
       (original t (domain-index indexes t) state input)
       (original t state input)))
    ([t index state input] (original t index state input))))

(defn- indexing-in-state-domain? [original]
  (fn
    ([t state]
     (if-let [indexes *indexes*]
       (original t (domain-index indexes t) state)
       (original t state)))
    ([t index state] (original t index state))))

(def ^:dynamic ^:private *shapes*
  "Inside `with-indexed-domains`, a java.util.IdentityHashMap of expression
   -> its expr/expression? answer."
  nil)

(defn- remembering-expression? [original]
  (fn [x]
    (if-let [^java.util.IdentityHashMap shapes (when (vector? x) *shapes*)]
      (let [known (locking shapes (.get shapes x))]
        (if (some? known)
          known
          (let [answer (original x)]
            (locking shapes (.put shapes x answer))
            answer)))
      (original x))))

(def ^:dynamic ^:private *closures*
  "Inside `with-indexed-domains`, a java.util.IdentityHashMap of expression
   -> the closure `closure` built for it."
  nil)

(declare closure)

(defn- valued-call
  "Apply `f` to the values of `parts` in `env`, or answer the first fault
   among them, as expr/evaluate's `valued` does, and evaluating the same
   arguments it does: evaluate maps lazily over the expression's argument
   seq, which is chunked by 32 from the expression vector's index 1, and stops
   after the chunk holding the first fault. `(rest shifted)` is chunked the
   same way, so an argument after that chunk (one that would throw) is never
   evaluated here either, and one inside it is."
  [f parts]
  (let [shifted (into [nil] parts)]
    (fn [env]
      (let [values (map #(% env) (rest shifted))]
        (or (first (filter expr/fault? values))
            (apply f values))))))

(def ^:private arithmetic
  {:+ + :- - :* * :quot quot :mod mod :min min :max max
   := = :not= not= :< < :<= <= :> > :>= >=})

(defn- kleene
  "The closure of [:and ...] (`decides?` false?, deciding false) or [:or ...]
   (`decides?` true?, deciding true). false? and true? test identity with
   Boolean/FALSE and Boolean/TRUE, as expr/evaluate does, so a boxed
   (Boolean. false) does not decide an :and."
  [parts decides? decided identity-value]
  (fn [env]
    (loop [remaining parts undecided? false]
      (if (seq remaining)
        (let [value ((first remaining) env)]
          (cond (expr/fault? value) value
                (decides? value) decided
                (nil? value) (recur (rest remaining) true)
                :else (recur (rest remaining) undecided?)))
        (if undecided? nil identity-value)))))

(defn- implication [[a c]]
  (fn [env]
    (let [antecedent (a env)]
      (cond (expr/fault? antecedent) antecedent
            (nil? antecedent) true
            (false? antecedent) true
            :else (let [consequent (c env)]
                    (cond (expr/fault? consequent) consequent
                          (nil? consequent) nil
                          :else (boolean consequent)))))))

(defn- pair-call
  "The closure of an operator reading two evaluated arguments, a fault in
   either answered first, as expr/evaluate's :get and :in do."
  [f [x y]]
  (fn [env]
    (let [a (x env) b (y env)]
      (cond (expr/fault? a) a
            (expr/fault? b) b
            :else (f a b)))))

(defn- application
  "The closure of the well-shaped application `[op & args]`; each branch
   answers what expr/evaluate answers for that operator, faults and Kleene
   nils included."
  [[op & args]]
  (let [parts (when-not (#{:literal :var} op) (mapv closure args))]
    (case op
      :literal (let [v (first args)] (fn [_] v))
      :var (let [n (first args)]
             (fn [env] (if (contains? env n) (get env n) (expr/unbound-variable n))))
      :get (pair-call get parts)
      :in (pair-call (fn [value members] (contains? members value)) parts)
      :and (kleene parts false? false true)
      :or (kleene parts true? true false)
      :not (let [p (first parts)]
             (fn [env] (let [value (p env)] (if (expr/fault? value) value (not value)))))
      :implies (implication parts)
      :if (let [[condition then else] parts]
            (fn [env]
              (let [value (condition env)]
                (if (expr/fault? value) value (if value (then env) (else env))))))
      (valued-call (arithmetic op) parts))))

(defn- closure
  "A function of the environment answering what expr/evaluate answers for
   `expression`. A malformed expression keeps expr/evaluate's own refusal,
   raised when it is evaluated, never before."
  [expression]
  (cond
    (not (vector? expression)) (fn [_] expression)
    (not (expr/expression? expression))
    (fn [env] (binding [*closures* nil] (expr/evaluate expression env)))
    :else (application expression)))

(defn- remembering-evaluate [original]
  (fn [expression environment]
    (if-let [^java.util.IdentityHashMap closures (when (vector? expression) *closures*)]
      (let [f (or (locking closures (.get closures expression))
                  (let [built (binding [*closures* nil] (closure expression))]
                    (locking closures (.put closures expression built))
                    built))]
        (f environment))
      (original expression environment))))

(def ^:dynamic ^:private *reports*
  "Inside `with-indexed-domains`, a java.util.IdentityHashMap of normalized
   domain -> [[table report] ...]. compile-domain asks check-machine/report of
   the same domain object twice (core/check, then the compile report)."
  nil)

(defn- remembering-report [original]
  (fn
    ([domain] (original domain))
    ([domain table]
     (if-let [^java.util.IdentityHashMap reports *reports*]
       (let [known (some (fn [[t r]] (when (= t table) r))
                         (locking reports (.get reports domain)))]
         (or known
             (let [answer (original domain table)]
               (locking reports
                 (.put reports domain (conj (or (.get reports domain) []) [table answer])))
               answer)))
       (original domain table)))
    ;; `premises` is read from `domain` alone, so the domain and the table name the report.
    ([domain table premises]
     (if-let [^java.util.IdentityHashMap reports *reports*]
       (let [known (some (fn [[t r]] (when (= t table) r))
                         (locking reports (.get reports domain)))]
         (or known
             (let [answer (original domain table premises)]
               (locking reports
                 (.put reports domain (conj (or (.get reports domain) []) [table answer])))
               answer)))
       (original domain table premises)))))

(def ^:dynamic ^:private *validators*
  "Inside `with-indexed-domains`, a java.util.IdentityHashMap of Malli
   options -> {type-id validator}. check-machine's valid? builds the schema
   of the type afresh for every state it tests."
  nil)

(defn- validator-of
  [^java.util.IdentityHashMap validators options type-id]
  (let [known (get (locking validators (.get validators options)) type-id)]
    (or known
        (let [v (try (m/validator type-id options)
                     (catch Exception _ (constantly false)))]
          (locking validators
            (.put validators options (assoc (.get validators options) type-id v)))
          v))))

(defn- remembering-valid? [original]
  (fn [{:keys [options] :as ctx} type-id value]
    (if-let [validators *validators*]
      (let [v (validator-of validators options type-id)]
        (try (boolean (v value)) (catch Exception _ false)))
      (original ctx type-id value))))

(defonce ^:private installed
  (delay
    (alter-var-root #'transition/enabled? indexing-enabled?)
    (alter-var-root #'transition/step indexing-step)
    (alter-var-root #'transition/in-state-domain? indexing-in-state-domain?)
    (alter-var-root #'expr/expression? remembering-expression?)
    (alter-var-root #'expr/evaluate remembering-evaluate)
    (alter-var-root #'check-machine/report remembering-report)
    (alter-var-root (resolve 'hive-domain.check-machine/valid?) remembering-valid?)
    true))

(defn evaluate-closure
  "The closure `with-indexed-domains` evaluates `expression` through, so a
   test can pin it to expr/evaluate."
  [expression]
  (closure expression))

(defn call-indexed
  "Call `f` with domain membership by lookup on this thread and on the futures
   it starts."
  [f]
  @installed
  (if *indexes*
    (f)
    (binding [*indexes* (java.util.IdentityHashMap.)
              *shapes* (java.util.IdentityHashMap.)
              *closures* (java.util.IdentityHashMap.)
              *reports* (java.util.IdentityHashMap.)
              *validators* (java.util.IdentityHashMap.)]
      (f))))

(defmacro with-indexed-domains
  "Evaluate `body` with domain membership by lookup (see the namespace doc)."
  [& body]
  `(call-indexed (fn [] ~@body)))
