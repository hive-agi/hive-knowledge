(ns hive-knowledge.cbc.expr-closure
  "A hive-domain expression as a Clojure closure, for the explorations this
   repository runs itself (hive-knowledge.kanban.claim-model/explore).

   expr/evaluate checks the shape of the whole expression on every call. An
   exploration evaluates the same few guards and updates at thousands of
   states, so it builds each closure once and calls that. The closure answers
   what expr/evaluate answers (expr_closure_test.clj compares the two); an
   operator it does not know goes to expr/evaluate itself.

   Nothing of hive-domain is redefined: the closure is called by name, and
   compile-domain runs as hive-domain ships it."
  (:require [hive-domain.expr :as expr]))

(declare closure)

(defn- valued-call
  "Apply `f` to the values of `parts` in `env`, or answer the first fault
   among them, evaluating the same arguments expr/evaluate does: it maps
   lazily over the expression's argument seq, which is chunked by 32 from the
   expression vector's index 1, and stops after the chunk holding the first
   fault. `(rest shifted)` is chunked the same way, so an argument after that
   chunk (one that would throw) is never evaluated here either, and one inside
   it is."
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

(defn- access
  "The closure of [:get target key], a fault in either answered first."
  [[target k]]
  (fn [env]
    (let [t (target env) field (k env)]
      (cond (expr/fault? t) t
            (expr/fault? field) field
            :else (get t field)))))

(defn- membership
  "The closure of `[:in value members]` for a literal set `members`."
  [part members]
  (fn [env]
    (let [value (part env)]
      (if (expr/fault? value) value (contains? members value)))))

(defn- evaluated
  "expr/evaluate of `expression`, for what this namespace does not compile."
  [expression]
  (fn [env] (expr/evaluate expression env)))

(defn- application
  "The closure of the well-shaped application `[op & args]`; each branch
   answers what expr/evaluate answers for that operator, faults and Kleene
   nils included."
  [[op & args :as expression]]
  (case op
    :literal (let [v (first args)] (fn [_] v))
    :var (let [n (first args)]
           (fn [env] (if (contains? env n) (get env n) (expr/unbound-variable n))))
    :get (access (mapv closure args))
    :in (let [[value members] args]
          (if (set? members)
            (membership (closure value) members)
            (evaluated expression)))
    :and (kleene (mapv closure args) false? false true)
    :or (kleene (mapv closure args) true? true false)
    :not (let [p (closure (first args))]
           (fn [env] (let [value (p env)] (if (expr/fault? value) value (not value)))))
    :implies (implication (mapv closure args))
    :if (let [[condition then else] (mapv closure args)]
          (fn [env]
            (let [value (condition env)]
              (if (expr/fault? value) value (if value (then env) (else env))))))
    (if-let [f (arithmetic op)]
      (valued-call f (mapv closure args))
      (evaluated expression))))

(defn closure
  "A function of the environment answering what expr/evaluate answers for
   `expression`. A malformed expression keeps expr/evaluate's own refusal,
   raised when it is evaluated, never before."
  [expression]
  (cond
    (not (vector? expression)) (fn [_] expression)
    (not (expr/expression? expression)) (evaluated expression)
    :else (application expression)))
