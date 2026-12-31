(ns hive-knowledge.cbc.roundtrip
  "Extract the decision fragment of an existing function into a refinement
   tree of hive-domain.examples.refine shape, and interpret that tree back.

   Covered: one `cond`, a `case` with a default, an `if`, an `if-not` or a
   `when`, nested inside each other, whose guards compare scalars, booleans,
   nil and keywords and whose branches return a literal or a variable. `and`,
   `or` and `not` are covered where a truth value is read: a guard, or an
   argument of `and`, `or` or `not`. Clause i of a `cond` or `case` becomes
   guard i conjoined with the negation of guards 1..i-1; a fall-through
   (`:else`, a case default, an if's else) becomes the negation of every
   guard.

   Refused, with a typed reason from `refusal-reasons`: a call bound by a
   `let`, destructuring, a map or a non-constant vector built as a value, a
   `loop` or `reduce`, a higher-order call, interop, a `case` without a
   default, `and`, `or` or `not` as an operand of a comparison, and every form
   outside the covered set.

   A refused sub-term becomes a `[:hole :M<n>]` in the tree; a form with no
   covered skeleton at the top yields `:tree nil`.

   Pure: a rewrite-clj node in, data out. `interpret` evaluates a tree under
   an env."
  (:require [clojure.string :as str]
            [hive-domain.expr :as expr]
            [rewrite-clj.node :as n]
            [rewrite-clj.parser :as p]))

;; ------------------------------------------------------------------ shapes

(def ret-var
  "The reserved result variable of hive-domain.examples.refine; every covered
   branch assigns it."
  :refine/ret)

(def refusal-reasons
  "Every typed refusal reason this namespace can emit."
  #{:let :destructuring :map-literal :vector-literal :set-literal :quote
    :reader-macro :loop :recur :reduce :higher-order-call :interop :call
    :macro :case-without-default :case-test-not-literal :cond-odd-clauses
    :arity :multi-form-body :unsupported-literal :unexpressible-value
    :unreadable :and-or-not-as-value :not-found})

(def ^:private higher-order-fns
  "Callees that take a function, refused by name as `:higher-order-call`."
  '#{reduce reduce-kv map mapv mapcat filter remove keep keep-indexed
     sort sort-by group-by partition-by frequencies every? some not-any?
     not-every? juxt comp partial apply walk postwalk prewalk tree-seq
     repeatedly})

(def ^:private interop-heads
  "Heads that mean Java interop."
  '#{. .. new})

(def ^:private guard-heads
  "Comparison and boolean operators a guard may be built from. `nil?`,
   `true?`, `false?` are rewritten to `:=` against the value."
  '#{= not= < <= > >= and or not nil? true? false?})

(def ^:private macro-heads
  "Macro heads that are neither covered nor a plain call; refused as `:macro`."
  '#{let when-let if-let when-some if-some -> ->> cond-> cond->> some->
     some->> doto as-> when-first binding with-open lazily})

;; --------------------------------------------------------------- node tools

(defn- safe-sexpr
  "`node` read as a Clojure form, or `::unreadable`."
  [node]
  (try (n/sexpr node) (catch Exception _ ::unreadable)))

(defn- tag-of [node] (when node (n/tag node)))

(defn- kids
  "Child nodes of `node`, whitespace, commas and comments dropped."
  [node]
  (into [] (remove #(contains? #{:whitespace :newline :comma :comment} (n/tag %)))
        (n/children node)))

(defn- at-node
  "Position of `node` for a refusal: `{:row :col}` when rewrite-clj carries it,
   `{}` otherwise."
  [node]
  (let [m (try (meta node) (catch Exception _ nil))]
    (if (map? m) (select-keys m [:row :col :line :column]) {})))

(defn- token? [node k] (and (= :token (tag-of node)) (= k (safe-sexpr node))))

(defn- else? [node] (or (token? node :else) (token? node 'else)))

(defn- symbol-node? [node]
  (and (= :token (tag-of node)) (symbol? (safe-sexpr node))))

(defn- integer-literal? [node]
  (and (= :token (tag-of node)) (integer? (safe-sexpr node))))

(defn- other-literal? [node]
  (and (= :token (tag-of node))
       (let [s (safe-sexpr node)]
         (or (nil? s) (boolean? s) (keyword? s)))))

(defn- literal-node? [node] (or (integer-literal? node) (other-literal? node)))

(defn- literal-vector?
  "True when `node` is a vector whose every element is a literal."
  [node]
  (and (= :vector (tag-of node)) (every? literal-node? (kids node))))

(defn- literal-coll?
  "A constant set or vector literal, the members of an `:in`."
  [node]
  (and (contains? #{:set :vector} (tag-of node))
       (every? literal-node? (kids node))))

(defn- literal-expr
  "The Expr of a literal node: a bare value for scalars, `[:literal v]` for a
   constant collection."
  [node]
  (let [s (safe-sexpr node)]
    (if (coll? s) [:literal s] s)))

(defn- list-head
  "Head of a list node, read as a form; `::unreadable` for anything unreadable."
  [node]
  (when (= :list (tag-of node))
    (let [h (first (kids node))] (if h (safe-sexpr h) ::unreadable))))

(defn- arity-ok? [head k]
  (case head
    contains? (= 2 k)
    (= not= < <= > >=) (>= k 2)
    (and or) (>= k 1)
    not (= 1 k)
    (nil? true? false?) (= 1 k)
    cond (even? k)
    case (>= k 1)
    (if if-not) (or (= k 2) (= k 3))
    when (>= k 1)
    true))

;; ------------------------------------------------------------- the extractor

(defn- ctx [] {:refusals (atom []) :vars (atom #{}) :holes (atom 0)})

(defn- refuse! [c reason node path]
  (swap! (:refusals c) conj {:reason reason
                             :form (let [s (safe-sexpr node)]
                                     (if (= ::unreadable s) (str (tag-of node)) s))
                             :at (conj path (at-node node))}))

(defn- hole!
  "A fresh hole id, `:M1`, `:M2`, ..."
  [c]
  (keyword (str "M" (swap! (:holes c) inc))))

(defn- track-var! [c node]
  (swap! (:vars c) conj (symbol (name (safe-sexpr node)))))

(declare covered-form covered-miss)

(defn- operand
  "An operand of a comparison: a var or a literal, or nil with a refusal."
  [c node path]
  (cond
    (literal-node? node) (literal-expr node)
    (literal-vector? node) (literal-expr node)
    (symbol-node? node) (do (track-var! c node)
                            [:var (keyword (name (safe-sexpr node)))])
    :else (do (refuse! c :call node path) nil)))

(def ^:private truth-heads
  "Guard operators whose arguments are read as truth values."
  '#{and or not})

(declare guard-expr)

(defn- value-expr
  "`node` as an Expr in a value position (an operand of a comparison, of
   `nil?`, `true?`, `false?` or `contains?`), nil when it is not one (the
   refusal is recorded). An `and`, `or` or `not` here is refused as
   `:and-or-not-as-value`."
  [c node path]
  (if (contains? truth-heads (list-head node))
    (do (refuse! c :and-or-not-as-value node path) nil)
    (guard-expr c node path)))

(defn- truth-of
  "The Expr `e` as an argument of `:and` or `:or`: a literal or a variable is
   wrapped in `[:not [:not e]]`, its Clojure truth value (nil and false are
   false, every other value true); any other Expr is returned unchanged."
  [e]
  (if (or (not (vector? e)) (contains? #{:var :literal} (first e)))
    [:not [:not e]]
    e))

(defn- guard-expr
  "`node` as a guard Expr, nil when it is not one (the refusal is recorded).
   A bare `nil` literal becomes `[:literal nil]`. The arguments of `and`, `or`
   and `not` are read as guards, every other operand through `value-expr`."
  [c node path]
  (cond
    (literal-node? node) (if (nil? (safe-sexpr node))
                           [:literal nil]
                           (literal-expr node))
    (symbol-node? node) (do (track-var! c node)
                            [:var (keyword (name (safe-sexpr node)))])
    (= :list (tag-of node))
    (let [head (list-head node) args (subvec (kids node) 1)]
      (cond
        (= ::unreadable head) (do (refuse! c :unreadable node path) nil)
        (contains? interop-heads head) (do (refuse! c :interop node path) nil)
        (and (symbol? head) (str/starts-with? (name head) "."))
        (do (refuse! c :interop node path) nil)
        (and (symbol? head) (str/includes? (str head) "/"))
        (do (refuse! c :interop node path) nil)
        ;; a keyword head, `(:key m)`, is a map read: a destructure by another name
        (and (not (symbol? head)) (keyword? head))
        (do (refuse! c :destructuring node path) nil)
        (not (symbol? head)) (do (refuse! c :call node path) nil)
        (contains? macro-heads head) (do (refuse! c :macro node path) nil)
        (contains? higher-order-fns head) (do (refuse! c :higher-order-call node path) nil)
        ;; an operator outside the guard set is a call, whatever its arity
        (and (not (contains? guard-heads head)) (not= 'contains? head))
        (do (refuse! c :call node path) nil)
        ;; a guard operator and `contains?` are checked for arity from here on
        (not (arity-ok? head (count args))) (do (refuse! c :arity node path) nil)
        ;; `(contains? #{...} v)` is Expr `:in`; a computed set is refused
        (= 'contains? head)
        (if (literal-coll? (first args))
          (let [v (value-expr c (second args) (conj path 1))]
            (if v [:in v (literal-expr (first args))]
                (do (refuse! c :call node path) nil)))
          (do (refuse! c :call node path) nil))
        :else
        (let [read (if (contains? truth-heads head) guard-expr value-expr)
              exprs (mapv #(read c % (conj path 1)) args)]
          (cond
            (some nil? exprs) nil
            (= 1 (count exprs))
            (let [e (first exprs)]
              (case (name head)
                "not" [:not e]
                "nil?" [:= e nil]
                "true?" [:= e true]
                "false?" [:= e false]
                e))
            (contains? '#{and or} head)
            (into [(keyword (name head))] (map truth-of) exprs)
            :else (into [(keyword (name head))] exprs)))))
    (literal-vector? node) (literal-expr node)
    (= :vector (tag-of node)) (do (refuse! c :vector-literal node path) nil)
    (= :regex (tag-of node)) (do (refuse! c :reader-macro node path) nil)
    :else (do (refuse! c :unsupported-literal node path) nil)))

(defn- branch
  "A branch of a dispatch: `[:assign {:ret v}]` for a value, the nested
   statement for a covered form, else a hole with the refusal of its child."
  [c node path]
  (cond
    (literal-node? node) [:assign {:ret (literal-expr node)}]
    (literal-vector? node) [:assign {:ret (literal-expr node)}]
    (symbol-node? node) (do (track-var! c node)
                            [:assign {:ret [:var (keyword (name (safe-sexpr node)))]}])
    (= :list (tag-of node))
    (or (covered-form c node path)
        (do (covered-miss c node path (list-head node))
            (refuse! c :unexpressible-value node path)
            [:hole (hole! c)]))
    :else (do (covered-miss c node path nil) [:hole (hole! c)])))

(defn- negated
  "`guard` conjoined with the negation of every earlier guard."
  [earlier guard]
  (if (seq earlier)
    (into [:and] (concat (map #(vector :not %) earlier) [guard]))
    guard))

(defn- dispatch
  "The `[:case ...]` of ordered clauses `[[guard-expr value-node] ...]`, plus
   an optional fall-through `{:fall-guard e :fall-stmt stmt}`. Guard i is
   conjoined with the negation of guards 1..i-1 and the fall-through guard is
   the negation of all of them. A nil guard-expr becomes a hole."
  [c path clauses fall]
  ;; `(if (nil? g) ...)` and not `(or g ...)`: a `false` literal is a guard too
  (let [guards (mapv (fn [g] (if (nil? g) [:hole (hole! c)] g)) (map first clauses))
        exprs (loop [i 0 acc []]
                (if (< i (count clauses))
                  (recur (inc i) (conj acc (negated acc (nth guards i))))
                  acc))
        stmts (mapv (fn [i [_ v]] (branch c v (conj path (+ 2 (* 2 i)))))
                    (range) clauses)]
    (into [:case]
          (concat (map vector exprs stmts)
                  (when (:fall-guard fall)
                    [[(let [gs (filterv some? exprs)]
                        (cond (empty? gs) true
                              (= 1 (count gs)) [:not (first gs)]
                              :else [:not (into [:or] gs)]))
                      (:fall-stmt fall)]])))))

(defn- cond-form
  "The `[:case ...]` of a `cond`. A trailing `:else` is its fall-through; a
   `cond` with no `:else` falls through to nil, as Clojure does."
  [c node path]
  (let [body (subvec (kids node) 1)]
    (if (odd? (count body))
      (do (refuse! c :cond-odd-clauses node path) nil)
      (let [pairs (vec (partition 2 body))
            else-pair (when (and (seq pairs) (else? (first (last pairs))))
                        (last pairs))
            clauses (mapv (fn [[g v]] [(guard-expr c g (conj path 1)) v])
                          (if else-pair (vec (butlast pairs)) pairs))
            fall {:fall-guard true
                  :fall-stmt (if else-pair
                               (branch c (second else-pair) (conj path :else))
                               [:assign {:ret nil}])}]
        (dispatch c path clauses fall)))))

(defn- case-form
  "The `[:case ...]` of a `case`, its trailing default as the fall-through. A
   body of odd length holds a default (its last form); an even one is refused
   as `:case-without-default`."
  [c node path]
  (let [args (subvec (kids node) 1)
        body (subvec args 1)
        pairs (vec (partition 2 (butlast body)))]
    (cond
      (empty? args) (do (refuse! c :arity node path) nil)
      (even? (count body)) (do (refuse! c :case-without-default node path) nil)
      :else
      (let [t (operand c (first args) (conj path 1))
            constants (mapv first pairs)]
        (cond
          (nil? t) (do (refuse! c :call node path) nil)
          (not (every? #(or (literal-node? %) (literal-vector? %)) constants))
          (do (refuse! c :case-test-not-literal node path) nil)
          :else
          (let [default (last body)
                clauses (mapv (fn [[k v]] [[:= t (literal-expr k)] v]) pairs)]
            (dispatch c path clauses
                      {:fall-guard true
                       :fall-stmt (branch c default (conj path :default))})))))))

(defn- call-binding?
  "True when the `let` binding `[name init]` binds a symbol to a call."
  [[nm init]]
  (and (symbol-node? nm) (list-head init)))

(declare covered-form covered-miss)

(defn- let-form
  "A leading `let` of call bindings: the body's statement, with every bound
   name a frame variable. A binding of anything but a call is refused as
   `:destructuring` when the name is not a symbol, `:call` otherwise."
  [c node path]
  (let [args (subvec (kids node) 1)
        bindings (when (= :vector (tag-of (first args))) (kids (first args)))
        pairs (mapv vec (partition 2 bindings))]
    (if-not (and (seq pairs) (every? call-binding? pairs))
      (do (refuse! c :let node path) nil)
      (do (doseq [[nm init] pairs]
            (track-var! c nm)
            (refuse! c :let init path))
          (covered-form c (last (subvec args 1)) path)))))

(defn- covered-form
  "The statement of a covered form, nil when it is not covered at all."
  [c node path]
  (when (= :list (tag-of node))
    (let [head (list-head node)]
      (case head
        let (let-form c node path)
        cond (cond-form c node path)
        case (case-form c node path)
        if (let [args (subvec (kids node) 1)]
             (if-not (arity-ok? head (count args))
               (do (refuse! c :arity node path) nil)
               (let [t (guard-expr c (nth args 0) (conj path 1))]
                 (if (nil? t)
                   (do (refuse! c :call node path) nil)
                   (dispatch c path [[t (nth args 1)]]
                             {:fall-guard true
                              :fall-stmt (if (= 3 (count args))
                                           (branch c (nth args 2) (conj path 3))
                                           [:assign {:ret nil}])})))))
        if-not (let [args (subvec (kids node) 1)]
                 (if-not (arity-ok? head (count args))
                   (do (refuse! c :arity node path) nil)
                   (let [t (guard-expr c (nth args 0) (conj path 1))]
                     (if (nil? t)
                       (do (refuse! c :call node path) nil)
                       (dispatch c path [[[:not t] (nth args 1)]]
                                 {:fall-guard true
                                  :fall-stmt (if (= 3 (count args))
                                               (branch c (nth args 2) (conj path 3))
                                               [:assign {:ret nil}])})))))
        when (let [args (subvec (kids node) 1)]
               (cond
                 (not (arity-ok? head (count args))) (do (refuse! c :arity node path) nil)
                 (not= 2 (count args)) (do (refuse! c :multi-form-body node path) nil)
                 :else (let [t (guard-expr c (nth args 0) (conj path 1))]
                         (if (nil? t)
                           (do (refuse! c :call node path) nil)
                           (dispatch c path [[t (nth args 1)]]
                                     {:fall-guard true
                                      :fall-stmt [:assign {:ret nil}]})))))
        (do (covered-miss c node path head) nil)))))

(defn- recur?
  "True when `node` reads `recur`, so a `loop` and its body get their own
   reasons."
  [node]
  (some #(= 'recur (safe-sexpr %)) (tree-seq n/inner? n/children node)))

(defn- covered-miss
  "Record the typed reason `node` is outside the scope."
  [c node path head]
  (cond
    (nil? node) (refuse! c :unsupported-literal node path)
    (not= :list (tag-of node))
    (condp = (tag-of node)
      :map (refuse! c :map-literal node path)
      :set (refuse! c :set-literal node path)
      :vector (refuse! c :vector-literal node path)
      :quote (refuse! c :quote node path)
      :reader-macro (refuse! c :reader-macro node path)
      :regex (refuse! c :reader-macro node path)
      (refuse! c :unsupported-literal node path))
    (nil? head) (refuse! c :unreadable node path)
    (= ::unreadable head) (refuse! c :unreadable node path)
    (contains? interop-heads head) (refuse! c :interop node path)
    (and (symbol? head) (str/starts-with? (name head) "."))
    (refuse! c :interop node path)
    (and (symbol? head) (str/includes? (str head) "/"))
    (refuse! c :interop node path)
    (and (not (symbol? head)) (keyword? head)) (refuse! c :destructuring node path)
    (not (symbol? head)) (refuse! c :call node path)
    (= 'reduce head) (refuse! c :reduce node path)
    (= 'recur head) (refuse! c :recur node path)
    (= 'loop head) (do (refuse! c :loop node path)
                       ;; the loop carries its own recur, name it as well
                       (when (recur? node) (refuse! c :recur node path)))
    (= 'let head) (refuse! c :let node path)
    (contains? macro-heads head) (refuse! c :macro node path)
    (contains? higher-order-fns head) (refuse! c :higher-order-call node path)
    ;; a `case` reached here has an odd body: no default, so it throws
    (= 'case head) (refuse! c :case-without-default node path)
    (= :reader-macro (tag-of node)) (refuse! c :reader-macro node path)
    :else (refuse! c :call node path)))

;; --------------------------------------------------------------- entrypoint

(defn extract
  "Extract the decision fragment of the parsed rewrite-clj node `node`.

   Answers `{:tree triple-or-nil :refused [{:reason :form :at} ...]
   :holes [:M1 ...] :frame #{...}}`. `:refused` is every reason the form, or
   any part of it, was not fully covered; `:tree` is nil only when the top of
   the form is not covered at all. The triple carries `[:hole :P]` and
   `[:hole :Q]`, so the specification holes stay open by construction."
  [node]
  (let [c (ctx)
        stmt (covered-form c node [])]
    ;; a top-level form with no covered skeleton still names its reason
    (when (and (nil? stmt) (empty? @(:refusals c)))
      (covered-miss c node [] (list-head node)))
    {:tree (when stmt
             {:pre [:hole :P] :post [:hole :Q]
              :frame (conj @(:vars c) ret-var)
              :stmt stmt})
     :refused (vec (sort-by (comp count :at) @(:refusals c)))
     :holes (mapv #(keyword (str "M" %)) (range 1 (inc @(:holes c))))
     :frame @(:vars c)}))

(defn extract-string
  "Extract from the FIRST form of the Clojure source text `source`."
  [source]
  (let [node (try (let [root (p/parse-string source)]
                    (if (= :forms (tag-of root)) (first (n/children root)) root))
                  (catch Exception e e))]
    (if (instance? Exception node)
      {:tree nil
       :refused [{:reason :unreadable :form (.getMessage ^Exception node) :at []}]
       :holes [] :frame #{}}
      (extract node))))

(defn covered?
  "True when `node` is fully covered: a tree and not one refusal."
  [node]
  (let [{:keys [tree refused]} (extract node)] (boolean (and tree (empty? refused)))))

;; ------------------------------------------------------------- interpreter

(defn- hole-in?
  "The first `[:hole x]` inside the Expr `e`, or nil."
  [e]
  (when (vector? e)
    (if (= :hole (first e))
      (first (rest e))
      (some hole-in? (rest e)))))

(defn- holds?
  "Does guard `g` hold under `env`? `{:holds? true|false}` or `{:hole id}`
   when a hole sits in the guard, so the tree is undecided on this input."
  [g env]
  (if-let [h (hole-in? g)]
    {:hole h}
    {:holds? (boolean (expr/evaluate g env))}))

(defn interpret
  "Run the statement `stmt` under `env`. Answers `{:ret v}`, `{:hole id}` (a
   hole was reached, in a guard or a branch) or `{:no-guard true}` (no guard
   held, which a fall-through tree never yields)."
  [stmt env]
  (case (first stmt)
    :assign {:ret (expr/evaluate (get-in stmt [1 :ret]) env)}
    :hole {:hole (second stmt)}
    :case (loop [branches (rest stmt)]
            (if-let [[guard branch] (first branches)]
              (let [h (holds? guard env)]
                (cond
                  (:hole h) {:hole (:hole h)}
                  ;; Expr `:if` returns the raw branch value, so it must be
                  ;; coerced: only `true` holds a guard
                  (true? (boolean (:holds? h))) (interpret branch env)
                  :else (recur (next branches))))
              {:no-guard true}))))

(defn conform
  "Run the handwritten `f` (a function of ONE env map) and the tree's `stmt`
   over `inputs`, env maps. Answers `{:agree n :differ [...] :holes [...]
   :faults [...]}`: `:differ` rows carry both results, `:holes` names the
   inputs the tree leaves open (a hole), `:faults` the inputs a side threw on.
   A `:differ` on a non-hole input is the finding: the tree and the function
   disagree."
  [stmt f inputs]
  (reduce
   (fn [acc input]
     (try
       (let [want (f input)
             got (interpret stmt input)]
         (cond
           (:hole got) (update acc :holes conj {:input input :hole (:hole got)})
           (:no-guard got) (update acc :faults conj {:input input :error :no-guard})
           (= want (:ret got)) (update acc :agree inc)
           :else (update acc :differ conj {:input input :want want :got (:ret got)})))
       (catch Exception e
         (update acc :faults conj {:input input :error (.getMessage e)}))))
   {:agree 0 :differ [] :holes [] :faults []}
   inputs))

;; ------------------------------------------------------------------ locating

(defn- symbol-named? [node nm]
  (and (symbol-node? node) (= (name (safe-sexpr node)) nm)))

(defn body-of
  "The last child of a `defn` node: its body."
  [defn-node]
  (last (kids defn-node)))

(defn defn-named
  "The top-level `(defn ...)` / `(defn- ...)` node named `nm` in `source`, or
   nil."
  [source nm]
  (let [root (try (p/parse-string-all source) (catch Exception _ nil))]
    (when root
      (->> (kids root)
           (filter #(= :list (tag-of %)))
           (filter (fn [nd] (contains? #{'defn 'defn-} (list-head nd))))
           (filter (fn [nd] (some #(symbol-named? % nm) (take 3 (rest (kids nd))))))
           first))))

(defn extract-named
  "Extract the body of the function `nm` in `source`. `:not-found` when the
   function is not there."
  [source nm]
  (if-let [d (defn-named source nm)]
    (extract (body-of d))
    {:tree nil :refused [{:reason :not-found :form nm :at []}] :holes [] :frame #{}}))
