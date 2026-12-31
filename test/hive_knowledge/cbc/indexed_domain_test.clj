(ns hive-knowledge.cbc.indexed-domain-test
  "The card-triple spec compiles within a bounded time, and the indexed domain
   lookup answers exactly what hive-domain's scan answers."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-domain.check-machine :as check-machine]
            [hive-domain.core :as domain]
            [hive-domain.deadlock :as deadlock]
            [hive-domain.expr :as expr]
            [hive-domain.transition :as transition]
            [hive-knowledge.cbc.card-triple :as triple]
            [hive-knowledge.cbc.indexed-domain :as indexed]
            [hive-knowledge.kanban.claim-model :as model]
            [malli.core :as m]))

(def ^:private compile-deadline-ms
  "One compile of the triple spec (4878 reachable states). Through hive-domain
   0.3.2's scan of the state domain it takes more than 400 s CPU, which is what
   ran the staging gate past its 30-minute job."
  240000)

(deftest the-triple-spec-compiles-within-the-deadline
  (let [run (future (triple/compile-spec))
        compiled (deref run compile-deadline-ms ::deadline-spent)]
    (when (= ::deadline-spent compiled) (future-cancel run))
    (is (not= ::deadline-spent compiled) "compile-spec spent its deadline")
    (when (map? compiled)
      (is (= :compiled (get-in compiled [:report :status]))))))

(deftest the-index-answers-what-the-scan-answers
  (let [card (get-in (model/compile-spec) [:machines model/machine-id])
        transitions (:transitions card)
        states (take 120 (:state-domain card))
        probes (conj (vec states) (assoc (first states) :status :nowhere))
        answers (fn []
                  (vec (for [state probes
                             [id t] (sort-by key transitions)
                             input (conj (vec (:input-domain t)) {:owner :nobody})]
                         [id state input
                          (transition/enabled? t state input)
                          (transition/step t state input)
                          (transition/in-state-domain? t state)])))
        dead-ends (fn [] (mapv #(deadlock/dead-end? card %) probes))
        explored (fn [] (deadlock/undeclared-dead-ends card 400))]
    (testing "enabled?, step and in-state-domain? on members, non-members and foreign inputs"
      (is (= (answers) (indexed/with-indexed-domains (answers)))))
    (testing "dead-end? on the same states"
      (is (= (dead-ends) (indexed/with-indexed-domains (dead-ends)))))
    (testing "a bounded dead-end exploration of the claim machine"
      (is (= (explored) (indexed/with-indexed-domains (explored)))))))

(defn- outcome
  "The value of `(f)`, or the class of what it threw."
  [f]
  (try (f) (catch Exception e [:threw (class e)])))

(deftest the-closure-answers-what-expr-evaluate-answers
  (let [card (get-in (model/compile-spec) [:machines model/machine-id])
        states (take-nth 5 (:state-domain card))
        environments (for [state (conj (vec states) (assoc (first states) :status :nowhere) {})
                           input [{:owner :a} {:owner :b} {:owner :nobody} {} nil]]
                       {:state state :input input})
        expressions (concat (mapcat (fn [t] (cons (:guard t) (vals (:updates t))))
                                    (vals (:transitions card)))
                            [[:and] [:or] [:and nil true] [:or nil false] [:implies nil false]
                             [:implies true nil] [:if [:var :missing] 1 2] [:+ 1 [:var :missing]]
                             [:in [:var :state] #{1}] [:get [:var :missing] :k] [:quot 7 0]
                             [:not= 1 1 2] [:< 1 2 3] [:min 3 1 2] [:- 4] [:literal [:x]]
                             [:no-such-op 1] [:not 1 2] 42 nil
                             ;; a fault in the second argument of :get and :in
                             [:get [:literal {:k 1}] [:var :missing]]
                             [:in [:literal 1] [:var :missing]]])]
    (doseq [e expressions]
      (is (= (mapv #(outcome (fn [] (expr/evaluate e %))) environments)
             (mapv #(outcome (fn [] ((indexed/evaluate-closure e) %))) environments))
          (pr-str e)))))

(deftest the-closure-reads-booleans-and-faults-as-expr-evaluate-does
  (let [same (fn [e env]
               (is (= (outcome (fn [] (expr/evaluate e env)))
                      (outcome (fn [] ((indexed/evaluate-closure e) env))))
                   (pr-str e)))
        boxed {:f (Boolean. false) :t (Boolean. true)}]
    (testing "a boxed Boolean decides neither :and nor :or (false? and true? test identity)"
      (doseq [e [[:and [:var :f] nil] [:or [:var :t] nil] [:and nil [:var :f]]
                 [:or nil [:var :t]] [:and [:var :f]] [:or [:var :t]]]]
        (same e boxed))
      (is (nil? ((indexed/evaluate-closure [:and [:var :f] nil]) boxed)))
      (is (nil? ((indexed/evaluate-closure [:or [:var :t] nil]) boxed))))
    (testing "an arithmetic fault stops evaluation where evaluate stops"
      (doseq [n [3 28 29 30 31 32 33 40 60 61 62 64 70]]
        (same (into [:+ [:var :missing]] (concat (repeat n 1) [[:quot 1 0]])) {})
        (same (into [:+ 1] (concat (repeat n 1) [[:var :missing] [:quot 1 0]])) {})))))

(defn- malli-ok?
  "check-machine's private valid?, called through its var (the var
   indexed-domain rebinds)."
  [ctx type-id value]
  (#'check-machine/valid? ctx type-id value))

(deftest the-type-check-cache-is-keyed-by-options-and-answers-false-outside-the-type
  (let [options (fn [schema] {:registry (merge (m/default-schemas) {:t/value schema})})
        ints {:options (options :int)}
        strings {:options (options :string)}
        answers (fn [] [(malli-ok? ints :t/value 1) (malli-ok? ints :t/value "x")
                        (malli-ok? strings :t/value 1) (malli-ok? strings :t/value "x")
                        (malli-ok? ints :t/no-such-type 1)])]
    (is (= [true false false true false] (answers)))
    (is (= (answers) (indexed/with-indexed-domains (answers))))))

(deftest the-report-cache-is-keyed-by-domain-and-table
  (let [domain-of (fn [spec] (:domain (domain/check spec {:exploration-limit 1 :machine-checks []})))
        claim (domain-of model/spec)
        ;; a second, small domain: a memo keyed by anything but the domain
        ;; would answer the claim machine's report for it
        n [:get [:var :state] :n]
        tiny {:domain/id :tiny/v1 :domain/version "0.1.0"
              :types {:tiny/state [:map {:closed true} [:n [:int {:min 0 :max 2}]]]
                      :tiny/input [:enum :go]}
              :operations {} :laws {}
              :machines {:tiny/m {:state :tiny/state :initial {:n 0}
                                  :transitions {:tiny/inc {:id :tiny/inc :state :tiny/state
                                                           :input :tiny/input :input-domain [:go]
                                                           :guard [:< n 2] :updates {:n [:+ n 1]}}
                                                :tiny/reset {:id :tiny/reset :state :tiny/state
                                                             :input :tiny/input :input-domain [:go]
                                                             :guard [:= n 2] :updates {:n 0}}}}}}
        defective (domain-of tiny)
        ;; the same machine id :tiny/m with one more transition: a memo keyed
        ;; by machine ids would answer the first tiny report for it
        tiny-2 (domain-of (assoc-in tiny [:machines :tiny/m :transitions :tiny/stay]
                                    {:id :tiny/stay :state :tiny/state :input :tiny/input
                                     :input-domain [:go] :guard [:= n 1] :updates {:n 1}}))
        static (filterv #(not= :steps (:stage %)) check-machine/checks)
        answers (fn [] [(check-machine/report claim check-machine/checks)
                        (check-machine/report claim static)
                        (check-machine/report defective check-machine/checks)
                        (check-machine/report (into {} claim) check-machine/checks)
                        (check-machine/report tiny-2 check-machine/checks)])
        plain (answers)]
    (is (not= (nth plain 0) (nth plain 1)) "the two tables answer differently")
    (is (not= (nth plain 0) (nth plain 2)) "the two domains answer differently")
    (is (not= (nth plain 2) (nth plain 4)) "two domains with one machine id answer differently")
    (is (= plain (indexed/with-indexed-domains (answers))))))

(deftest the-machine-report-and-type-checks-answer-what-hive-domain-answers
  (let [domain (:domain (domain/check model/spec {:exploration-limit 1
                                                                    :machine-checks []}))
        plain (check-machine/report domain check-machine/checks)]
    (is (= plain (indexed/with-indexed-domains
                   (check-machine/report domain check-machine/checks)
                   (check-machine/report domain check-machine/checks))))
    (is (= (domain/check model/spec)
           (indexed/with-indexed-domains (domain/check model/spec))))))
