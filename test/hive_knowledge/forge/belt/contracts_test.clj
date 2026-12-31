(ns hive-knowledge.forge.belt.contracts-test
  "Facets for hive-knowledge.forge.belt driven by its `m/=>` contracts. The
   handler contracts state their ports (kill-fn, list-fn, spawn-fn, clock-fn)
   as malli function schemas, so the trifectas generate the stubs too. The
   golden runs the whole belt through hive.events.fsm with plain-fn ports."
  (:require [clojure.test :refer [deftest is]]
            [malli.core :as m]
            [hive-knowledge.forge.belt :as kb]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(defn- contract-in
  "The arglist schema of FN-SYM's registered `m/=>` contract in forge.belt."
  [fn-sym]
  (-> (m/function-schemas) (get-in ['hive-knowledge.forge.belt fn-sym :schema])
      m/schema m/children first m/form))

(def ^:private cycle-keys [:phase :cycle-start :smite-result :survey-result :spark-result :error])

(hst/deftrifecta-from-schema handle-start-law
  hive-knowledge.forge.belt/handle-start
  {:in        (contract-in 'handle-start)
   :out       [:map [:phase [:= ::kb/smite]] [:cycle-start :string] [:error :nil]]
   ;; the cycle markers are reset, every other key of the state survives
   :rel       (fn [[_ data] out]
                (= (apply dissoc data cycle-keys) (apply dissoc out cycle-keys)))
   :num-tests 100})

(hst/deftrifecta-from-schema handle-smite-law
  hive-knowledge.forge.belt/handle-smite
  {:in        (contract-in 'handle-smite)
   :out       [:map [:phase [:= ::kb/survey]] [:total-smited :int]]
   ;; the running total grows by exactly what kill-fn reported
   :rel       (fn [[_ data] out]
                (= (:total-smited out)
                   (+ (:total-smited data) (get-in out [:smite-result :count] 0))))
   :num-tests 100})

(hst/deftrifecta-from-schema handle-spark-law
  hive-knowledge.forge.belt/handle-spark
  {:in        (contract-in 'handle-spark)
   :out       [:map [:phase [:= ::kb/cycle-complete]] [:strike-count pos-int?] [:total-sparked :int]]
   :rel       (fn [[_ data] out]
                (and (= (:strike-count out) (inc (or (:strike-count data) 0)))
                     (= (:total-sparked out)
                        (+ (:total-sparked data) (get-in out [:spark-result :count] 0)))))
   :num-tests 100})

(hst/deftrifecta-predicate quenched?-law
  hive-knowledge.forge.belt/quenched?
  {:schema [:map [:quenched? [:= true]]]})

(hst/deftrifecta-predicate has-tasks?-law
  hive-knowledge.forge.belt/has-tasks?
  {:schema [:map [:survey-result [:map [:count pos-int?]]]]})

(def ^:private stub-resources
  "Every port a plain fn; the clock is pinned so the golden is stable."
  {:directory "/p" :config {:max-slots 2}
   :agent-ops {:kill-fn (fn [_ project] {:smited [project] :failed [] :count 1})
               :spawn-fn (fn [o] {:spawned (mapv :id (:tasks o)) :failed [] :count (count (:tasks o))})
               :dispatch-fn (fn [_ _] true) :wait-ready-fn (fn [_] true)}
   :kanban-ops {:list-fn (fn [_] {:tasks [{:id "t1"} {:id "t2"}] :count 2})
                :update-fn (fn [_ _] true)}
   :scope-fn (fn [_] "proj") :clock-fn (constantly "T0")})

(deftest-golden belt-outcomes-golden
  "test/golden/forge/belt-outcomes.edn"
  {:strike     (kb/run-single-strike stub-resources)
   :no-tasks   (kb/run-single-strike (assoc-in stub-resources [:kanban-ops :list-fn]
                                               (fn [_] {:tasks [] :count 0})))
   :invalid    (kb/run-belt (kb/compile-belt) (dissoc stub-resources :scope-fn :kanban-ops))
   :validation (kb/validate-resources (assoc stub-resources :directory 7))})

(deftest handle-error-always-throws-with-the-phase
  (let [e (try (kb/handle-error nil {:error :boom :data {:phase ::kb/spark}}) nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (= {:phase ::kb/spark :error :boom} (select-keys (ex-data e) [:phase :error])))))
