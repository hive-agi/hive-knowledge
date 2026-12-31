(ns hive-knowledge.forge-belt-defaults-test
  "The default :fb/* extension points registered by
   `register-forge-belt-defaults!`, exercised through the extension registry
   with stub agent/kanban ops (the resources map IS the port; no with-redefs).

   Golden: the end-state summary of a single strike for each outcome
   (clean, partial, failure, no tasks). Property: for any survey count and
   spawn split, outcome / success / mixed? agree with the documented
   three-way rule."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-knowledge.forge-belt-defaults :as fbd]
            [hive-knowledge.host.ext :as ext]
            [hive-test.golden :as golden]))

(def ^:private fb-keys
  "Every :fb/* point register-forge-belt-defaults! registers."
  [:fb/q1 :fb/q2 :fb/q3 :fb/q4 :fb/q5 :fb/q6
   :fb/h1 :fb/h2 :fb/h3 :fb/h4 :fb/h5 :fb/h6 :fb/h7
   :fb/s1 :fb/s2 :fb/compile :fb/run :fb/strike :fb/cont])

(defn- with-fb-defaults
  "Register the defaults for the run, then put the registry back as found:
   points that held an extension get it back, the rest are deregistered,
   so no :fb/* state leaks into namespaces that run later in the JVM."
  [t]
  (let [before (into {} (keep (fn [k] (when-let [f (ext/get-extension k)] [k f]))) fb-keys)]
    (fbd/register-forge-belt-defaults!)
    (try (t)
         (finally
           (doseq [k fb-keys]
             (if-let [f (get before k)] (ext/register! k f) (ext/deregister! k)))))))

(use-fixtures :once with-fb-defaults)

(defn- resources
  "Stub ports: `todo` tasks on the board, `ok` of them spawn, the rest fail."
  [todo ok]
  {:directory  "/tmp/forge-stub"
   :clock-fn   (constantly "2026-01-01T00:00:00Z")
   :config     {}
   :agent-ops  {:kill-fn  (fn [_dir _pid] {:count 0})
                :spawn-fn (fn [{:keys [tasks]}]
                            (let [n (min ok (count tasks))]
                              (cond-> {:count n :spawned (mapv :id (take n tasks))}
                                (< n (count tasks))
                                (assoc :failed (mapv :id (drop n tasks))))))}
   :kanban-ops {:list-fn (fn [_dir]
                           {:count todo
                            :tasks (mapv #(hash-map :id (str "t" %)) (range todo))})}})

(defn- strike [todo ok]
  ((ext/get-extension :fb/strike) (resources todo ok)))

(defn- summary [r]
  (select-keys r [:outcome :success :mixed? :strike-count :total-sparked
                  :total-smited :cycle-outcome :cycle-history]))

(golden/deftest-golden single-strike-golden
  "test/golden/forge_belt_defaults/single-strike.edn"
  (into (sorted-map)
        (for [[label todo ok] [["clean" 2 2] ["partial" 3 1] ["failure" 2 0] ["no-tasks" 0 0]]]
          [label (summary (strike todo ok))])))

(defspec strike-outcome-follows-three-way-rule 50
  (prop/for-all [todo (gen/choose 1 5)
                 ok   (gen/choose 0 5)]
    (let [r       (strike todo ok)
          spawned (min ok todo)
          failed? (< spawned todo)
          expect  (cond (not failed?) :clean (pos? spawned) :partial :else :failure)]
      (and (= expect (:outcome r))
           (= (not= :failure expect) (:success r))
           (= (= :partial expect) (:mixed? r))
           (= spawned (:total-sparked r))))))

(deftest registers-every-extension-point
  (is (every? ext/get-extension
              [:fb/q1 :fb/q2 :fb/q3 :fb/q4 :fb/q5 :fb/q6 :fb/h1 :fb/h2 :fb/h3 :fb/h4
               :fb/h5 :fb/h6 :fb/h7 :fb/s1 :fb/s2 :fb/compile :fb/run :fb/strike :fb/cont])))

(deftest continuous-belt-stops-when-all-spawns-fail
  (let [r ((ext/get-extension :fb/cont) (resources 2 0))]
    (is (= :failure (:outcome r)))
    (is (= 1 (:strike-count r)))))
