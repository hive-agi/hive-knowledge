(ns hive-knowledge.pre-tool-use-test
  "IPreToolHook registry and short-circuit semantics of `run-pre-tool-checks`.

   Hooks are stub records satisfying the port (no with-redefs). The golden
   pins the verdict for a fixed hook chain; the property checks, for any
   chain of allow/deny/throw/malformed stubs, that the verdict is the first
   non-allow hook's denial and that later hooks never run."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-knowledge.pre-tool-use :as ptu]
            [hive-test.golden :as golden]
            [malli.core :as m]))

(defrecord StubHook [kind calls]
  ptu/IPreToolHook
  (pre-tool-check [_ tool-name _params _context]
    (swap! calls conj tool-name)
    (case kind
      :allow     {:allowed true}
      :deny      {:allowed false :reason (str "no " tool-name)}
      :throw     (throw (ex-info "boom" {}))
      :malformed {:verdict :yes})))

(use-fixtures :each (fn [t] (ptu/clear-hooks!) (try (t) (finally (ptu/clear-hooks!)))))

(defn- run-chain [kinds]
  (ptu/clear-hooks!)
  (let [calls (atom [])]
    (doseq [k kinds] (ptu/register-hook! (->StubHook k calls)))
    {:verdict (ptu/run-pre-tool-checks "file_write" {} {:agent-role :ling})
     :calls   (count @calls)}))

(defn- project [{:keys [verdict calls]}]
  {:allowed (:allowed verdict)
   :reason  (:reason verdict)
   :hook    (some-> (:hook verdict) .getSimpleName)
   :calls   calls})

(golden/deftest-golden pre-tool-checks-golden
  "test/golden/pre_tool_use/run-pre-tool-checks.edn"
  (into (sorted-map)
        (for [chain [[] [:allow] [:allow :allow] [:deny] [:allow :deny :allow]
                     [:throw :allow] [:malformed] [:allow :malformed :deny]]]
          [(pr-str chain) (project (run-chain chain))])))

(defspec first-non-allow-hook-decides 100
  (prop/for-all [kinds (gen/vector (gen/elements [:allow :deny :throw :malformed]) 0 6)]
    (let [{:keys [verdict calls]} (run-chain kinds)
          stop (first (keep-indexed (fn [i k] (when (not= :allow k) i)) kinds))]
      (and (m/validate ptu/Verdict verdict)
           (if stop
             (and (false? (:allowed verdict))
                  (= (inc stop) calls)
                  (= StubHook (:hook verdict)))
             (and (= {:allowed true} verdict)
                  (= (count kinds) calls)))))))

(deftest register-hook-rejects-non-hooks
  (is (thrown? clojure.lang.ExceptionInfo (ptu/register-hook! {:not :a-hook})))
  (is (= [] (ptu/get-hooks))))

(deftest register-get-clear-roundtrip
  (let [h (->StubHook :allow (atom []))]
    (is (nil? (ptu/register-hook! h)))
    (is (= [h] (ptu/get-hooks)))
    (is (nil? (ptu/clear-hooks!)))
    (is (= [] (ptu/get-hooks)))))
