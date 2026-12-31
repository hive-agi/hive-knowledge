(ns hive-knowledge.crystal.synthesis-fallback-test
  "Multi-provider synthesis fallback regression and provider parsing contract."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-knowledge.crystal.synthesis :as synth]
            [hive-knowledge.catchup.resolve :as resolve]))

(deftrifecta provider-model-law
  hive-knowledge.crystal.synthesis/provider-model
  {:apply? true
   :golden-path "test/golden/crystal/provider-model.edn"
   :cases {:venice [:openrouter "venice:deepseek-v4-1-flash"]
           :slash [:venice "openrouter:deepseek/deepseek-v3.2"]
           :agy [:venice "agy:gemini-4-neon"]
           :unknown [:venice "unknown:custom"]
           :legacy [:venice "legacy"]
           :unset [nil "legacy"]}
   :gen (gen/tuple (gen/elements [nil :venice :openrouter])
                   (gen/elements ["venice:flash" "openrouter:deepseek/v3"
                                  "unknown:custom" "legacy" "kimi:kimi-code/k3"
                                  "agy:gemini-helium"]))
   :pred (fn [[provider model]]
           (and (or (nil? provider) (keyword? provider))
                (string? model) (not (empty? model))))
   :mutations [["ignore-prefix" (fn [[provider model]] [provider model])]
               ["always-openrouter" (fn [_] [:openrouter "wrong"])]]})

(deftrifecta failed-provider-skip-law
  hive-knowledge.crystal.synthesis/next-synthesis-models
  {:apply? true
   :golden-path "test/golden/crystal/failed-provider-skip.edn"
   :cases {:auth [[[:venice "a"] [:venice "b"] [:kimi "c"]] true]
           :transient [[[:venice "a"] [:venice "b"] [:kimi "c"]] false]
           :all [[[:venice "a"] [:venice "b"]] true]
           :interleaved [[[:venice "a"] [:kimi "b"] [:venice "c"] [:openrouter "d"]] true]}
   :gen (gen/tuple (gen/elements [[[:venice "a"] [:venice "b"] [:kimi "c"]]
                                   [[:kimi "a"] [:openrouter "b"]]
                                   [[:venice "a"] [:venice "b"]]
                                   [[:venice "a"] [:kimi "b"] [:venice "c"]]])
                   gen/boolean)
   :pred (fn [out] (or (nil? out) (sequential? out)))
   :mutations [["advance-only-one" (fn [[models _]] (next models))]
               ["skip-everything" (fn [_] nil)]]})

(deftest failed-provider-skips-its-remaining-models
  (doseq [status [401 402 403]]
    (let [seen (atom [])]
      (with-redefs-fn {#'synth/get-synthesis-models
                       (constantly [[:venice "bad"] [:venice "never"] [:kimi "good"]])
                       #'synth/make-backend identity
                       #'synth/timed-llm-attempt
                       (fn [backend _ _]
                         (swap! seen conj backend)
                         (if (= :venice (first backend))
                           {:status :failed :reason :exception :http-status status}
                           {:status :ok :content "ok"}))
                       #'synth/get-synthesis-retries (constantly 1)
                       #'synth/get-synthesis-total-timeout-ms (constantly 5000)}
        (fn []
          (is (= "ok" (:content (#'synth/run-synthesis []))))
          (is (= [[:venice "bad"] [:kimi "good"]] @seen)))))))

(deftest backend-build-failure-skips-provider
  (let [seen (atom [])]
    (with-redefs-fn {#'synth/get-synthesis-models
                     (constantly [[:venice "bad"] [:venice "never"] [:kimi "good"]])
                     #'synth/make-backend (fn [entry]
                                            (swap! seen conj entry)
                                            (when (= :kimi (first entry)) entry))
                     #'synth/timed-llm-attempt (fn [_ _ _]
                                                 {:status :ok :content "ok"})
                     #'synth/get-synthesis-retries (constantly 1)
                     #'synth/get-synthesis-total-timeout-ms (constantly 5000)}
      (fn []
        (is (= "ok" (:content (#'synth/run-synthesis []))))
        (is (= [[:venice "bad"] [:kimi "good"]] @seen))))))

(deftest configured-models-parse-known-provider-prefixes
  (with-redefs-fn {#'resolve/try-resolve-sym
                   (fn [_] (fn [path]
                             (get {[:models :synthesis]
                                   ["venice:flash" "kimi:kimi-code/k3"
                                    "unknown:custom" "openrouter:deepseek/v3"]}
                                  path)))}
    (fn []
      (is (= [[:venice "flash"] [:kimi "kimi-code/k3"]
              [nil "unknown:custom"] [:openrouter "deepseek/v3"]]
             (#'synth/get-synthesis-models))))))
