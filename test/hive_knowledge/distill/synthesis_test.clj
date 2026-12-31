;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.distill.synthesis-test
  "Config reader and the :synthesis adapter, over run-synthesis's own
   injected deps (:models, :backend-for, :attempt). No with-redefs."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.distill.adapters :as adapters]
            [hive-knowledge.distill.config :as cfg]
            [hive-knowledge.distill.crystallize :as cz]
            [hive-knowledge.distill.synthesis :as sut]))

;; --- config -------------------------------------------------------------------

(deftest normalize-defaults-and-junk
  (is (= cfg/defaults (cfg/normalize nil)))
  (is (= cfg/defaults (cfg/normalize "junk")))
  (is (false? (:enabled? (cfg/normalize {:enabled? "true"}))) "only literal true enables")
  (is (= {:enabled? true :mode :ling :model "venice:some-model" :per-wrap-cap 2
          :per-day-cap 9 :sweep-batch 3 :entry-duration "medium" :ledger-path "/tmp/l.edn"}
         (cfg/normalize {:enabled? true :mode "ling" :model " venice:some-model "
                         :per-wrap-cap 2 :per-day-cap 9 :sweep-batch 3 :entry-duration :medium
                         :ledger-path " /tmp/l.edn "})))
  (is (= cfg/defaults (cfg/normalize {:model "" :per-wrap-cap -1 :per-day-cap 1.5
                                      :sweep-batch nil :entry-duration "forever" :mode 7}))))

(deftest read-config-uses-the-reader-and-path
  (let [asked (atom nil)]
    (is (true? (:enabled? (cfg/read-config (fn [p] (reset! asked p) {:enabled? true})))))
    (is (= [:kg-lifecycle :distill] @asked)))
  (is (= cfg/defaults (cfg/read-config nil)))
  (is (= cfg/defaults (cfg/read-config (fn [_] (throw (ex-info "boom" {})))))))

;; --- adapter ------------------------------------------------------------------

(def view (cz/synthetic->view {:kg-synthetic/id "s1" :kg-synthetic/type :co-access
                               :kg-synthetic/scope "hive" :kg-synthetic/members #{"a" "b"}}))
(def members [{:id "a" :type "note" :tags [] :text "A"} {:id "b" :type "note" :tags [] :text "B"}])

(defn- deps [answer seen]
  {:btype       :venice
   :models      [[:venice "chain-model"]]
   :backend-for (fn [[provider model]] {:provider provider :model model})
   :attempt     (fn [backend messages _timeout]
                  (swap! seen conj {:backend backend :messages messages})
                  (if (string? answer) {:status :ok :content answer} answer))})

(deftest synthesis-adapter-parses-model-answer
  (let [seen (atom [])
        f (sut/synthesis-crystallizer (deps "{:action :create :type :learning :title \"T\" :content \"C\"}" seen))]
    (is (= {:action :create :type :learning :title "T" :content "C"} (f view members)))
    (is (= 1 (count @seen)))
    (is (= ["system" "user"] (map :role (:messages (first @seen)))))
    (is (= "chain-model" (get-in (first @seen) [:backend :model])))))

(deftest synthesis-adapter-malformed-and-unavailable
  (let [seen (atom [])]
    (is (= :malformed (:cause ((sut/synthesis-crystallizer (deps "sure! here it is" seen)) view members))))
    (is (= :unavailable (:cause ((sut/synthesis-crystallizer
                                  (deps {:status :failed :reason :http :http-status 401} seen))
                                 view members))))))

(deftest answer-from-result-cases
  (is (= :unavailable (:cause (sut/answer-from-result nil))))
  (is (= :unavailable (:cause (sut/answer-from-result {:skipped {:decision :skip}}))))
  (is (= :model (:cause (sut/answer-from-result {:content "{:action :refuse :reason \"r\"}"})))))

(deftest model-override
  (let [d {:btype :venice :models [[:venice "x"]]}]
    (is (= d (sut/with-model d nil)))
    (is (= [[:venice "m"]] (:models (sut/with-model d "m"))))
    (is (= [[:openrouter "a/b"]] (:models (sut/with-model d "openrouter:a/b"))))))

(deftest shipped-default-model-is-venice-deepseek
  ;; The dated id stands only in cfg/default-model; the provider and the model
  ;; family are what this test holds.
  (let [[_ model] (re-matches #"venice:(deepseek-.+)" cfg/default-model)]
    (is (some? model) "the shipped default is a DeepSeek model on Venice")
    (is (= cfg/default-model (:model (cfg/normalize nil))))
    (is (false? (:enabled? (cfg/normalize nil))) "the stage still ships off")
    (is (= cfg/default-model (:model (cfg/normalize {:model "  "})))
        "a blank :model falls back to the default")
    (is (= [[:venice model]]
           (:models (sut/with-model {:btype nil :models [[:venice "x"]]} cfg/default-model)))
        "provider-qualified: resolves to the :venice backend whatever :synthesis-backend says")))

(deftest missing-key-or-unreachable-provider-is-unavailable-never-a-throw
  (testing "no backend (no :venice-api-key: the factory answers nil)"
    (let [deps {:btype nil :models [] :backend-for (constantly nil)
                :attempt (fn [_ _ _] (throw (ex-info "must not be called" {})))}
          f    (sut/synthesis-crystallizer (sut/with-model deps cfg/default-model))]
      (is (= :unavailable (:cause (f view members))))))
  (testing "a backend that cannot reach the provider"
    (let [deps {:btype nil :models []
                :backend-for (fn [[p m]] {:provider p :model m})
                :attempt (fn [_ _ _] {:status :failed :reason :exception})}
          f    (sut/synthesis-crystallizer (sut/with-model deps cfg/default-model))]
      (is (= :unavailable (:cause (f view members)))))))

(deftest mode-dispatch
  (is (contains? (adapters/modes) :synthesis))
  (testing ":synthesis mode with injected deps and a :model override"
    (let [seen (atom [])
          f (adapters/crystallizer {:mode :synthesis :model "override"}
                                   {:deps (deps "{:action :refuse :reason \"r\"}" seen)})]
      (is (= :refuse (:action (f view members))))
      (is (= "override" (get-in (first @seen) [:backend :model])))))
  (testing "an unknown mode refuses as unavailable (records nothing)"
    (is (= :unavailable (:cause ((adapters/crystallizer {:mode :ling} nil) view members))))))
