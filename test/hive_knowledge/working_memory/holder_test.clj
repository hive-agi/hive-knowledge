(ns hive-knowledge.working-memory.holder-test
  "Who works a card: its claim holder, that ling's wake successors, and a ling
   spawned for the card, whatever project they run in."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.working-memory.addon :as addon]
            [hive-knowledge.working-memory.holder :as holder]))

(def ws "20261206145338-62fa303d")

(defn- host-same-lineage?
  "hive-mcp claim/same-lineage? over SLAVES, its nil = nil answer included."
  [slaves]
  (fn [caller holder task-id]
    (boolean (when-let [s (get slaves caller)]
               (or (= task-id (:task s)) (= holder (:parent s)))))))

(defn- ports [claim slaves]
  {:claim-owner   (constantly claim)
   :owner-key     identity
   :same-ling?    (fn [owner current]
                    (or (= owner current) (str/starts-with? current (str owner "-wg"))))
   :same-lineage? (host-same-lineage? slaves)})

(deftest who-works-a-card
  (testing "the holder, and the holder woken from a park"
    (is (holder/works-card? (ports "ling-a" {}) "ling-a" ws))
    (is (holder/works-card? (ports "ling-a" {}) "ling-a-wg1" ws)))
  (testing "a ling spawned for the card, claimed or not"
    (is (holder/works-card? (ports "other" {"rv" {:task ws :parent "c"}}) "rv" ws))
    (is (holder/works-card? (ports nil {"rv" {:task ws :parent "c"}}) "rv" ws)))
  (testing "anyone else does not"
    (is (not (holder/works-card? (ports "ling-a" {}) "ling-b" ws)))
    (is (not (holder/works-card? (ports "ling-a" {"ling-b" {:task "x" :parent "c"}}) "ling-b" ws))))
  (testing "an unclaimed card admits no parentless ling"
    (is (not (holder/works-card? (ports nil {"ling-b" {:task "x" :parent nil}}) "ling-b" ws))))
  (testing "no caller, no card, a port that throws: no"
    (is (not (holder/works-card? (ports "ling-a" {}) nil ws)))
    (is (not (holder/works-card? (ports "ling-a" {}) " " ws)))
    (is (not (holder/works-card? (ports "ling-a" {}) "ling-a" nil)))
    (is (not (holder/works-card? (assoc (ports "ling-a" {}) :claim-owner (fn [_] (throw (RuntimeException. "down"))))
                                 "ling-a" ws)))))

(deftest the-holder-reaches-its-card-from-another-project
  ;; frictions 20261222145414-68d86b4c, 20261223004719-65e29ec5,
  ;; 20261225133620-07e90723
  (let [caller (atom "ling-a-wg1")
        info   {:id ws :kind :card :tags ["kanban" "scope:project:delta"]}]
    (with-redefs [addon/query-directory     (constantly "/elsewhere")
                  addon/current-project-id  (constantly "hive-mcp")
                  addon/auto-scope-filter   (constantly [])
                  addon/visible-project-ids vec
                  addon/current-caller-id   (fn [] @caller)
                  holder/live-ports         (constantly (ports "ling-a" {}))]
      (is (addon/workspace-visible? {} info))
      (testing "the identity is the request's, never a param the model writes"
        (reset! caller "ling-b")
        (is (not (addon/workspace-visible? {:agent_id "ling-a" :_caller_id "ling-a"} info)))
        (reset! caller nil)
        (is (not (addon/workspace-visible? {:agent_id "ling-a"} info))))
      (testing "an enclaved project stays hidden from the holder"
        (reset! caller "ling-a")
        (with-redefs [addon/visible-project-ids (constantly [])]
          (is (not (addon/workspace-visible? {} info)))))
      (testing "the rule is for cards: a plan has no holder"
        (is (not (addon/workspace-visible? {} (assoc info :kind :plan))))))))
