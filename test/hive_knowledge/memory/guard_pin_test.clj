;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.memory.guard-pin-test
  "The write chain the memory supertool runs: guard-rule duration pin, then
   seal prepare. Exercised through the pure prepare chain with stubs behind
   the deps ports (:get-entry, :cipher) — never through core, never with
   with-redefs. Card 20260929170637-55e471de."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-knowledge.memory.guard-pin :as gpin]
            [hive-knowledge.host.cloak :as cloak]))

(def ^:private rule-content
  "# A rule\n\n```guard-rule\n{:rule/id :guard/x}\n```\n")

(defn- deps-over
  "Use-case deps over an in-memory entry store. The seal (hive.cloak) is
   reached through hive-knowledge.host.cloak; these tests exercise the pin."
  [store]
  {:policy    {:recipients ["STUBFPR"] :topics #{"health"} :refused-types #{"plan" "role"}}
   :read-file (fn [p] (r/ok (str "file:" p)))
   :get-entry (fn [id] (r/ok (get store id)))})

(defn- ok! [res]
  (is (r/ok? res) (pr-str res))
  (:ok res))

;; =============================================================================
;; add
;; =============================================================================

(deftest add-of-a-rule-entry-is-pinned-permanent
  (doseq [[label params]
          [["tag"   {:content "prose" :tags ["guard-rule"] :duration "short"}]
           ["block" {:content rule-content :tags ["axiom"] :duration "short"}]]]
    (testing label
      (let [out (ok! (gpin/prepare-add (deps-over {}) params))]
        (is (= "permanent" (:duration out)))
        (is (= {:requested "short"} (:guard/duration-pinned out)))))))

(deftest add-of-a-non-rule-entry-is-untouched
  (let [out (ok! (gpin/prepare-add (deps-over {}) {:content "prose" :tags ["note"] :duration "short"}))]
    (is (= "short" (:duration out)))
    (is (not (contains? out :guard/duration-pinned)))))

(deftest the-pin-decides-before-sealing-hides-the-block
  (testing "a sealed rule entry is pinned first; without the cloak addon the seal refuses, never writes plaintext"
    (let [res (gpin/prepare-add (deps-over {})
                                {:content rule-content :tags ["health"]
                                 :duration "short" :sealed true})]
      (if (cloak/available?)
        (do (is (= "permanent" (:duration (:ok res))))
            (is (not (re-find #"guard-rule" (:content (:ok res)))) "content reached the output sealed"))
        (is (= :seal/cloak-absent (:error res)))))))

(deftest batch-add-pins-each-rule-operation
  (let [out (ok! (gpin/prepare-batch-add
                  (deps-over {})
                  {:operations [{:content "a" :tags ["note"] :duration "short"}
                                {:content rule-content :duration "ephemeral"}]}))
        [stripped pins] (gpin/take-pins out)]
    (is (= ["short" "permanent"] (mapv :duration (:operations out))))
    (is (= [{:requested "ephemeral" :index 1}] pins))
    (is (every? #(not (contains? % :guard/duration-pinned)) (:operations stripped)))))

;; =============================================================================
;; edit
;; =============================================================================

(deftest edit-of-duration-on-an-existing-rule-is-pinned
  (let [store {"r1" {:id "r1" :content rule-content :tags ["guard-rule"]}}
        out   (ok! (gpin/prepare-edit (deps-over store) {:id "r1" :duration "short"}))]
    (is (= "permanent" (:duration out)))
    (is (= {:requested "short"} (:guard/duration-pinned out)))))

(deftest edit-that-adds-the-tag-pins-the-entry
  (let [store {"n1" {:id "n1" :content "prose" :tags ["note"] :duration "short"}}
        out   (ok! (gpin/prepare-edit (deps-over store) {:id "n1" :tags ["note" "guard-rule"]}))]
    (is (= "permanent" (:duration out)))))

(deftest edit-whose-replace-introduces-a-block-pins-the-entry
  (let [store {"n1" {:id "n1" :content "prose PLACEHOLDER" :tags ["note"]}}
        out   (ok! (gpin/prepare-edit (deps-over store)
                                      {:id "n1" :find "PLACEHOLDER" :replace rule-content}))]
    (is (= "permanent" (:duration out)))))

(deftest edit-of-a-non-rule-entry-is-untouched
  (let [store {"n1" {:id "n1" :content "prose" :tags ["note"]}}
        out   (ok! (gpin/prepare-edit (deps-over store) {:id "n1" :duration "short"}))]
    (is (= "short" (:duration out)))
    (is (not (contains? out :guard/duration-pinned)))))

(deftest edit-not-touching-rule-shape-reads-nothing
  (let [reads (atom 0)
        deps  (assoc (deps-over {}) :get-entry (fn [_] (swap! reads inc) (r/ok nil)))
        out   (ok! (gpin/prepare-edit deps {:id "x" :abstraction_level 2}))]
    (is (zero? @reads))
    (is (= {:id "x" :abstraction_level 2} out))))

(deftest a-get-entry-failure-fails-the-edit
  (let [deps (assoc (deps-over {}) :get-entry (fn [_] (r/err :seal/core-error {:message "down"})))]
    (is (r/err? (gpin/prepare-edit deps {:id "x" :duration "short"})))))

;; =============================================================================
;; take-pins
;; =============================================================================

(deftest take-pins-strips-markers-before-core
  (is (= [{:duration "permanent"} [{:requested "short"}]]
         (gpin/take-pins {:duration "permanent" :guard/duration-pinned {:requested "short"}})))
  (is (= [{:duration "short"} []]
         (gpin/take-pins {:duration "short"}))))
