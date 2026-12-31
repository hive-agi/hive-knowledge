(ns hive-knowledge.hivemind.digest-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-knowledge.hivemind.digest :as digest]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def opts (digest/settings {}))

(defn- run
  "Stage 1 as the host sees it: the host strips :ts after the chain."
  [rows]
  (mapv #(dissoc % :ts) (digest/process opts rows)))

(deftest settings-fill-defaults-and-reject-junk
  (is (= {:max-words 60 :error-chars 160 :timeout-ms 20000} (digest/settings nil)))
  (is (= 10 (:max-words (digest/settings {:max-words 10}))))
  (is (= 60 (:max-words (digest/settings {:max-words -3}))))
  (is (= 60 (:max-words (digest/settings {:max-words "10"})))))

(deftest lifecycle-rows-fold-into-terminal
  (let [rows [{:a "l1" :e "started" :m "go" :ts 1}
              {:a "l2" :e "progress" :m "other" :ts 2}
              {:a "l1" :e "progress" :m "turn 1" :ts 3 :n 4}
              {:a "l1" :e "completed" :m "done: 3 tests" :ts 5}]]
    (is (= [{:a "l2" :e "progress" :m "other"}
            {:a "l1" :e "completed" :m "done: 3 tests" :n 6 :since 1}]
           (run rows)))))

(deftest ts-is-left-for-the-host
  (let [[row] (digest/process opts [{:a "l1" :e "started" :m "go" :ts 1}
                                    {:a "l1" :e "completed" :m "ok" :ts 5}])]
    (is (= 5 (:ts row)) "the transform does not rewrite :ts")
    (is (= 1 (:since row)))))

(deftest deliberate-and-ask-rows-survive-folding
  (let [rows [{:a "l1" :e "progress" :m "I found the bug" :deliberate? true :ts 1}
              {:a "l1" :e "ask" :m "which branch?" :ts 2}
              {:a "l1" :e "completed" :m "ok" :ts 3}]]
    (is (= ["progress" "ask" "completed"] (mapv :e (run rows))))
    (is (not-any? :since (run rows)))))

(deftest no-terminal-means-no-folding
  (let [rows [{:a "l1" :e "started" :m "go" :ts 1}
              {:a "l1" :e "progress" :m "p" :ts 2}]]
    (is (= (mapv #(dissoc % :ts) rows) (run rows)))))

(deftest error-reduces-to-class-status-line
  (let [raw (str "clojure.lang.ExceptionInfo: openrouter API error: 429 - rate limited {:status 429 :body \"...\"}\n"
                 "\tat hive_mcp.agent.openrouter$chat_request.invokeStatic(openrouter.clj:240)\n"
                 "\tat clojure.lang.AFn.run(AFn.java:22)")
        [row] (run [{:a "l1" :e "error" :m raw :ts 9}])]
    (is (str/starts-with? (:m row) "ExceptionInfo 429: openrouter API error"))
    (is (not (str/includes? (:m row) "\n")))
    (is (<= (count (:m row)) 160))
    (is (= 9 (:since row)))))

(deftest short-error-is-untouched
  (is (= [{:a "l1" :e "error" :m "timeout"}]
         (run [{:a "l1" :e "error" :m "timeout" :ts 1}]))))

(deftest long-message-clips-with-count
  (let [m (str/join " " (repeat 100 "word"))
        [row] (run [{:a "l1" :e "completed" :m m :ts 7}])]
    (is (= 40 (:clip row)))
    (is (= 61 (count (digest/words (:m row)))))
    (is (= 7 (:since row)))))

(deftest needs-model-only-for-long-non-error-terminals
  (let [long-m (str/join " " (repeat 80 "w"))
        [c e p] (digest/coalesce-rows opts [{:a "a" :e "completed" :m long-m}
                                            {:a "b" :e "error" :m long-m}
                                            {:a "c" :e "progress" :m long-m}])]
    (is (digest/needs-model? 60 c))
    (is (not (digest/needs-model? 60 e)))
    (is (not (digest/needs-model? 60 p)))))

(deftest terminal-ts-survives-folding
  (let [[row] (digest/coalesce-rows opts [{:a "l1" :e "started" :m "go" :ts 1}
                                          {:a "l1" :e "completed" :m "ok" :ts 5}])]
    (is (= 5 (digest/terminal-ts row)))
    (is (= 1 (digest/since row)))))

(deftest with-digest-marks-and-drops-clip
  (let [[row] (digest/coalesce-rows opts [{:a "l1" :e "completed"
                                           :m (str/join " " (repeat 90 "fact")) :ts 3}])
        out (digest/finalize (digest/with-digest row "3 tests pass"))]
    (is (= "3 tests pass" (:m out)))
    (is (:dg out))
    (is (nil? (:clip out)))
    (is (= 3 (:since out)))))

(def gen-row
  (gen/let [a (gen/elements ["l1" "l2" "l3"])
            e (gen/elements ["started" "progress" "completed" "error" "ask" "blocked"])
            m (gen/fmap #(str/join " " %) (gen/vector gen/string-alphanumeric 0 120))
            deliberate? gen/boolean
            ts gen/nat]
    (cond-> {:a a :e e :m m :ts ts}
      deliberate? (assoc :deliberate? true))))

(defspec digest-never-grows-and-never-drops-signal 100
  (prop/for-all [rows (gen/vector gen-row 0 20)]
    (let [out (run rows)
          kept (set (map (juxt :a :e) out))]
      (and (<= (count out) (count rows))
           (every? #(and (string? (:a %)) (string? (:e %))) out)
           (every? #(<= (count (digest/words (:m %))) (inc (:max-words opts))) out)
           (every? #(contains? kept [(:a %) (:e %)])
                   (filter #(or (digest/terminal? %) (:deliberate? %) (= "ask" (:e %))) rows))
           (not-any? #(some (fn [k] (= "hive-knowledge.hivemind.digest" (namespace k)))
                            (keys %))
                     out)))))

(defspec untouched-rows-carry-no-since 100
  ;; Each row gets a unique :ts, so an output row is compared with ITS OWN
  ;; input row, not with every raw message (an error that reduces to "" would
  ;; otherwise match an unrelated empty message and fail spuriously).
  (prop/for-all [rows (gen/fmap #(vec (map-indexed (fn [i r] (assoc r :ts i)) %))
                                (gen/vector gen-row 0 20))]
    (let [raw-m (into {} (map (juxt :ts :m)) rows)]
      (every? #(or (not (contains? % :since)) (:n %) (:clip %)
                   (not= (:m %) (get raw-m (:ts %))))
              (digest/process opts rows)))))

(deftest rows-after-a-terminal-are-not-folded-into-it
  (let [rows [{:a "l1" :e "started" :m "task one" :ts 1}
              {:a "l1" :e "completed" :m "done one" :ts 2}
              {:a "l1" :e "started" :m "task two" :ts 3}
              {:a "l1" :e "progress" :m "turn 1" :ts 4}]]
    (is (= [{:a "l1" :e "completed" :m "done one" :n 2 :since 1}
            {:a "l1" :e "started" :m "task two"}
            {:a "l1" :e "progress" :m "turn 1"}]
           (run rows)))))

(def gen-rows-with-later-task
  "Random rows, then one ling's terminal row followed by the start of a new
   task. Every row gets a unique :ts, so a surviving row is identifiable."
  (gen/let [rows (gen/vector gen-row 0 15)
            a (gen/elements ["l1" "l2" "l3"])
            tail (gen/vector (gen/elements ["started" "progress"]) 1 3)]
    (->> (concat rows
                 [{:a a :e "completed" :m "done"}]
                 (map (fn [e] {:a a :e e :m "next"}) tail))
         (map-indexed #(assoc %2 :ts %1))
         vec)))

(defspec rows-after-an-agents-last-terminal-survive-in-order 100
  (prop/for-all [rows gen-rows-with-later-task]
    (let [out (digest/process opts rows)
          last-term (reduce (fn [acc r] (if (digest/terminal? r) (assoc acc (:a r) (:ts r)) acc))
                            {} rows)
          later (mapv :ts (filter #(> (:ts %) (get last-term (:a %) -1)) rows))
          out-ts (mapv :ts out)]
      (and (<= (count out) (count rows))
           (= later (filterv (set later) out-ts))))))

(deftest each-task-folds-into-its-own-terminal
  (let [rows [{:a "l1" :e "started" :m "task 1" :ts 1}
              {:a "l1" :e "completed" :m "task 1 done" :ts 2}
              {:a "l1" :e "started" :m "task 2" :ts 3}
              {:a "l1" :e "progress" :m "task 2 turn" :ts 4}
              {:a "l1" :e "completed" :m "task 2 done" :ts 5}]
        [t1 t2 :as coalesced] (digest/coalesce rows)]
    (is (= 2 (count coalesced)))
    (is (= ["task 1" "task 1 done"] (digest/texts t1))
        "task 1's started row folds into task 1's terminal, not task 2's")
    (is (= ["task 2" "task 2 turn" "task 2 done"] (digest/texts t2)))
    (is (= [{:a "l1" :e "completed" :m "task 1 done" :n 2 :since 1}
            {:a "l1" :e "completed" :m "task 2 done" :n 3 :since 3}]
           (run rows)))))
