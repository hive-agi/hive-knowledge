;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.waiver-test
  "The guard waiver: session-scoped, expiring, human-granted (card
   20260924165826-114cc6bd). Pure, so no clock, fixture or atom is needed:
   every test passes the store and `now` explicitly."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-dsl.result :as r]
            [hive-knowledge.guard.waiver :as w]
            [hive-spi.guard.decision :as gd]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-knowledge.guard.consent-stub :as stub]))

(def ^:private minute 60000)

(defn- granted
  "The store after the human grants `rule` to `sid` for `ttl-ms` at `now`."
  [store sid rule ttl-ms now]
  (:ok (w/grant store {:session-id sid :rule rule :ttl-ms ttl-ms :consent (stub/evidence {})} now)))

(defn- deny-of [rule-id]
  (assoc (gd/deny "no sed" {:guard/rule-id rule-id}) :guard/enforcing? true))

(def ^:private sed-deny (deny-of :t/deny-sed))
(defn- event-of [sid] {:session/id sid :tool/name "Bash"})

;;; --- the four behaviours the card names -------------------------------------

(deftest waived-within-ttl
  (let [store (granted w/empty-store "s1" :t/deny-sed (* 5 minute) 1000)
        out   (w/waive store sed-deny (event-of "s1") (+ 1000 minute))]
    (is (= :allow (:guard/verdict out)))
    (is (true? (:guard/waived? out)))
    (is (= :deny (:guard/would-verdict out)))
    (testing "the guard still judged it: enforcing stays true"
      (is (true? (:guard/enforcing? out))))
    (testing "the waiver that let it through is named"
      (is (= "s1" (get-in out [:guard/waiver :waiver/session-id]))))))

(deftest re-denied-after-expiry
  (let [store   (granted w/empty-store "s1" :t/deny-sed (* 5 minute) 1000)
        expires (+ 1000 (* 5 minute))]
    (is (= :allow (:guard/verdict (w/waive store sed-deny (event-of "s1") (dec expires)))))
    (testing "at the expiry instant the rule refuses again"
      (is (= sed-deny (w/waive store sed-deny (event-of "s1") expires))))
    (testing "and long after"
      (is (= sed-deny (w/waive store sed-deny (event-of "s1") (+ expires minute)))))
    (testing "a fresh grant is how it is given again"
      (let [again (granted store "s1" :t/deny-sed (* 5 minute) (+ expires minute))]
        (is (true? (:guard/waived? (w/waive again sed-deny (event-of "s1") (+ expires minute 1)))))))))

(deftest other-session-unaffected
  (let [store (granted w/empty-store "s1" :t/deny-sed (* 5 minute) 0)]
    (is (= sed-deny (w/waive store sed-deny (event-of "s2") 1)))
    (testing "an event with no session id is never waived"
      (is (= sed-deny (w/waive store sed-deny {:tool/name "Bash"} 1))))))

(deftest hook-uuid-and-coordinator-id-share-one-waiver
  ;; an earlier bug report: the PreToolUse hook names the session
  ;; UUID, the in-JVM :mcp seam names coordinator:<first 8 hex>. One operator
  ;; yes must cover both seams of the same session.
  (let [uuid  "343508da-c714-4b2e-9f1a-0123456789ab"
        coord "coordinator:343508da"]
    (testing "granted under the hook UUID, the :mcp seam is waived"
      (let [store (granted w/empty-store uuid :t/deny-sed minute 0)]
        (is (true? (:guard/waived? (w/waive store sed-deny (event-of coord) 1))))
        (is (true? (:guard/waived? (w/waive store sed-deny (event-of uuid) 1))))))
    (testing "granted under coordinator:<8hex>, the hook seam is waived"
      (let [store (granted w/empty-store coord :t/deny-sed minute 0)]
        (is (true? (:guard/waived? (w/waive store sed-deny (event-of uuid) 1))))))
    (testing "revoke under either id removes it"
      (let [store (granted w/empty-store uuid :t/deny-sed minute 0)]
        (is (= sed-deny (w/waive (w/revoke store coord :t/deny-sed) sed-deny (event-of uuid) 1)))))
    (testing "a different session prefix is not covered"
      (let [store (granted w/empty-store uuid :t/deny-sed minute 0)]
        (is (= sed-deny (w/waive store sed-deny (event-of "coordinator:deadbeef") 1)))))
    (testing "the waiver keeps the id it was granted under"
      (let [store (granted w/empty-store uuid :t/deny-sed minute 0)]
        (is (= uuid (get-in (w/waive store sed-deny (event-of coord) 1)
                            [:guard/waiver :waiver/session-id])))))))

(deftest agent-self-grant-refused
  (doseq [by [:agent :ling :coordinator nil "human"]]
    (let [res (w/grant w/empty-store
                       {:session-id "s1" :rule :t/deny-sed :ttl-ms minute :granted-by by} 0)]
      (is (r/err? res) (str "granted-by " (pr-str by)))
      (is (= :guard/waiver-self-grant (:error res)))))
  (testing "a refused grant leaves the store alone"
    (is (nil? (:ok (w/grant w/empty-store {:session-id "s1" :rule :t/x :granted-by :agent} 0))))))

;;; --- scope of a waiver ------------------------------------------------------

(deftest a-waiver-covers-only-its-rule-unless-all
  (let [named (granted w/empty-store "s1" :t/deny-sed minute 0)
        all   (granted w/empty-store "s1" :all minute 0)]
    (is (= (deny-of :t/other) (w/waive named (deny-of :t/other) (event-of "s1") 1)))
    (is (true? (:guard/waived? (w/waive all (deny-of :t/other) (event-of "s1") 1))))
    (is (true? (:guard/waived? (w/waive all sed-deny (event-of "s1") 1))))))

(deftest only-a-deny-is-downgraded
  (let [store (granted w/empty-store "s1" :all minute 0)
        ev    (event-of "s1")]
    (doseq [d [(gd/allow) (gd/warn "w" {:guard/rule-id :t/w})
               (gd/ask "a" {:guard/rule-id :t/a})]]
      (is (= d (w/waive store d ev 1))))))

(deftest the-waiver-mechanism-cannot-be-waived
  (testing "not by naming the rule"
    (let [res (w/grant w/empty-store
                       {:session-id "s1" :rule w/self-grant-rule-id :consent (stub/evidence {})} 0)]
      (is (= :guard/waiver-unwaivable (:error res)))))
  (testing "not through :all"
    (let [store (granted w/empty-store "s1" :all minute 0)
          d     (deny-of w/self-grant-rule-id)]
      (is (= d (w/waive store d (event-of "s1") 1))))))

(deftest grant-validates-the-request
  (let [req {:session-id "s1" :rule :t/x :consent (stub/evidence {})}]
    (is (r/ok? (w/grant w/empty-store req 0)))
    (testing "ttl defaults and is capped"
      (is (= w/default-ttl-ms
             (- (-> (w/grant w/empty-store req 0) :ok (get ["s1" :t/x]) :waiver/expires-at) 0)))
      (is (= :guard/waiver-invalid (:error (w/grant w/empty-store (assoc req :ttl-ms (inc w/max-ttl-ms)) 0))))
      (is (= :guard/waiver-invalid (:error (w/grant w/empty-store (assoc req :ttl-ms 0) 0))))
      (is (= :guard/waiver-invalid (:error (w/grant w/empty-store (assoc req :ttl-ms -5) 0)))))
    (testing "session and rule are required"
      (is (= :guard/waiver-invalid (:error (w/grant w/empty-store (assoc req :session-id " ") 0))))
      (is (= :guard/waiver-invalid (:error (w/grant w/empty-store (dissoc req :session-id) 0))))
      (is (= :guard/waiver-invalid (:error (w/grant w/empty-store (assoc req :rule "x") 0)))))))

(deftest regranting-extends-and-revoke-and-prune-remove
  (let [s1 (granted w/empty-store "s1" :t/x minute 0)
        s2 (granted s1 "s1" :t/x (* 10 minute) 0)]
    (is (= 1 (count s2)))
    (is (some? (w/find-waiver s2 "s1" :t/x (* 5 minute))))
    (is (nil? (w/find-waiver (w/revoke s2 "s1" :t/x) "s1" :t/x 1)))
    (is (= {} (w/prune s1 minute)))
    (is (= s1 (w/prune s1 (dec minute))))))

(deftest a-rule-specific-waiver-wins-over-all
  (let [store (-> w/empty-store
                  (granted "s1" :all (* 2 minute) 0)
                  (granted "s1" :t/deny-sed minute 0))]
    (is (= :t/deny-sed (:waiver/rule (w/find-waiver store "s1" :t/deny-sed 1))))
    (testing "and once it lapses the :all one still covers"
      (is (= :all (:waiver/rule (w/find-waiver store "s1" :t/deny-sed (+ minute 1))))))))

;;; --- deny reason hint -------------------------------------------------------

(deftest the-deny-reason-names-the-session-and-the-exact-command
  (let [out (w/with-grant-hint sed-deny (event-of "sess-42") 15)]
    (is (str/includes? (:guard/reason out) "sess-42"))
    (is (str/includes? (:guard/reason out) "project command=\"guard waiver\" session=sess-42 rule=t/deny-sed minutes=15"))
    (is (str/includes? (:guard/reason out) "Only their yes grants it"))
    (is (str/starts-with? (:guard/reason out) "no sed")))
  (testing "no session id, no hint; unwaivable rule, no hint; non-deny untouched"
    (is (= sed-deny (w/with-grant-hint sed-deny {} 15)))
    (is (= (deny-of w/self-grant-rule-id)
           (w/with-grant-hint (deny-of w/self-grant-rule-id) (event-of "s") 15)))
    (is (= (gd/allow) (w/with-grant-hint (gd/allow) (event-of "s") 15))))
  (is (= "hive-guard-grant s all 30" (w/grant-command "s" :all 30))))

(deftest the-self-grant-rule-names-the-grant-command
  (is (= :deny (:rule/verdict w/self-grant-rule)))
  (is (= w/self-grant-rule-id (:rule/id w/self-grant-rule)))
  (is (= w/grant-command-name (get-in w/self-grant-rule [:rule/match :match/input-pattern]))))

;;; --- trifecta over the evaluation -------------------------------------------

(def ^:private cases
  {:covered       [(granted w/empty-store "s1" :t/deny-sed minute 0) sed-deny (event-of "s1") 1]
   :expired       [(granted w/empty-store "s1" :t/deny-sed minute 0) sed-deny (event-of "s1") minute]
   :other-session [(granted w/empty-store "s1" :t/deny-sed minute 0) sed-deny (event-of "s2") 1]
   :empty-store   [w/empty-store sed-deny (event-of "s1") 1]
   :allow-passes  [(granted w/empty-store "s1" :all minute 0) (gd/allow) (event-of "s1") 1]})

(def ^:private gen-args
  (gen/let [sid     (gen/elements ["s1" "s2" nil])
            ev-sid  (gen/elements ["s1" "s2" nil])
            rule    (gen/elements [:t/a :t/b :all])
            ttl     (gen/choose 1 (* 3 minute))
            now     (gen/choose 0 (* 4 minute))
            verdict (gen/elements [:allow :warn :deny :ask])
            rid     (gen/elements [:t/a :t/b :t/c])]
    (let [store (if sid (granted w/empty-store sid rule ttl 0) w/empty-store)]
      [store
       {:guard/verdict verdict :guard/rule-id rid :guard/enforcing? true}
       (cond-> {} ev-sid (assoc :session/id ev-sid))
       now])))

(defn- waive-law
  "A decision comes back with the verdict it went in with, unless it was a
   :deny that became an :allow stamped waived; enforcing is never changed."
  [out]
  (and (map? out)
       (true? (:guard/enforcing? out))
       (if (:guard/waived? out)
         (and (= :allow (:guard/verdict out)) (= :deny (:guard/would-verdict out)))
         (nil? (:guard/would-verdict out)))))

(deftrifecta waive-contract
  hive-knowledge.guard.waiver/waive
  {:golden-path "test/golden/guard/waiver-waive.edn"
   :apply?      true
   :cases       cases
   :gen         gen-args
   :pred        waive-law
   :num-tests   300
   :mutations   [["ignores-expiry" (fn [store decision event _now]
                                     (w/waive store decision event 0))]
                 ["ignores-session" (fn [store decision event now]
                                      (w/waive store decision (assoc event :session/id "s1") now))]
                 ["waives-everything" (fn [_ decision _ _]
                                        (assoc decision :guard/verdict :allow :guard/waived? true
                                               :guard/would-verdict :deny))]]})
