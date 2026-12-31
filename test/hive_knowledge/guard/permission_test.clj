;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-knowledge.guard.permission-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-knowledge.guard.permission :as p]
            [hive-knowledge.guard.consent-stub :as stub]))

(def request {:session "ling-123" :project "hive-assay" :reason "Implement an assay task"})

(deftest requests-have-an-explicit-scope-and-duration
  (is (= (assoc request :duration :session) (:ok (p/agent-request request))))
  (is (= (assoc request :duration :timed :minutes 120)
         (:ok (p/agent-request (assoc request :minutes "120")))))
  (doseq [bad [{:session ""} {:session nil} {:project "all"} {:project "/some/project"}
               {:project "hive-assay@branch"} {:project ""} {:reason ""}
               {:duration "forever"} {:duration "timed"} {:minutes 0} {:minutes -1}
               {:minutes 481} {:minutes 1.5} {:minutes "oops"}
               {:duration "session" :minutes 10} {:granted_by "human"}
               {:granted-by :human} {:expires-at 99999999} {:unexpected true}]]
    (testing (pr-str bad)
      (is (= :guard/permission-invalid (:error (p/agent-request (merge request bad))))))))

(deftest prompts-name-the-session-project-and-expiry
  (let [req (:ok (p/agent-request (assoc request :minutes 120)))
        prompt (p/consent-request req)]
    (is (= :guard-ask (:kind prompt)))
    (is (= "guard/session-project-scope" (:rule-id prompt)))
    (is (.contains (:call prompt) "ling-123"))
    (is (.contains (:call prompt) "hive-assay"))
    (is (.contains (:call prompt) "120 minutes"))
    (is (.contains (:reason prompt) "Other projects, sessions and guard rules"))))

(deftest timed-permissions-expire-at-the-boundary
  (let [result
        (tc/quick-check
         200
         (prop/for-all [minutes (gen/choose 1 p/max-minutes)
                       now (gen/choose 0 10000000)]
           (let [g (p/grant (:ok (p/agent-request (assoc request :minutes minutes))) now (stub/evidence {}))
                 end (+ now (* minutes 60000))]
             (and (= end (:expires-at g))
                  (= stub/approver (:granted-by g))
                  (p/active? g now)
                  (p/active? g (dec end))
                  (not (p/active? g end))
                  (not (p/active? g (inc end)))))))]
    (is (:pass? result) (pr-str result)))
  (is (p/active? (p/grant (:ok (p/agent-request request)) 0 (stub/evidence {})) Long/MAX_VALUE))
  (is (not (p/active? nil 0))))
