;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.findings.addon-test
  "memory command=finding / finding-resolve / finding-list, reached the way
   the host reaches them: through the hive-addon command registry, with a
   stub store installed in the hive-spi store registry and a stub card sink."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.registry.commands :as addon-cmds]
            [hive-knowledge.findings.addon :as addon]
            [hive-knowledge.findings.store-test :as st]
            [hive-knowledge.host.memory-types :as host-types]
            [hive-spi.memory.registry :as registry]))

(def ^:dynamic *store* nil)
(def ^:dynamic *sink* nil)

(use-fixtures :each
  (fn [t]
    (let [store (st/stub-store) sink (st/stub-sink)]
      (#'hive-knowledge.findings.store/reset-memo!)
      (registry/set-store! store)
      (addon-cmds/contribute! "memory" addon/contributor addon/commands)
      (try (binding [*store* store *sink* sink addon/*card-sink* sink] (t))
           (finally
             (addon-cmds/retract! "memory" addon/contributor)
             (registry/unregister-store! :default))))))

(defn- call [cmd params]
  (let [{:keys [handler]} (get (addon-cmds/get-commands "memory") cmd)]
    (edn/read-string (:text (handler (assoc params :command cmd))))))

(def params
  {:finding_source "hive-test" :finding_kind "failed" :detected_at "e2e"
   :run "run-1" :service "billing" :subject "billing.handlers/charge"
   :layer "http" :reason "status-mismatch"})

(deftest a-trailing-help-answers-help-and-runs-nothing
  ;; Review round 4, L4: the roots are opaque (addon-contributed), so the
  ;; host's generic help hands the call to the handler, which ran the verb
  ;; against an empty params map. `finding-list help` listed the findings.
  ;; the help body is prose, not EDN, so it is read off the reply directly
  (let [reply (fn [cmd] ((:handler (get (addon-cmds/get-commands "memory") cmd))
                         {:command (str cmd " help")}))]
    (doseq [cmd ["finding" "finding-resolve" "finding-list"]]
      (testing (str cmd " help")
        (let [r (reply cmd)
              t (:text r)]
          (is (= "text" (:type r)))
          (is (not (:isError r)))
          (is (string? t))
          (is (str/includes? t (str "command=" cmd))
              (str "names its own verb: " t))
          (is (str/includes? t "Params:"))
          (is (str/includes? t "Example:")))))
    (is (empty? @(:entries *store*)) "no finding was written")
    (is (empty? @(:calls *sink*)) "no card was opened")
    (is (empty? @(:writes *store*)) "and neither was anything else")
    (testing "the same verbs without help still run"
      (is (= :opened (:status (call "finding" params))))
      (is (= 1 (count @(:entries *store*))))
      (is (= 1 (count @(:cards *sink*)))))))

(deftest the-three-verbs-are-contributed
  (is (every? (set (keys (addon-cmds/get-commands "memory"))) ["finding" "finding-resolve" "finding-list"])))

(deftest install-registers-type-and-commands
  (addon-cmds/retract! "memory" addon/contributor)
  (let [seen (atom [])
        r (binding [host-types/*writer* (fn [k v] (swap! seen conj k))] (addon/install!))]
    (is (= [:finding] @seen))
    (is (= #{"finding" "finding-resolve" "finding-list"} (set (:commands r))))
    (is (contains? (addon-cmds/get-commands "memory") "finding"))))

(deftest same-finding-twice-is-one-entry-one-card-count-two
  (let [a (call "finding" params)
        b (call "finding" (assoc params :run "run-2"))]
    (is (= :opened (:status a)))
    (is (= :sighted (:status b)))
    (is (= (:finding-id a) (:finding-id b)))
    (is (= 2 (:count b)))
    (is (= 1 (count @(:entries *store*))))
    (is (= 1 (count @(:cards *sink*))))
    (is (= "[FINDING] billing.handlers/charge: status-mismatch"
           (get-in @(:cards *sink*) ["card-1" :request :title])))))

(deftest the-subject-must-be-canonical
  (testing "a map subject is refused with :findings/not-canonical, nothing written"
    (let [r (call "finding" (assoc params :subject {:event "a" :path "/x"}))]
      (is (= :invalid (:status r)))
      (is (= :findings/not-canonical (:error r)))
      (is (= "subject" (:field r)))
      (is (contains? (:errors r) "subject"))
      (is (empty? @(:entries *store*)))
      (is (empty? @(:cards *sink*)))))
  (testing "a vector subject of keywords is accepted"
    (let [r (call "finding" (assoc params :subject [:billing/charge :step]))]
      (is (= :opened (:status r)))
      (is (= 1 (count @(:entries *store*)))))))

(deftest busy-passes-through-the-verb
  (let [fp (hive-knowledge.findings.core/fingerprint
            (addon/params->finding params))]
    (binding [hive-knowledge.findings.store/*lock-wait-ms* 100]
      (let [l (#'hive-knowledge.findings.store/stripe fp)
            held (java.util.concurrent.CountDownLatch. 1)
            done (java.util.concurrent.CountDownLatch. 1)
            holder (future (.lock l) (try (.countDown held)
                                          (.await done 3 java.util.concurrent.TimeUnit/SECONDS)
                                          (finally (.unlock l))))]
        (try
          (.await held 2 java.util.concurrent.TimeUnit/SECONDS)
          (is (= {:status :busy :fingerprint fp} (call "finding" params)))
          (is (empty? @(:entries *store*)))
          (finally (.countDown done) (deref holder 3000 :timeout)))))))

(deftest entries-are-scoped-to-a-project
  (testing "default: the service under test"
    (let [id (:finding-id (call "finding" params))]
      (is (= "billing" (:project-id (get @(:entries *store*) id))))))
  (testing "an explicit owner wins"
    (let [id (:finding-id (call "finding" (assoc params :subject "o/op" :owner "hive-billing")))]
      (is (= "hive-billing" (:project-id (get @(:entries *store*) id)))))))

(deftest resolve-help-names-ref-and-branch
  (let [{:keys [description params]} (get (addon-cmds/get-commands "memory") "finding-resolve")]
    (is (re-find #"ref" description))
    (is (re-find #"branch" description))
    (is (contains? params "ref"))
    (is (contains? params "branch"))))

(deftest replay-reference-becomes-a-card-tag
  (call "finding" (assoc params :replay {"store" "s" "run" "rp-9" "pin" {}}
                         :artifacts [{"path" "out/a.png" "sha256" "ab" "kind" "screenshot"}]))
  (is (some #{"replay:rp-9"} (get-in @(:cards *sink*) ["card-1" :request :tags]))))

(deftest invalid-input-is-explained-in-call-params
  (testing "incomplete is refused"
    (let [r (call "finding" (assoc params :finding_kind "incomplete"))]
      (is (= :invalid (:status r)))
      (is (contains? (:errors r) "finding_kind"))
      (is (empty? @(:entries *store*)))))
  (testing "a missing required param"
    (let [r (call "finding" (dissoc params :run))]
      (is (= :invalid (:status r)))
      (is (contains? (:errors r) "run")))))

(deftest resolve-fixed-without-prevented-by-is-refused
  (let [id (:finding-id (call "finding" params))
        refused (call "finding-resolve" {:id id :resolution "fixed" :introduced_at "code"})]
    (is (= :invalid (:status refused)))
    (is (contains? (:errors refused) "prevented-by"))
    (is (some #{"finding-status:open"} (:tags (get @(:entries *store*) id))))
    (testing "none needs a reason"
      (is (= :invalid (:status (call "finding-resolve" {:id id :resolution "fixed" :introduced_at "code" :prevented_by "none"}))))
      (is (= :resolved (:status (call "finding-resolve" {:id id :resolution "fixed" :introduced_at "code"
                                                         :prevented_by "none" :reason "third-party"
                                                         :ref "abc123" :branch "staging"})))))
    (is (some #{"finding-status:resolved/fixed"} (:tags (get @(:entries *store*) id))))))

(deftest resolve-with-a-declaration
  (let [id (:finding-id (call "finding" params))
        r  (call "finding-resolve" {:id id :resolution "fixed" :introduced_at "design"
                                    :prevented_by "law/charge-positive" :ref "abc123" :branch "main"})]
    (is (= :resolved (:status r)))
    (is (some #{"finding-prevented-by:law/charge-positive"} (:tags (get @(:entries *store*) id))))
    (is (some #{"finding-resolution-branch:main"} (:tags (get @(:entries *store*) id))))
    (testing "fixed without ref or branch is refused, named in call params"
      (let [id2 (:finding-id (call "finding" (assoc params :subject "x/op")))
            r (call "finding-resolve" {:id id2 :resolution "fixed" :introduced_at "code" :prevented_by "law/x"})]
        (is (= :invalid (:status r)))
        (is (= #{"ref" "branch"} (set (keys (:errors r)))))))
    (is (= :invalid (:status (call "finding-resolve" {:resolution "wontfix"}))) "id required")))

(deftest a-store-read-failure-writes-nothing
  (reset! (:mode *store*) :down)
  (is (= :store-unavailable (:status (call "finding" params))))
  (is (= :store-unavailable (:status (call "finding-list" {}))))
  (is (empty? @(:writes *store*)))
  (is (empty? @(:calls *sink*))))

(deftest finding-list-orders-open-findings-by-count
  (call "finding" params)
  (doseq [r ["r2" "r3"]] (call "finding" (assoc params :subject "b/op" :run r)))
  (call "finding" (assoc params :subject "b/op"))
  (call "finding" (assoc params :subject "c/op" :detected_at "tlc"))
  (call "finding" (assoc params :subject "c/op" :run "r2" :detected_at "tlc"))
  (let [r (call "finding-list" {})]
    (is (= 3 (:count r)))
    (is (= [3 2 1] (mapv #(parse-long (second (re-find #"x(\d+)" %))) (:findings r))))
    (is (= {[nil :e2e] 2 [nil :tlc] 1} (:pairs r)) "pairs counted over findings")
    (testing "limit and run filter"
      (is (= 1 (:count (call "finding-list" {:limit 1}))))
      (is (= 2 (:count (call "finding-list" {:run "r2"})))))
    (testing "no store"
      (registry/unregister-store! :default)
      (is (= :no-store (:status (call "finding-list" {})))))))
