(ns hive-knowledge.guard.mode-parity-test
  "Plan step-5: modes and the ledger moved into hive-guard.core. The hive.guard
   addon must answer EXACTLY as before for the same payloads, whether it is
   booted with the old-shaped config ({:mode :ledger-path}) or the plain one
   ({:guard/mode :guard/ledger}). The ledger file it writes must stay the
   format the live ~/.config/hive-mcp/guard-ledger.ednl already holds.
   Stubs only: an inline rule source and temp-file ledgers."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.protocol :as proto]
            [hive-knowledge.guard.addon :as ga]
            [hive-guard.core.source :as source]
            [hive-knowledge.guard.isolated-ledger :as il]))

(use-fixtures :each il/isolated-ledger)

(def rules
  [{:rule/id :t/deny-rm
    :rule/phases #{:pre-tool}
    :rule/match {:match/tool ["Bash"] :match/input-pattern "rm -rf"}
    :rule/verdict :deny
    :rule/reason "no"}
   {:rule/id :t/warn-grep
    :rule/phases #{:pre-tool}
    :rule/match {:match/tool ["Bash"] :match/input-pattern "grep"}
    :rule/verdict :warn
    :rule/reason "prefer carto"}])

(def payloads
  [{:tool "Bash" :input {:command "rm -rf /"}}
   {:tool "Bash" :input {:command "grep -r x src/"}}
   {:tool "Bash" :input {:command "ls"}}
   {:tool "Bash" :agent-id "coordinator" :input {:command "rm -rf ." :_caller_id "ling-7"}}
   {:tool "Bash" :agent-id "ling-9" :input {:command "rm -rf /tmp"}}
   {:phase :pre-tool :input {:command "rm -rf x"}}
   nil])

(defn- tmp [] (str (System/getProperty "java.io.tmpdir")
                   "/guard-mode-parity-" (System/nanoTime) ".ednl"))

(defn- run [config-fn]
  (let [p (tmp)
        a (ga/make-addon)]
    (try
      (proto/initialize! a (merge {:sources [(source/make-inline-source :source/t rules)]}
                                  (config-fn p)))
      (let [ds (mapv #(ga/decide :mcp %) payloads)
            s  (ga/status)]
        (proto/shutdown! a)
        {:mode      (:mode s)
         :decisions ds
         :shadowed  (:shadowed s)
         :gaps      (:gaps s)
         :lines     (str/split-lines (slurp p))})
      (finally (proto/shutdown! a) (io/delete-file (io/file p) true)))))

(defn- strip-at [line] (dissoc (edn/read-string line) :at))

(deftest old-and-new-config-give-identical-verdicts-counters-and-ledger
  (doseq [m [:shadow :enforce]]
    (testing (str m)
      (let [old (run (fn [p] {:mode m :ledger-path p}))
            new (run (fn [p] {:guard/mode m :guard/ledger {:path p}}))]
        (is (= m (:mode old) (:mode new)))
        (is (= (:decisions old) (:decisions new)))
        (is (= (:shadowed old) (:shadowed new)))
        (is (= (:gaps old) (:gaps new)))
        (is (= (map strip-at (:lines old)) (map strip-at (:lines new))))
        (is (= 3 (count (:lines old))) "every deny is in the ledger, in both modes")
        (is (= (if (= :shadow m)
                 [:allow :warn :allow :allow :allow :allow :allow]
                 [:deny :warn :allow :deny :deny :allow :allow])
               (mapv :guard/verdict (:decisions old))))
        (is (= {:undecodable-event 1} (:gaps old))
            "an undecodable payload is still a counted gap")))))

(deftest the-ledger-lines-are-the-live-edn-format
  (let [{:keys [lines]} (run (fn [p] {:mode :enforce :ledger-path p}))
        e (edn/read-string (first lines))]
    (is (every? #(str/starts-with? % "{:") lines) "EDN, one map per line")
    (is (= (prn-str e) (str (first lines) "\n")) "written with prn-str, as before")
    ;; hive-guard 0.0.14 stamps the ledger's own writes :ledger/internal? so
    ;; its external-tail tally skips lines it already counted.
    (is (= #{:rule-id :shadowed? :harness :phase :tool :input-sha :at
             :ledger/internal?}
           (set (keys e))))
    (is (true? (:ledger/internal? e)) "the guard's own writer marks its lines")))
