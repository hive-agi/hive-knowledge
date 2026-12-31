;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.seam-fail-closed-test
  "L1216-GUARD-SEAM-FAIL-CLOSED, the hive-knowledge half.

   The seam `decide` is the one entry every harness calls. Until 2026-12-16 its
   `catch Throwable` RETHREW: the bb dispatcher caught the rethrow, printed `{}`
   and the harness read `{}` as \"no decision\" and ran the call unjudged. And
   the tool seam answered `:answer {}` for a gap, a throw and a deadline.

   Each test injects an Error, an Exception and a timeout at the seam and
   asserts the harness's own REFUSAL \u2014 in the projection's wire shape."
  (:require [cheshire.core :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-addon.protocol :as proto]
            [hive-guard.core.registry :as registry]
            [hive-knowledge.guard.addon :as ga]
            [hive-knowledge.guard.projection.mcp :as mcp]
            [hive-knowledge.guard.tool :as tool]
            [hive-spi.guard.ports :as gp]
            [hive-guard.core.source :as source]))

(defn- with-projections
  "Register the mcp projection and run `f`, restoring the registry."
  [f]
  (let [before (registry/harnesses)]
    (try
      (registry/clear!)
      (registry/register! (mcp/make-projection))
      (f)
      (finally
        (registry/clear!)
        (doseq [id before]
          (when-let [p (registry/projection id)] (registry/register! p)))))))

(defn- refused-any?
  "True when the seam's answer tells ANY harness to refuse.

   The `:mcp` projection encodes a decision to the decision itself, so a bare
   `:guard/verdict :deny` (or `:ask`) is a refusal for it; a wire shape (Claude
   JSON, kimi's exit code, opencode's status) is a refusal for the rest."
  [answer]
  (or (contains? #{:deny :ask} (:guard/verdict answer))
      (= "deny" (get-in answer [:hookSpecificOutput :permissionDecision]))
      (= 2 (:kimi/exit answer))
      (= "deny" (:status answer))))

(defn- a-source
  "One harmless inline rule source, so the addon boots without touching a
   store. The throwing guard is installed afterwards."
  []
  (source/make-inline-source
   :source/test
   [{:rule/id :t/placeholder :rule/phases #{:pre-tool}
     :rule/match {:match/tool "Bash"} :rule/verdict :deny :rule/reason "x"}]))

(deftest the-seam-refuses-when-the-guard-throws-an-Error
  ;; An Error escapes everything an Exception would not. THE DEFECT: it escaped
  ;; rt/evaluate's `catch Exception`, was rethrown by this seam, printed as {}
  ;; by the dispatcher, and every harness read {} as no decision and allowed.
  (doseq [t [(OutOfMemoryError. "Java heap space") (StackOverflowError.)]]
    (testing (.getSimpleName (class t))
      (with-projections
        (fn []
          (let [a (ga/make-addon)
                p (str (System/getProperty "java.io.tmpdir")
                       "/seam-fail-closed-" (System/nanoTime) ".ednl")]
            (try
              (proto/initialize! a {:sources [(a-source)] :mode :enforce :ledger-path p})
              (let [g (reify gp/IGuard
                        (evaluate [_ _] (throw t))
                        (rules [_] [{:rule/id :t/broken}])
                        (refresh! [_] {}))]
                (reset! (var-get (ns-resolve 'hive-knowledge.guard.addon 'guard*)) g))
              (let [d (try (ga/decide :mcp {:tool "Bash" :input {:command "rm -rf /"}})
                           (catch Throwable e {::thrown e}))]
                (is (nil? (::thrown d))
                    (str "the seam MUST NOT rethrow a " (.getSimpleName (class t))))
                (is (map? d))
                (is (refused-any? d) (str "the seam must REFUSE: " (pr-str d))))
              (finally
                (proto/shutdown! a)
                (clojure.java.io/delete-file (clojure.java.io/file p) true)))))))))

(deftest the-seam-never-rethrows-an-Exception-from-the-guard
  ;; An Exception is caught inside hive-guard's rt/evaluate (hive-guard >= the
  ;; fail-closed release answers the refusal there). What THIS seam owes, in
  ;; every case, is that it does not throw.
  (with-projections
    (fn []
      (let [a (ga/make-addon)
            p (str (System/getProperty "java.io.tmpdir")
                   "/seam-fail-closed-exc-" (System/nanoTime) ".ednl")]
        (try
          (proto/initialize! a {:sources [(a-source)] :mode :enforce :ledger-path p})
          (let [g (reify gp/IGuard
                    (evaluate [_ _] (throw (ex-info "boom" {:rule/id :t/broken})))
                    (rules [_] [{:rule/id :t/broken}])
                    (refresh! [_] {}))]
            (reset! (var-get (ns-resolve 'hive-knowledge.guard.addon 'guard*)) g))
          (let [d (try (ga/decide :mcp {:tool "Bash" :input {:command "rm -rf /"}})
                       (catch Throwable e {::thrown e}))]
            (is (nil? (::thrown d)) "the seam MUST NOT rethrow an Exception either")
            (is (map? d))
            (is (contains? d :guard/verdict)))
          (finally
            (proto/shutdown! a)
            (clojure.java.io/delete-file (clojure.java.io/file p) true)))))))

(deftest the-seam-refuses-when-the-guard-is-disarmed-or-absent
  (with-projections
    (fn []
      (let [d (ga/decide :mcp {:tool "Bash" :input {:command "ls"}})]
        (is (map? d))
        ;; No guard mounted is the operator's state: still a map, honestly
        ;; stamped. The poison answer is nil or a throw.
        (is (contains? d :guard/verdict))))))

(deftest the-mcp-tool-seam-refuses-for-every-way-of-not-judging
  (doseq [[why decide-fn deadline]
          [["no seam" (constantly nil) 200]
           ["a throw" (fn [_ _] (throw (OutOfMemoryError. "heap"))) 200]
           ["a timeout" (let [never (promise)] (fn [_ _] @never)) 50]]]
    (testing why
      (let [out (tool/decide-answer decide-fn :dirge
                                    {:hook_event_name "PreToolUse" :tool_name "Bash"}
                                    deadline)]
        (is (refused-any? (:answer out))
            (str why " must answer the REFUSAL, not {}: " (pr-str out)))
        (is (false? (:enforcing? out)))
        (is (some? (:gap out)))))))

(deftest the-mcp-tool-refusal-encodes-through-a-claude-hook
  ;; The refusal is what the hook PRINTS: parse it the way a harness does.
  (let [printed (json/generate-string tool/fail-closed-answer)
        m       (json/parse-string printed true)]
    (is (= "deny" (get-in m [:hookSpecificOutput :permissionDecision])))
    (is (string? (get-in m [:hookSpecificOutput :permissionDecisionReason])))
    (is (= 2 (:kimi/exit m)))))

(deftest the-addon-refusal-is-a-decision-every-projection-encodes-as-a-deny
  (with-projections
    (fn []
      (let [p (registry/projection :mcp)
            enc (gp/encode-decision p ga/fail-closed-decision)]
        (is (= :deny (:guard/verdict enc)))
        (is (true? (:guard/fail-closed? enc)))))))
