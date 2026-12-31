;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.memory.guard-refresh-test
  "Contract tests for the guard-rule write hook: a SUCCESSFUL write that names
   a guard-rule entry refreshes the guard exactly once; any other write, and
   any failed write, never does.

   Every effect is a stub behind a port: the core write is a handler fn, the
   prior-entry read is `:get-entry`, the refresh is a counting
   `:on-guard-rule-written!`. No with-redefs."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.protocol :as proto]
            [hive-dsl.result :as r]
            [hive-knowledge.guard.addon :as ga]
            [hive-knowledge.memory.guard-refresh :as sut]
            [hive-spi.guard.ports :as gp]
            [hive-knowledge.guard.isolated-ledger :as il]))

;; =============================================================================
;; Fixtures (stubs behind ports)
;; =============================================================================

(use-fixtures :each il/isolated-ledger)

(def ^:private rule-block
  "```guard-rule\n{:rule/id :t/deny-sed :rule/phases #{:pre-tool} :rule/verdict :deny}\n```")

(def ^:private rule-add  {:type "decision" :tags ["guard-rule"] :content rule-block})
(def ^:private plain-add {:type "note" :tags ["misc"] :content "just a note"})

(def ^:private ok-answer   {:text "ok"})
(def ^:private err-answer  {:text "{\"error\":\"boom\"}" :isError true})

(defn- stub-parse
  "Parse port: \"ok\" reads as a success map, anything else as an error map."
  [text]
  (if (= text "ok") {:id "20261003-x"} {:error "boom"}))

(defn- ports
  "Ports whose refresh counts into `calls`, whose prior-entry read answers
   from `entries` (id -> entry)."
  ([calls] (ports calls {}))
  ([calls entries]
   {:deps-fn                (fn [] {:get-entry (fn [id] (r/ok (get entries id)))})
    :parse                  stub-parse
    :on-guard-rule-written! (fn [] (swap! calls inc))}))

(defn- answering
  "A write handler stub standing in for the core proxy: returns `answer`."
  [answer]
  (fn [_params] answer))

(defn- refreshes
  "How many refreshes one `command` write with `params` triggers when core
   answers `answer`."
  ([command params answer] (refreshes command params answer {}))
  ([command params answer entries]
   (let [calls (atom 0)
         h     (sut/refreshing (ports calls entries) command (answering answer))]
     (h params)
     @calls)))

;; =============================================================================
;; Pure decisions
;; =============================================================================

(deftest write-succeeded?-reads-core-answer
  (is (true?  (sut/write-succeeded? ok-answer {:id "x"})))
  (is (false? (sut/write-succeeded? err-answer {:error "boom"})) "flagged error")
  (is (false? (sut/write-succeeded? {:text "x"} {:error "boom"})) "error in the JSON")
  (is (false? (sut/write-succeeded? {:text "x"} nil)) "unreadable is not a success")
  (is (false? (sut/write-succeeded? nil {:id "x"}))))

(deftest edit-names-rule?-sees-both-sides-of-the-edit
  (let [rule-entry {:tags ["guard-rule"] :content rule-block}
        note-entry {:tags ["misc"] :content "x"}]
    (is (true?  (sut/edit-names-rule? note-entry {:tags ["guard-rule"]})) "becomes a rule")
    (is (true?  (sut/edit-names-rule? rule-entry {:tags ["misc"] :content "x"})) "stops being a rule")
    (is (true?  (sut/edit-names-rule? rule-entry {:content rule-block})) "edits a rule")
    (is (false? (sut/edit-names-rule? note-entry {:content "y"})) "a note stays a note")
    (is (false? (sut/edit-names-rule? rule-entry {:abstraction_level 2}))
        "a field that cannot change the rule set")))

;; =============================================================================
;; The hook
;; =============================================================================

(deftest a-successful-guard-rule-add-refreshes-exactly-once
  (is (= 1 (refreshes "add" rule-add ok-answer))))

(deftest a-non-rule-add-never-refreshes
  (is (zero? (refreshes "add" plain-add ok-answer))))

(deftest a-failed-write-never-refreshes
  (testing "core flagged the write as an error"
    (is (zero? (refreshes "add" rule-add err-answer))))
  (testing "core's answer is unreadable"
    (is (zero? (refreshes "add" rule-add {:text "garbage"})))))

(deftest batch-add-refreshes-once-when-any-op-is-a-rule
  (is (= 1 (refreshes "batch-add" {:operations [plain-add rule-add rule-add]} ok-answer)))
  (is (zero? (refreshes "batch-add" {:operations [plain-add plain-add]} ok-answer))))

(deftest edit-refreshes-when-the-prior-entry-was-a-rule
  (let [entries {"r1" {:tags ["guard-rule"] :content rule-block}
                 "n1" {:tags ["misc"] :content "x"}}]
    (is (= 1 (refreshes "edit" {:id "r1" :tags ["misc"]} ok-answer entries))
        "removing the tag from a rule disarms it, so the guard must re-read")
    (is (zero? (refreshes "edit" {:id "n1" :content "y"} ok-answer entries)))
    (is (= 1 (refreshes "batch-edit"
                        {:operations [{:id "n1" :content "y"} {:id "r1" :content rule-block}]}
                        ok-answer entries)))))

(deftest the-hook-is-total
  (testing "a throwing refresh port leaves the write's answer untouched"
    (let [h (sut/refreshing (assoc (ports (atom 0)) :on-guard-rule-written!
                                   (fn [] (throw (ex-info "refresh down" {}))))
                            "add" (answering ok-answer))]
      (is (= ok-answer (h rule-add)))))
  (testing "an unreadable prior entry skips the refresh, never the write"
    (let [calls (atom 0)
          h     (sut/refreshing (assoc (ports calls) :deps-fn
                                       (fn [] {:get-entry (fn [_] (r/err :mem/down {}))}))
                                "edit" (answering ok-answer))]
      (is (= ok-answer (h {:id "r1" :content rule-block})))
      (is (zero? @calls)))))

(deftest other-commands-are-not-rule-writes
  (is (= (r/ok false) (sut/rule-write? {} "get" rule-add))))

;; =============================================================================
;; an earlier bug report: an edit that never reaches the memory
;; supertool (core's own edit handler) must still refresh the guard. Every
;; core write announces itself on hive-mcp's write-events; the listener reads
;; that.
;; =============================================================================

(deftest write-event-names-rule?-reads-the-written-entry
  (is (true?  (sut/write-event-names-rule? {:op :updated :tags ["guard-rule" "git"]})))
  (is (true?  (sut/write-event-names-rule? {:op :added :tags ["guard-rule"]})))
  (is (true?  (sut/write-event-names-rule? {:op :updated :tags ["misc"] :fields [:tags]}))
      "a tag rewrite may have removed the rule tag")
  (is (false? (sut/write-event-names-rule? {:op :updated :tags ["misc"] :fields [:content]})))
  (is (false? (sut/write-event-names-rule? {:op :deleted :tags ["guard-rule"]})))
  (is (false? (sut/write-event-names-rule? nil))))

(deftest a-core-edit-of-a-guard-rule-refreshes-through-write-events
  (let [notify!   (requiring-resolve 'hive-mcp.events.write-events/notify!)
        register! (requiring-resolve 'hive-mcp.events.write-events/register-listener!)
        unreg!    (requiring-resolve 'hive-mcp.events.write-events/unregister-listener!)
        calls     (atom 0)
        k         ::test-guard-refresh]
    (register! k (sut/write-listener {:on-guard-rule-written! #(swap! calls inc)}))
    (try
      ;; exactly what core's crud.edit/apply-edit! announces after a write
      (notify! :updated {:id "20261112151238-371614ae" :memory-type "convention"
                         :tags ["guard-rule" "git"] :fields [:content]})
      (is (= 1 @calls) "an edit of a guard-rule entry refreshed the guard")
      (notify! :updated {:id "n1" :memory-type "note" :tags ["misc"] :fields [:content]})
      (is (= 1 @calls) "an edit of a note did not")
      (testing "a throwing refresh never breaks the write"
        (register! k (sut/write-listener {:on-guard-rule-written! #(throw (ex-info "down" {}))}))
        (is (nil? (notify! :updated {:id "r" :tags ["guard-rule"] :fields [:content]}))))
      (finally (unreg! k)))))

;; =============================================================================
;; Acceptance: write a deny rule, the next matching call is refused
;; =============================================================================

(def ^:private deny-sed
  {:rule/id :t/deny-sed
   :rule/phases #{:pre-tool}
   :rule/match {:match/tool ["Bash"] :match/input-pattern "sed"}
   :rule/verdict :deny
   :rule/reason "structural edits go through carto"})

(defn- memory-source
  "An IGuardRuleSource over the `store` atom, standing in for memory."
  [store]
  (reify gp/IGuardRuleSource
    (source-id [_] :source/test-memory)
    (load-rules [_] (vec @store))))

(deftest a-written-deny-rule-fires-on-the-next-call-without-a-manual-refresh
  (let [store (atom [])
        a     (ga/make-addon)
        ;; The write stub: core "stores" the rule, answering success. The
        ;; port is the real guard refresh, as memory.tools wires it.
        write (sut/refreshing {:deps-fn                (fn [] {})
                               :parse                  stub-parse
                               :on-guard-rule-written! ga/refresh!}
                              "add"
                              (fn [_] (swap! store conj deny-sed) ok-answer))
        sed   {:tool "Bash" :input {:command "sed -i 's/a/b/' x.clj"}}]
    (try
      (proto/initialize! a {:sources [(memory-source store)] :mode :enforce
                            :ledger-path false
                            ;; a frozen clock: the periodic path cannot fire
                            :clock (constantly 1000)})
      (is (not (ga/denied? (ga/decide :mcp sed))) "no rule yet")
      (write rule-add)
      (is (ga/denied? (ga/decide :mcp sed))
          "the write hook armed the rule; nobody called refresh!")
      (finally (proto/shutdown! a)))))
