;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.memory-source-test
  "Contract tests for the memory rule source — the namespace that makes the
   axiom the single source.

   The memory surface is INJECTED through :query-fn, never redefined: these
   tests depend on the port, not on hive-mcp's CRUD concretion."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-spi.guard.ports :as gp]
            [hive-guard.core.engine :as engine]
            [hive-knowledge.guard.memory-source :as ms]
            [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-knowledge.guard.host-preds :as host-preds]
            [hive-knowledge.guard.attribution-scope :as attribution-scope]
            [clojure.java.io :as io]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private rule-block
  (str "# No AI attribution in commits or PRs\n\n"
       "Prose stating WHY. This paragraph is the definition.\n\n"
       "```guard-rule\n"
       "{:rule/id      :guard/no-ai-attribution\n"
       " :rule/phases  #{:pre-tool}\n"
       " :rule/match   {:match/tool [\"Bash\"]\n"
       "                :match/input-pattern \"Co-?Authored-?By\"}\n"
       " :rule/verdict :deny\n"
       " :rule/reason  \"no AI attribution in commits or PRs\"}\n"
       "```\n\n"
       "More prose after the block.\n"))

(defn- envelope
  "The CANONICAL flat MCP response envelope carrying `entries` as JSON text —
   {:type \"text\" :text \"<json>\"}, the shape handle-query actually returns.

   The first version of this helper invented a nested {:content [{:text …}]}
   envelope, and the source was written to match the invention: every test
   passed while the real query path returned nothing. Probing the live handler
   is what caught it — a stub proves the WIRING, only the real port proves the
   shape (memory 20260729155450-34cd1a7b)."
  [entries]
  {:type "text" :text (json/write-str entries)})

(defn- source-over
  "A MemoryRuleSource whose memory surface returns `entries`."
  [entries]
  (ms/make-memory-source {:query-fn (fn [_] (envelope entries))}))

;;; ===========================================================================
;;; Extracting the block
;;; ===========================================================================

(deftest extract-rule-edn-finds-the-fenced-block
  (testing "the block is pulled out of surrounding prose"
    (let [edn-text (ms/extract-rule-edn rule-block)]
      (is (string? edn-text))
      (is (re-find #":rule/id" edn-text))
      (is (not (re-find #"More prose" edn-text)))))
  (testing "an entry with no block is not a rule"
    (is (nil? (ms/extract-rule-edn "# An axiom with prose only\n\nNo block here.")))
    (is (nil? (ms/extract-rule-edn "```clojure\n(+ 1 2)\n```")))) 
  (testing "total on non-strings"
    (doseq [x [nil 42 :kw {}]]
      (is (nil? (ms/extract-rule-edn x))))))

(deftrifecta extract-rule-edn-contract
  hive-knowledge.guard.memory-source/extract-rule-edn
  {:golden-path "test/golden/guard/memory-extract-rule-edn.edn"
   :apply?      true
   :cases       {:block    [rule-block]
                 :no-block ["just prose"]
                 :nil      [nil]
                 :empty    ["```guard-rule\n\n```"]
                 :two      ["```guard-rule\n{:a 1}\n```\nmiddle\n```guard-rule\n{:b 2}\n```"]}
   :gen         (gen/fmap vector gen/string)
   :pred        (fn [x] (or (nil? x) (string? x)))
   :num-tests   200
   :mutations   [["never-finds" (constantly nil)]
                 ["whole-content" (fn [c] (when (string? c) c))]]})

;;; ===========================================================================
;;; Parsing one entry
;;; ===========================================================================

(deftest parse-rules-inherits-the-entry-id-as-its-citation
  (let [rules (ms/parse-rules {:id "20260704183422-5333b2fb" :content rule-block})
        rule  (first rules)]
    (is (= 1 (count rules)))
    (is (= :guard/no-ai-attribution (:rule/id rule)))
    (is (= ["20260704183422-5333b2fb"] (:rule/citations rule)))
    (testing "and defaults are filled by the smart constructor"
      (is (true? (:rule/enabled? rule)))
      (is (nil? (:rule/harnesses rule))))))

(deftest parse-rules-keeps-explicit-citations
  (let [content (str/replace
                 rule-block
                 " :rule/verdict :deny"
                 " :rule/citations [\"20260101000000-aaaaaaaa\"]\n :rule/verdict :deny")
        rule    (first (ms/parse-rules {:id "20260704183422-5333b2fb" :content content}))]
    (is (= ["20260101000000-aaaaaaaa"] (:rule/citations rule)))))

(deftest the-scoped-no-ai-attribution-rule-parses-and-judges-only-messages
  ;; The replacement proposed for an earlier design decision's first block,
  ;; byte for byte as it would sit in the entry, read through the real parser.
  (host-preds/register-preds!)
  (let [block   (slurp (io/resource "hive_knowledge/guard/no_ai_attribution_rule.edn"))
        content (str "# AXIOM: no AI attribution\n\nProse.\n\n```guard-rule\n" block "```\n")
        [rule]  (ms/parse-rules {:id "20260704183422-5333b2fb" :content content})
        decide  (fn [tool input]
                  (:guard/verdict
                   (engine/decide [rule] {:guard/phase :pre-tool :guard/harness :mcp
                                          :tool/name tool :tool/input input})))
        verdict (fn [command] (decide "Bash" {:command command}))]
    (is (= :guard/no-ai-attribution (:rule/id rule)))
    (is (nil? (get-in rule [:rule/match :match/input-pattern])))
    (is (= :pred/ai-attribution-pattern (get-in rule [:rule/match :match/pred])))
    (is (= attribution-scope/axiom-pattern (get-in rule [:rule/match :match/message-pattern])))
    (is (= :deny (verdict "git commit -m 'feat: x' -m 'Built using Gemini'")))
    (is (= :deny (verdict "git commit -q -F - <<'EOF'\nfeat: x\n\nCo-Authored-By: Assistant\nEOF")))
    (is (= :deny (verdict "gh pr create --title t --body 'see claude.ai/code/session_01'")))
    (is (not= :deny (verdict "cat > brief.md <<'EOF'\nCo-Authored-By: Claude\nEOF")))
    (is (not= :deny (verdict "git commit -m 'feat(video): render a scene deck'")))
    (testing "a PR draft, written by a shell heredoc or a file tool"
      (is (= :deny (verdict "cat > /tmp/kc-pr.md <<'EOF'\nGenerated with Claude Code\nEOF")))
      (is (= :deny (decide "Write" {:file_path "/tmp/kc-pr.md" :content "Co-Authored-By: Claude"})))
      (is (= :deny (decide "Edit" {:file_path "/tmp/PR_BODY" :old_string "x"
                                   :new_string "see claude.ai/code/session_01"})))
      (is (not= :deny (decide "Write" {:file_path "/tmp/README.md" :content "Co-Authored-By: Claude"}))))))

(deftest parse-rules-drops-what-it-cannot-trust
  (testing "no block at all is not an error, just not a rule"
    (is (= [] (ms/parse-rules {:id "x" :content "prose only"}))))
  (testing "unreadable EDN is dropped, not admitted"
    (is (= [] (ms/parse-rules {:id "20260704183422-5333b2fb"
                               :content "```guard-rule\n{:rule/id :x\n```"}))))
  (testing "a non-conformant rule is dropped, not admitted"
    (is (= [] (ms/parse-rules {:id "20260704183422-5333b2fb"
                               :content "```guard-rule\n{:rule/id :x}\n```"}))))
  (testing "one bad rule in a vector drops the whole block, never half of it"
    (is (= [] (ms/parse-rules
               {:id "20260704183422-5333b2fb"
                :content (str "```guard-rule\n"
                              "[{:rule/id :a :rule/phases #{:stop} :rule/match {}"
                              "  :rule/verdict :warn :rule/reason \"ok\"}\n"
                              " {:rule/id :b}]\n```")})))))

(deftest one-entry-may-project-to-several-rules
  (let [content (str "# Staging hygiene\n\nProse.\n\n```guard-rule\n"
                     "[{:rule/id :guard/no-git-add-all :rule/phases #{:pre-tool}"
                     "  :rule/match {} :rule/verdict :deny :rule/reason \"no add -A\"}\n"
                     " {:rule/id :guard/no-git-commit-all :rule/phases #{:pre-tool}"
                     "  :rule/match {} :rule/verdict :deny :rule/reason \"no commit -a\"}]\n```")
        rules   (ms/parse-rules {:id "20260814122242-1a53068a" :content content})]
    (is (= 2 (count rules)))
    (is (= [:guard/no-git-add-all :guard/no-git-commit-all] (mapv :rule/id rules)))
    (testing "each inherits the same entry as its citation"
      (is (every? #(= ["20260814122242-1a53068a"] (:rule/citations %)) rules)))))

;;; ===========================================================================
;;; load-rules
;;; ===========================================================================

(deftest load-rules-reads-only-the-entries-that-carry-a-block
  (let [src (source-over [{:id "20260704183422-5333b2fb" :content rule-block}
                          {:id "20260101000000-bbbbbbbb" :content "just prose"}])
        rules (gp/load-rules src)]
    (is (= 1 (count rules)))
    (is (= :guard/no-ai-attribution (:rule/id (first rules))))
    (is (= :source/memory-axioms (gp/source-id src)))))

(deftest both-envelope-shapes-are-read
  (testing "the canonical FLAT envelope handle-query returns"
    (let [src (ms/make-memory-source
               {:query-fn (fn [_] {:type "text"
                                   :text (json/write-str
                                          [{:id "20260704183422-5333b2fb"
                                            :content rule-block}])})})]
      (is (= 1 (count (gp/load-rules src))))))
  (testing "and a nested {:content [{:text …}]} envelope, so a wrapping transport still works"
    (let [src (ms/make-memory-source
               {:query-fn (fn [_] {:content [{:type "text"
                                              :text (json/write-str
                                                     [{:id "20260704183422-5333b2fb"
                                                       :content rule-block}])}]})})]
      (is (= 1 (count (gp/load-rules src)))))))

(deftest an-unreadable-source-throws-rather-than-reporting-empty
  (testing "an error envelope is not an empty rule set"
    (let [src (ms/make-memory-source {:query-fn (fn [_] {:isError true})})
          ex  (try (gp/load-rules src) (catch Exception ex ex))]
      (is (instance? clojure.lang.ExceptionInfo ex))
      (is (= :guard/source-unavailable (:error (ex-data ex))))))
  (testing "nor is a transport failure"
    (let [src (ms/make-memory-source {:query-fn (fn [_] (throw (ex-info "down" {})))})
          ex  (try (gp/load-rules src) (catch Exception ex ex))]
      (is (instance? clojure.lang.ExceptionInfo ex))
      (is (= :guard/source-unavailable (:error (ex-data ex))))))
  (testing "nor is a truncated JSON read (friction 20261022205832-4e72c7b2)"
    (let [full (json/write-str [{:id "20260704183422-5333b2fb" :content rule-block}])
          src  (ms/make-memory-source
                {:query-fn (fn [_] {:type "text" :text (subs full 0 (quot (count full) 2))})})
          ex   (try (gp/load-rules src) (catch Exception ex ex))]
      (is (instance? clojure.lang.ExceptionInfo ex))
      (is (= :guard/source-unavailable (:error (ex-data ex))))
      (is (= :unparseable-response (:reason (ex-data (ex-cause ex)))))))
  (testing "nor is JSON that holds no entries"
    (let [src (ms/make-memory-source {:query-fn (fn [_] {:type "text" :text "42"})})
          ex  (try (gp/load-rules src) (catch Exception ex ex))]
      (is (= :guard/source-unavailable (:error (ex-data ex))))))
  (testing "an empty array is still a real, empty answer"
    (is (= [] (gp/load-rules (ms/make-memory-source {:query-fn (fn [_] {:type "text" :text "[]"})}))))))

(deftest the-query-asks-for-the-tag-full-verbosity-and-every-scope
  (let [seen (atom nil)
        src  (ms/make-memory-source {:query-fn (fn [args] (reset! seen args) (envelope []))})]
    (gp/load-rules src)
    (is (= [ms/rule-tag] (:tags @seen)))
    (is (= "full" (:verbosity @seen)))
    (is (= "all" (:scope @seen)))))

(deftest a-fetch-that-fills-its-ceiling-is-flagged-and-still-loads
  ;; an earlier bug report: a capped fetch must not drop rules silently.
  (testing "cap-reached? is true only when the answer fills the ceiling"
    (is (true?  (ms/cap-reached? 2 2)))
    (is (true?  (ms/cap-reached? 3 2)))
    (is (false? (ms/cap-reached? 1 2)))
    (is (false? (ms/cap-reached? 0 nil))))
  (testing "the configured limit reaches the query, and the default leaves headroom"
    (let [seen (atom nil)]
      (gp/load-rules (ms/make-memory-source {:query-fn (fn [a] (reset! seen a) (envelope []))}))
      (is (<= 1000 (:limit @seen)))
      (gp/load-rules (ms/make-memory-source {:limit 7 :query-fn (fn [a] (reset! seen a) (envelope []))}))
      (is (= 7 (:limit @seen)))))
  (testing "an answer that fills the ceiling is warned about, and its rules still load"
    (let [warned  (atom [])
          ;; timbre hands the message args over as a Delay; force it to read them.
          realize (fn [args] (mapv #(if (delay? %) (force %) %) args))
          src     (ms/make-memory-source
                   {:limit 2
                    :query-fn (fn [_] (envelope [{:id "20260704183422-5333b2fb" :content rule-block}
                                                 {:id "20260101000000-bbbbbbbb" :content "prose"}]))})
          rules   (with-redefs [taoensso.timbre/-log! (fn [& args] (swap! warned conj (realize args)) nil)]
                    (gp/load-rules src))]
      (is (= 1 (count rules)))
      (is (some #(and (some #{:warn} %) (str/includes? (pr-str %) "hit its ceiling")) @warned)))))

;;; ===========================================================================
;;; End to end — the axiom denies
;;; ===========================================================================

(deftest a-rule-authored-in-memory-denies-and-cites-its-own-entry
  (let [g (engine/make-guard [(source-over [{:id "20260704183422-5333b2fb"
                                             :content rule-block}])])
        d (gp/evaluate g {:guard/phase :pre-tool
                          :guard/harness :eca
                          :tool/name "Bash"
                          :tool/input {:command "git commit -m 'Co-Authored-By: Claude'"}})]
    (is (= :deny (:guard/verdict d)))
    (is (= :guard/no-ai-attribution (:guard/rule-id d)))
    (testing "the citation is the entry the rule was read from — editing that
              entry is what changes what fires"
      (is (= ["20260704183422-5333b2fb"] (:guard/citations d))))))

;;; ===========================================================================
;;; A guard-rule entry cannot expire
;;; ===========================================================================

(deftest guard-rule-entry?-recognises-the-tag-or-the-block
  (doseq [[label entry expected]
          [["tag only"             {:tags ["guard-rule" "axiom"] :content "prose"}     true]
           ["block only"           {:tags ["axiom"] :content rule-block}               true]
           ["both"                 {:tags ["guard-rule"] :content rule-block}          true]
           ["neither"              {:tags ["axiom"] :content "prose, no block"}        false]
           ["no tags, no content"  {}                                                  false]
           ["single-string tag"    {:tags "guard-rule"}                                true]
           ["JSON-array tag string" {:tags "[\"x\" \"guard-rule\"]"}                   true]
           ["other fenced block"   {:content "```clojure\n(+ 1 2)\n```"}               false]]]
    (testing label
      (is (= expected (ms/guard-rule-entry? entry))))))

(deftest pin-duration-forces-permanent-on-rule-entries
  (doseq [[label params expected]
          [["tag + short -> permanent, requested reported"
            {:tags ["guard-rule"] :content "x" :duration "short"}
            {:tags ["guard-rule"] :content "x" :duration "permanent"
             :guard/duration-pinned {:requested "short"}}]
           ["block + no duration -> permanent, nothing to report"
            {:content rule-block}
            {:content rule-block :duration "permanent"}]
           ["already permanent -> unchanged, nothing to report"
            {:tags ["guard-rule"] :duration "permanent"}
            {:tags ["guard-rule"] :duration "permanent"}]
           ["keyword duration is reported by name"
            {:tags ["guard-rule"] :duration :ephemeral}
            {:tags ["guard-rule"] :duration "permanent"
             :guard/duration-pinned {:requested "ephemeral"}}]
           ["blank duration is not a request"
            {:tags ["guard-rule"] :duration "  "}
            {:tags ["guard-rule"] :duration "permanent"}]
           ["not a rule -> untouched"
            {:tags ["axiom"] :content "prose" :duration "short"}
            {:tags ["axiom"] :content "prose" :duration "short"}]]]
    (testing label
      (is (= expected (ms/pin-duration params))))))

(deftest pin-duration-can-decide-on-a-separate-entry-view
  (testing "an edit setting duration short on an existing rule is pinned"
    (is (= {:id "e1" :duration "permanent" :guard/duration-pinned {:requested "short"}}
           (ms/pin-duration {:id "e1" :duration "short"}
                            {:tags ["guard-rule"] :content "prose"}))))
  (testing "the same edit on a non-rule entry is untouched"
    (is (= {:id "e1" :duration "short"}
           (ms/pin-duration {:id "e1" :duration "short"} {:tags ["note"]})))))

(def ^:private gen-non-rule-tag
  (gen/such-that #(not= ms/rule-tag %) gen/string-alphanumeric 100))

(def ^:private gen-non-rule-content
  (gen/such-that #(not (str/includes? % "```guard-rule")) gen/string 100))

(defspec non-rule-entries-are-never-touched 200
  (prop/for-all [tags     (gen/vector gen-non-rule-tag)
                 content  gen-non-rule-content
                 duration (gen/elements [nil "ephemeral" "short" "medium" "long" "permanent"])]
    (let [params (cond-> {:tags tags :content content}
                   duration (assoc :duration duration))]
      (= params (ms/pin-duration params)))))

(deftest expiring-rule-entry?-flags-a-rule-that-will-disarm
  (is (true?  (ms/expiring-rule-entry? {:tags ["guard-rule"] :expires "2026-10-10T00:00:00Z"})))
  (is (false? (ms/expiring-rule-entry? {:tags ["guard-rule"] :expires nil})))
  (is (false? (ms/expiring-rule-entry? {:tags ["guard-rule"] :expires ""})))
  (is (false? (ms/expiring-rule-entry? {:tags ["note"] :expires "2026-10-10T00:00:00Z"}))))

(deftest an-expiring-rule-still-loads
  (testing "the expiry is reported loudly, never used to drop the rule"
    (is (= 1 (count (gp/load-rules
                     (source-over [{:id "20261003000000-0e0e0e0e"
                                    :tags ["guard-rule"]
                                    :expires "2026-10-10T00:00:00Z"
                                    :content rule-block}])))))))
