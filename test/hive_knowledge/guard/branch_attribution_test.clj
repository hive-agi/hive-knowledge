;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.branch-attribution-test
  "Pure branch attribution. The friction this pins (2026-10-05): the Stop
   guard blamed a session for branches other sessions and lings created in
   the same repo, and called a fresh zero-commit ling branch merged."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-knowledge.guard.branch-attribution :as attr]
            [hive-test.trifecta :refer [deftrifecta]]))

;;; --- attributed -------------------------------------------------------------

(def ^:private attributed-cases
  {:named          [{:names #{"git" "switch" "mine"} :any? false} ["mine" "theirs"] {}]
   :none-named     [{:names #{"mine"} :any? false} ["theirs" "ling/x"] {}]
   :by-worktree    [{:names #{"w1"} :any? false} ["tool-name" "other"]
                    {"tool-name" "/r/.claude/worktrees/w1" "other" "/r/wt/other"}]
   :worktree-slash [{:names #{"w2"} :any? false} ["b"] {"b" "/r/wt/w2/"}]
   :any            [{:names #{} :any? true :within "/r/wt/a"} ["z" "a"] {"a" "/r/wt/a" "z" "/r/wt/z"}]
   :empty-new      [{:names #{"mine"} :any? false} [] {}]
   :nil-pending    [nil ["a"] {}]})

(def ^:private gen-name (gen/elements ["mine" "theirs" "ling/x" "w1" "fix/a" "b"]))

(def ^:private gen-attributed-args
  (gen/let [names (gen/set gen-name)
            any?  gen/boolean
            new   (gen/set gen-name)
            wts   (gen/map gen-name (gen/fmap #(str "/r/wt/" %) gen-name) {:max-elements 3})]
    [{:names names :any? any?} (vec new) wts]))

(defn- attributed-law
  "The output is a sorted vector."
  [out]
  (and (vector? out) (= out (sort out))))

(deftrifecta attributed-contract
  hive-knowledge.guard.branch-attribution/attributed
  {:golden-path "test/golden/guard/branch-attributed.edn"
   :apply?      true
   :cases       attributed-cases
   :gen         gen-attributed-args
   :pred        attributed-law
   :num-tests   300
   :mutations   [["every-new-branch" (fn [_ new-branches _] (vec (sort new-branches)))]
                 ["ignores-worktrees" (fn [{:keys [names any?]} new-branches _]
                                        (vec (sort (filter #(or any? (contains? (set names) %))
                                                           new-branches))))]
                 ["ignores-any" (fn [{:keys [names]} new-branches _]
                                  (vec (sort (filter #(contains? (set names) %) new-branches))))]]})

(deftest attributed-only-ever-narrows-the-new-set
  (doseq [[pending new wts] (gen/sample gen-attributed-args 200)]
    (let [out (attr/attributed pending new wts)]
      (is (set/subset? (set out) (set new)))
      (when-not (:any? pending)
        (is (every? (fn [b] (or (contains? (:names pending) b)
                                (some #(str/ends-with? (str (get wts b)) (str "/" %))
                                      (:names pending))))
                    out))))))

(deftest an-unnamed-creation-claims-only-the-worktree-it-moved-into
  ;; Tool-friction 08c1795e: an unnamed creation (EnterWorktree with no name)
  ;; claimed every new branch in the repo, a co-tenant's locked worktree
  ;; included, and the Stop guard asked this session to delete it.
  (let [wts {"worktree-mine"   "/r/.claude/worktrees/mine"
             "worktree-theirs" "/r/.claude/worktrees/agora-pauta"
             "no-worktree"     nil}
        new ["no-worktree" "worktree-mine" "worktree-theirs"]
        any {:names #{} :any? true}]
    (testing "inside its own worktree, only that branch is claimed"
      (is (= ["worktree-mine"]
             (attr/attributed (assoc any :within "/r/.claude/worktrees/mine") new wts)))
      (is (= ["worktree-mine"]
             (attr/attributed (assoc any :within "/r/.claude/worktrees/mine/src/x") new wts))
          "a subdirectory of the worktree counts"))
    (testing "segment comparison: a sibling sharing the prefix is not inside"
      (is (= [] (attr/attributed (assoc any :within "/r/.claude/worktrees/mine2") new wts))))
    (testing "still in the main checkout: nothing is claimed yet"
      (is (= [] (attr/attributed (assoc any :within "/r") new wts))))
    (testing "named hints are unaffected by :within"
      (is (= ["worktree-theirs"]
             (attr/attributed {:names #{"agora-pauta"} :any? false :within "/elsewhere"} new wts))))
    (testing "without :within an unnamed creation claims nothing"
      (is (= [] (attr/attributed any new wts))))))

;;; --- branch-state -----------------------------------------------------------

(def ^:private state-cases
  {:unmerged             {:merged-into nil :worktree "/wt" :commits? true}
   :unmerged-no-wt       {:merged-into nil :worktree nil :commits? false}
   :fresh-with-worktree  {:merged-into "refs/heads/main" :worktree "/wt" :commits? false}
   :fresh-no-worktree    {:merged-into "refs/heads/main" :worktree nil :commits? false}
   :merged-with-worktree {:merged-into "refs/heads/main" :worktree "/wt" :commits? true}
   :merged-unknown-log   {:merged-into "refs/heads/main" :worktree "/wt" :commits? nil}})

(def ^:private gen-facts
  (gen/let [m (gen/elements [nil "refs/heads/main" "refs/remotes/origin/staging"])
            w (gen/elements [nil "/wt"])
            c (gen/elements [nil true false])]
    {:merged-into m :worktree w :commits? c}))

(deftrifecta branch-state-contract
  hive-knowledge.guard.branch-attribution/branch-state
  {:golden-path "test/golden/guard/branch-state.edn"
   :cases       state-cases
   :gen         gen-facts
   :pred        #{:unmerged :in-flight :merged-not-deleted}
   :num-tests   200
   :mutations   [["zero-commit-is-merged" (fn [{:keys [merged-into]}]
                                            (if merged-into :merged-not-deleted :unmerged))]
                 ["in-flight-without-worktree" (fn [{:keys [merged-into commits?]}]
                                                 (cond (not merged-into) :unmerged
                                                       (false? commits?) :in-flight
                                                       :else :merged-not-deleted))]
                 ["unknown-log-is-fresh" (fn [{:keys [merged-into worktree commits?]}]
                                           (cond (not merged-into) :unmerged
                                                 (and worktree (not commits?)) :in-flight
                                                 :else :merged-not-deleted))]]})

;;; --- summary ----------------------------------------------------------------

(deftest summary-names-each-state
  (is (nil? (attr/summary [])))
  (let [s (attr/summary [{:repo "r" :branch "a" :state :unmerged :ahead "2"}
                         {:repo "r" :branch "b" :state :in-flight :worktree "/wt"}
                         {:repo "r" :branch "c" :state :merged-not-deleted
                          :merged-into "refs/heads/main"}])]
    (is (str/includes? s "r :: a: NOT merged into main/master/staging (2 commit(s) ahead)"))
    (is (str/includes? s "r :: b: no commits yet (in flight)"))
    (is (str/includes? s "r :: c: merged into refs/heads/main"))
    (is (not (str/includes? s "—")))))
