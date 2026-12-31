;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.scope-enricher-test
  "The scope enricher over an injected Fx: a fake manifest tree, a fake
   worktree map and stub ports. No filesystem, no redefinition, no global
   state: the MCP-seam memory is exercised through the pure `observe` and
   `coordinator-session-answer`."
  (:require [clojure.test :refer [deftest is testing are]]
            [hive-knowledge.guard.addon :as addon]
            [hive-knowledge.guard.scope-enricher :as se]
            [hive-knowledge.guard.projection.mcp :as mcp]))

(def ^:private manifests
  {"/r"      {:project-id "hive"}
   "/r/a"    {:project-id "bookstore" :parent "hive"}
   "/r/a/b"  {:project-id "bookstore-libs"}
   "/x"      {:project-id "orphan" :parent "declared-parent"}
   "/tmp/wt" {:project-id "bookstore-libs"}})

(def ^:private dirs #{"/r" "/r/a" "/r/a/b" "/r/a/b/src" "/x" "/tmp/wt" "/tmp/wt/src"})

(defn- fx
  ([] (fx {}))
  ([{:keys [port ling home] :or {port (constantly nil) ling (constantly nil) home "/home/u"}}]
   {:manifest-at          manifests
    :checkout-of          (fn [d] (if (= "/tmp/wt/src" d) "/r/a/b" d))
    :dir?                 dirs
    :home                 home
    :ling-id?             ling
    :coordinator-session? port}))

(deftest target-dirs-are-every-path-the-input-names
  (are [event ds] (= ds (some-> (se/target-dirs event (fx)) set))
    {:tool/input {:file_path "/r/a/b/src/core.clj"}}                #{"/r/a/b/src"}
    {:tool/input {"file_path" "/r/a/b/src/core.clj"}}               #{"/r/a/b/src"}
    {:cwd "/r/a" :tool/input {:file_path "b/src/core.clj"}}         #{"/r/a/b/src"}
    {:tool/input {:path "/r/a/b"}}                                  #{"/r/a/b"}
    {:cwd "/r" :tool/input {:command "ls" :working_directory "/x"}} #{"/x"}
    {:tool/input {:files ["/r/a/b/src/x.clj" "/x/y.clj"]}}          #{"/r/a/b/src" "/x"}
    {:tool/input {:op {:directory "/r/a"}}}                         #{"/r/a"}
    {:cwd "/r/a"}                                                   #{"/r/a"}
    {}                                                              nil))

(deftest a-shell-command-touches-its-operands-not-only-its-directory
  (testing "a model-chosen working_directory does not hide the path a command names"
    (is (= #{"/x" "/r/a/b/src"}
           (set (se/target-dirs {:tool/input {:command "rm -rf /r/a/b/src"
                                              :working_directory "/x"}}
                                (fx)))))
    (is (contains? (se/project-ids (se/target-dirs {:tool/input {:command "rm -rf /r/a/b/src"
                                                                 :working_directory "/x"}}
                                                   (fx))
                                   (fx))
                   "bookstore-libs")))
  (testing "a cd is followed"
    (is (contains? (set (se/target-dirs {:cwd "/x" :tool/input {:command "cd /r/a && make"}} (fx)))
                   "/r/a")))
  (testing "a command that names no path touches its directory"
    (is (= ["/r/a"] (se/target-dirs {:cwd "/r/a" :tool/input {:command "git status"}} (fx))))))

(deftest a-path-that-does-not-resolve-is-not-guessed
  (testing "with no home, a ~ path stays unresolved and the cwd is not assumed"
    (is (nil? (se/target-dirs {:cwd "/r/a" :tool/input {:file_path "~/notes.md"}}
                              (fx {:home nil}))))
    (is (nil? (se/target-dirs {:cwd "/r/a" :tool/input {:command "cat ~/x"}}
                              (fx {:home nil})))))
  (testing "a relative path with no directory to resolve it against"
    (is (nil? (se/target-dirs {:tool/input {:file_path "src/core.clj"}} (fx)))))
  (testing "a shell command whose paths the tokenizer cannot read"
    (are [cmd] (nil? (se/target-dirs {:cwd "/r/a" :tool/input {:command cmd :working_directory "/x"}} (fx)))
      "rm -rf $HOME/PP/hive/hive-mcp/src"
      "tee --output=/r/a/b/log < in"
      "python -c 'open(\"/r/a/b/x\")'"
      "cat \"/r/a/b/x\""
      "ls `pwd`"))
  (testing "a named directory is taken as a directory even when it does not exist"
    (is (= ["/nonexistent/zzz"] (se/target-dirs {:tool/input {:working_directory "/nonexistent/zzz"}} (fx)))))
  (testing "with a home, ~ expands"
    (is (= ["/home/u"] (se/target-dirs {:tool/input {:file_path "~/notes.md"}} (fx))))))

(deftest project-ids-are-the-projects-and-their-ancestors
  (testing "nested manifests and declared parents"
    (is (= #{"hive" "bookstore" "bookstore-libs"} (se/project-ids ["/r/a/b/src"] (fx))))
    (is (= #{"orphan" "declared-parent"} (se/project-ids ["/x"] (fx)))))
  (testing "every touched directory contributes"
    (is (= #{"hive" "bookstore" "bookstore-libs" "orphan" "declared-parent"}
           (se/project-ids ["/r/a/b/src" "/x"] (fx)))))
  (testing "a linked worktree outside the repo also sees the repo's ancestors"
    (is (= #{"hive" "bookstore" "bookstore-libs"} (se/project-ids ["/tmp/wt/src"] (fx)))))
  (testing "no manifest, or no directory, resolves nothing"
    (is (nil? (se/project-ids ["/elsewhere"] (fx))))
    (is (nil? (se/project-ids nil (fx))))))

(deftest only-a-stamped-id-is-trusted
  (are [event id] (= id (se/trusted-agent-id event))
    {:agent/id "coordinator:746a0eed" :agent/id-source :transport} "coordinator:746a0eed"
    {:agent/id "ling-7" :agent/id-source :verified}                "ling-7"
    {:agent/id "kb-triage-a2"}                                     "kb-triage-a2"
    {:agent/id "coordinator" :agent/id-source :args}               nil
    {:agent/id "  " :agent/id-source :transport}                   nil
    {}                                                             nil))

(deftest coordinator-token-is-the-exact-transport-shape
  (are [id tok] (= tok (se/coordinator-token id))
    "coordinator:746a0eed" "746a0eed"
    "coordinator:1811035"  "1811035"
    "Coordinator:746a0eed" nil
    "coordinator:"         nil
    "coordinator"          nil
    "hivemind:746a0eed"    nil
    "coordinator:not a token" nil
    nil                    nil))

(deftest agent-kind-reads-stamped-identity-only
  (let [yes     (fx {:port (constantly true)})
        no      (fx {:port (constantly false)})
        unknown (fx)
        ling?   (fx {:ling #(= "coordinator:746a0eed" %)})
        known   (fx {:ling (constantly false)})]
    (are [event f kind] (= kind (se/agent-kind event f))
      {:ling/depth 1}                                                    unknown :ling
      {:ling/credential? true :agent/id "coordinator:746a0eed"}          unknown :ling
      {:agent/id "kb-triage-a2"}                                         unknown :ling
      {:agent/id "coordinator-helper"}                                   unknown :ling
      {:agent/id "review-hk-212" :agent/id-source :transport}            unknown :ling
      {:agent/id "coordinator:746a0eed" :agent/id-source :transport}     unknown nil
      {:agent/id "coordinator:746a0eed" :agent/id-source :transport}     known   :coordinator
      {:agent/id "coordinator:746a0eed" :agent/id-source :verified}      known   :coordinator
      {:agent/id "coordinator:746a0eed" :agent/id-source :transport}     ling?   :ling
      {:agent/id "hivemind:inst-1" :agent/id-source :transport}          known   nil
      {:agent/id "Coordinator-x:inst-1" :agent/id-source :transport}     known   nil
      {:agent/id "coordinator" :agent/id-source :transport}              known   nil
      {:agent/id "coordinator" :agent/id-source :args}                   known   nil
      {:agent/id "coordinator:746a0eed" :agent/id-source :args}          known   nil
      {:agent/id "target-ling" :agent/id-source :args :session/id "s1"}  yes     :coordinator
      {:session/id "s1"}                                                 yes     :coordinator
      {:session/id "s1"}                                                 no      :human-session
      {:session/id "s1"}                                                 unknown nil
      {:agent/id "  " :session/id "s1"}                                  no      :human-session
      {}                                                                 yes     nil)))

(deftest a-coordinator-shaped-transport-id-is-not-trusted-without-a-registry
  (testing "a hive-agent ling that writes _caller_id into its own tool input"
    (let [ev (mcp/->event {:tool "bash" :agent-id "ling-x"
                           :input {:command "ls" :_caller_id "coordinator:12345678"}})]
      (is (= :transport (:agent/id-source ev)))
      (is (nil? (se/agent-kind ev (fx))))
      (is (= se/empty-seen (se/observe se/empty-seen ev (constantly nil))))))
  (testing "a ling spawned under the name coordinator, stamped coordinator:<ppid>"
    (let [ev (mcp/->event {:tool "bash" :caller-id "coordinator:4242" :input {:command "ls"}})]
      (is (nil? (se/agent-kind ev (fx))))
      (is (= :ling (se/agent-kind ev (fx {:ling #(= "coordinator:4242" %)}))))))
  (testing "a registry that denies the id is a ling makes it a coordinator"
    (let [ev (mcp/->event {:tool "bash" :caller-id "coordinator:4242" :input {:command "ls"}})]
      (is (= :coordinator (se/agent-kind ev (fx {:ling (constantly false)})))))))

(deftest enrich-with-adds-only-what-it-resolved-and-keeps-what-is-there
  (let [ev {:guard/phase :pre-tool :guard/harness :claude-code :tool/name "Write"
            :tool/input {:file_path "/r/a/b/src/core.clj"} :agent/id "ling-7"}]
    (is (= (assoc ev :project/ids #{"hive" "bookstore" "bookstore-libs"} :agent/kind :ling)
           (se/enrich-with ev (fx))))
    (is (= #{"kept"} (:project/ids (se/enrich-with (assoc ev :project/ids #{"kept"}) (fx)))))
    (is (= :coordinator (:agent/kind (se/enrich-with (assoc ev :agent/kind :coordinator) (fx))))))
  (testing "nothing resolved, nothing added"
    (let [ev {:guard/phase :stop :guard/harness :claude-code :session/id "s1"}]
      (is (= ev (se/enrich-with ev (fx)))))))

(deftest coordinator-session-key-reads-only-the-transport-id
  (are [event k] (= k (se/coordinator-session-key event))
    {:agent/id "coordinator:343508da" :agent/id-source :transport} "343508da"
    {:agent/id "coordinator:343508da" :agent/id-source :verified}  "343508da"
    {:agent/id "coordinator:343508da" :agent/id-source :args}      nil
    {:agent/id "coordinator:343508da"}                             nil
    {:agent/id "Coordinator:343508da" :agent/id-source :transport} nil
    {:agent/id "ling-7" :agent/id-source :transport}               nil
    {}                                                             nil))

(def ^:private mcp-call
  {:guard/phase :pre-tool :guard/harness :mcp :tool/name "bash"
   :agent/id "coordinator:343508da" :agent/id-source :transport})

(deftest observe-remembers-only-a-trusted-coordinator
  (let [not-ling (constantly false)]
    (is (= {"343508da" 0} (:keys (se/observe se/empty-seen mcp-call not-ling))))
    (testing "with no registry answer nothing is remembered"
      (is (= se/empty-seen (se/observe se/empty-seen mcp-call (constantly nil)))))
    (testing "a claim the model wrote is not remembered"
      (is (= se/empty-seen (se/observe se/empty-seen (assoc mcp-call :agent/id-source :args) not-ling))))
    (testing "an id the ling registry claims is not remembered"
      (is (= se/empty-seen (se/observe se/empty-seen mcp-call (constantly true)))))
    (testing "past the cap the least recently seen half is forgotten"
      (let [seen (reduce (fn [s k] (se/observe s (assoc mcp-call :agent/id (str "coordinator:" k)) not-ling 4))
                         se/empty-seen
                         ["1111111" "2222222" "3333333" "4444444" "5555555"])]
        (is (= #{"4444444" "5555555"} (set (keys (:keys seen)))))))))

(deftest a-session-seen-as-coordinator-at-the-mcp-seam-is-one-at-the-hook
  (let [sid      "343508da-c714-4d3f-a32a-7e44081e2ed6"
        hook     {:guard/phase :stop :guard/harness :claude-code :session/id sid}
        not-ling (constantly false)
        at       (fn [port seen] (se/agent-kind hook (fx {:port (se/coordinator-session-answer port seen)})))]
    (testing "unseen: unknown, so a kind-scoped rule stays inert"
      (is (nil? (at (constantly nil) se/empty-seen))))
    (testing "once the MCP seam names it coordinator:<first 8>, the hook resolves"
      (is (= :coordinator (at (constantly nil) (se/observe se/empty-seen mcp-call not-ling)))))
    (testing "a port that answers wins over what was seen"
      (is (= :human-session (at (constantly false) (se/observe se/empty-seen mcp-call not-ling)))))))

(deftest a-throwing-port-is-unknown-not-a-failure
  (let [down (fn [_] (throw (ex-info "down" {})))
        f    (se/fx-over {:coordinator-port down :ling-port down :seen se/empty-seen})]
    (is (nil? ((:coordinator-session? f) "s1")))
    (is (nil? ((:ling-id? f) "ling-7")))
    (is (nil? (se/agent-kind {:session/id "s1"} f)))))

(deftest the-addon-registers-the-enricher
  (is (= #'se/enrich (get @@#'addon/enrichers* :hive-knowledge.guard.addon/scope))))
