;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.script-exec-test
  "`:pred/argv-match-scripts`: a rule judges the script files a command runs.
   Fixtures are files in a temp dir; nothing here runs a command."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-guard.core.engine :as engine]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.host-preds]
            [hive-knowledge.guard.script-exec :as se]))

(def ^:private secret-argv
  ["kubectl" "get" "secrets?" "(yaml|json|jsonpath=.*|go-template=.*|--output=(yaml|json).*)"])

(defn- rule [pred]
  {:rule/id      :guard/no-secret-manager-dump
   :rule/phases  #{:pre-tool}
   :rule/match   {:match/tool ["Bash" "mcp__hive__bash"]
                  :match/pred pred
                  :match/argv secret-argv}
   :rule/verdict :deny
   :rule/reason  "no Secret payload"})

(def ^:dynamic *dir* nil)

(defn- write! [name text]
  (let [f (io/file *dir* name)]
    (io/make-parents f)
    (spit f text)
    (.getPath f)))

(use-fixtures :each
  (fn [t]
    (let [d (.toFile (java.nio.file.Files/createTempDirectory
                      "script-exec" (make-array java.nio.file.attribute.FileAttribute 0)))]
      (binding [*dir* (.getPath d)]
        (write! "kc-fiscal.sh" "#!/usr/bin/env bash\nset -e\nkubectl get secret kc -n fiscal -o jsonpath='{.data.password}' | base64 -d\n")
        (write! "sub/kc.sh" "#!/bin/sh\nkubectl get secret kc -o yaml\n")
        (write! "noshebang.sh" "kubectl get secret kc -o json\n")
        (write! "plain.sh" "#!/usr/bin/env bash\nkubectl get pods -o name\n")
        (try (t)
             (finally (doseq [f (reverse (file-seq d))] (.delete ^java.io.File f))))))))

(defn- ev [cmd] {:tool/name "Bash" :tool/input {:command cmd :working_directory *dir*}})

(defn- verdict [pred cmd]
  (:guard/verdict (engine/decide [(rule pred)]
                                 (assoc (ev cmd) :guard/phase :pre-tool :guard/harness :mcp))))

(deftest a-script-that-reads-secret-data-is-refused
  (doseq [c ["./kc-fiscal.sh"
             "bash kc-fiscal.sh"
             "sh -e ./kc-fiscal.sh arg"
             "FOO=1 ./kc-fiscal.sh"
             "source kc-fiscal.sh"
             "cd sub && ./kc.sh"
             "bash noshebang.sh"
             "./noshebang.sh"]]
    (is (= :deny (verdict :pred/argv-match-scripts c)) c))
  (testing "an absolute path, without a working directory"
    (is ((se/make-argv-scripts-pred se/default-ports)
         {:tool/name "Bash" :tool/input {:command (str *dir* "/kc-fiscal.sh")}}
         {:match/argv secret-argv}))))

(deftest the-command-text-alone-missed-it
  (testing "the friction: :pred/argv-match judges only the text, so the script passed"
    (is (not= :deny (verdict :pred/argv-match "./kc-fiscal.sh")))))

(deftest inline-reads-are-still-refused
  (is (= :deny (verdict :pred/argv-match-scripts
                        "kubectl get secret kc -o jsonpath='{.data.password}' | base64 -d"))))

(deftest harmless-scripts-and-non-scripts-pass
  (doseq [c ["./plain.sh" "bash plain.sh" "./missing.sh" "bash -c 'echo hi'"
             "bash $SCRIPT" "kubectl get secret -o name" "cat kc-fiscal.sh" "ls sub"]]
    (is (not= :deny (verdict :pred/argv-match-scripts c)) c)))

(deftest oversized-and-binary-files-are-not-read
  (write! "big.sh" (str "#!/bin/sh\n" (apply str (repeat (inc se/max-script-bytes) "#"))
                        "\nkubectl get secret kc -o yaml\n"))
  (write! "bin/tool" "\u0000ELF kubectl get secret kc -o yaml\n")
  (is (nil? (se/read-script-if-present (str *dir* "/big.sh"))))
  (is (nil? (se/read-script-if-present (str *dir* "/bin/tool"))))
  (is (not= :deny (verdict :pred/argv-match-scripts "./bin/tool"))))

(deftest the-predicate-is-total
  (let [p (se/make-argv-scripts-pred se/default-ports)
        boom {:read-script (fn [_] (throw (ex-info "boom" {})))}]
    (is (false? (p {} {:match/argv secret-argv})))
    (is (false? (p {:tool/input "not a map"} {:match/argv secret-argv})))
    (is (false? (p (ev "./kc-fiscal.sh") {})))
    (is (false? ((se/make-argv-scripts-pred boom) (ev "./kc-fiscal.sh") {:match/argv secret-argv})))
    (is (= [] (se/executed-scripts {:tool/input {:command 42}})))
    (is (contains? (gm/registered-preds) :pred/argv-match-scripts))))
