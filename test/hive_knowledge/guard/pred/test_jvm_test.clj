(ns hive-knowledge.guard.pred.test-jvm-test
  "`:pred/uncapped-test-jvm`: which launches are uncapped, the injected memory
   reading, and registration into the guard's predicate registry. Every test
   runs with hive-guard's script segment expander installed, as in production."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.test.check.generators :as gen]
            [hive-guard.core.match :as match]
            [hive-guard.script :as script]
            [hive-knowledge.guard.pred.test-jvm :as tj]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]))

(defn- event [command]
  {:guard/phase :pre-tool :guard/harness :claude-code
   :tool/name "Bash" :tool/input {:command command}})

;; Case tables: {:cases {command expected}}. Every row is asserted by
;; `every-case-row-holds` below, and read by dev/test_jvm_bb_check.clj.

(def uncapped-command-cases
  {:cases {"clojure -M:test"                                   true
           "clojure -M:test-unit"                              true
           "clj -M:test -n foo.bar-test"                       true
           "clojure -X:test"                                   true
           "clojure -M:dev:test"                               true
           "/usr/local/bin/clojure -M:test"                    true
           "cd /tmp/wt && clojure -M:test-unit"                true
           "timeout 1200 clojure -M:test"                      true
           "timeout 20m clojure -J-Xmx2g -M:test"              false
           "sh -c 'clojure -M:test'"                           true
           "clojure -M:test -J-Xmx2g"                          true
           "clojure -J-Xmx1500m -M:test"                       false
           "JAVA_TOOL_OPTIONS=-Xmx2g clojure -M:test"          false
           "JAVA_OPTS=-Dfoo=1 clojure -M:test"                 true
           "clojure -M:dev"                                    false
           "clojure -M:latest-test"                            false
           "hive-clj -M:test"                                  false
           "echo clojure -M:test"                              false
           ""                                                  false
           nil                                                 false
           ;; env: a non-numeric wrapper argument, and env-carried heap
           "env FOO=1 clojure -M:test"                         true
           "env FOO=1 clojure -J-Xmx2g -M:test"                false
           "env JAVA_TOOL_OPTIONS=-Xmx2g clojure -M:test"      false
           "env JDK_JAVA_OPTIONS=-Xmx2g clojure -M:test"       false
           "env _JAVA_OPTIONS=-Xmx2g clojure -M:test"          false
           "env -i PATH=/bin clojure -M:test"                  true
           "FOO=1 env JAVA_TOOL_OPTIONS=-Dx=1 clojure -M:test" true
           ;; wrappers whose arguments are not numbers
           "timeout -s KILL 60 clojure -M:test"                true
           "timeout -s KILL 60 clojure -J-Xmx2g -M:test"       false
           "timeout 1h30m clojure -M:test"                     true
           "taskset -c 0-3 clojure -M:test"                    true
           "taskset -c 0-3 clojure -J-Xmx1g -M:test"           false
           "nice -n 10 ionice -c 3 clj -M:test-unit"           true
           ;; flock: the repo's own heavy-run pattern
           "timeout 1800 flock -w 1700 ~/.cache/lanczos-heavy.lock clojure -M:test"
           true
           "timeout 1800 flock -w 1700 ~/.cache/lanczos-heavy.lock clojure -J-Xmx1500m -M:test"
           false
           ;; exec / command / sudo / xargs / nohup chains
           "exec clojure -M:test"                              true
           "command clojure -M:test"                           true
           "sudo -u ci clojure -M:test"                        true
           "sudo -u ci clojure -J-Xmx2g -M:test"               false
           "echo foo | xargs clojure -M:test"                  true
           "echo foo | xargs clojure -J-Xmx2g -M:test"         false
           "nohup clojure -M:test > log 2>&1 &"                true
           "nohup clojure -J-Xmx2g -M:test > log 2>&1 &"       false
           ;; a shell -c payload that is not the segment head
           "timeout 600 bash -c 'clojure -M:test'"             true
           "timeout 600 bash -c 'clojure -J-Xmx2g -M:test'"    false
           "nohup sh -lc 'cd /tmp && clojure -M:test-unit'"    true
           "nohup sh -lc 'cd /tmp && clojure -J-Xmx1g -M:test'" false
           "bash -ec \"timeout 60 bash -c 'clj -M:test'\""     true
           "timeout 60 bash -c 'echo clojure -M:test'"         false
           ;; mentions are not launches
           "grep clojure deps.edn"                             false
           "grep -r 'clojure -M:test' docs"                    false
           "rg clojure -M:test"                                false
           "printf '%s' clojure -M:test"                       false
           "cat clojure -M:test"                               false
           "FOO=1 echo clojure -M:test"                        false
           "git commit -m 'run clojure -M:test'"               false
           ;; heredoc bodies are text, unless fed to a shell
           "cat > notes.md <<'EOF'\nRun clojure -M:test\nEOF"  false
           "git commit -F - <<'EOF'\nrun clojure -M:test\nEOF" false
           "tee notes.md <<EOF\nclojure -M:test\nEOF"          false
           "tee notes.md <<\"EOF\"\nclojure -M:test\nEOF"      false
           "tee notes.md <<-EOF\n\tclojure -M:test\n\tEOF"     false
           "tee a <<A <<B\nclojure -M:test\nA\nclj -M:test\nB" false
           "tee notes.md <<'EOF'\nclojure -M:test\nEOF\nclojure -M:test" true
           "tee notes.md <<<'clojure -M:test'"                 false
           "bash <<'EOF'\nclojure -M:test\nEOF"                true
           "bash <<'EOF'\nclojure -J-Xmx2g -M:test\nEOF"       false
           "sh -s <<EOF\ncd /tmp\nclojure -M:test-unit\nEOF"   true
           "cat <<EOF | bash\nclojure -M:test\nEOF"            true
           "cat <<EOF | bash\necho clojure -M:test\nEOF"       false
           "timeout 60 bash <<'EOF'\nclojure -M:test\nEOF"     true
           "JAVA_TOOL_OPTIONS=-Xmx2g bash <<'EOF'\nclojure -M:test\nEOF" false
           "bash <<'EOF'\nexport JAVA_TOOL_OPTIONS=-Xmx2g\nclojure -M:test\nEOF" false
           "echo $((1<<2)) && clojure -M:test"                 true
           ;; backslash-newline continues one command
           "clojure -Sdeps x \\\n  -M:test"                    true
           "clojure -Sdeps x \\\n  -J-Xmx2g -M:test"           false
           "JAVA_TOOL_OPTIONS=-Xmx2g \\\n clojure -M:test"     false
           "timeout 600 \\\n  bash -c 'clojure -M:test'"       true
           ;; env before a shell -c reaches its payload
           "env JAVA_TOOL_OPTIONS=-Xmx2g bash -c 'clojure -M:test'" false
           "JAVA_TOOL_OPTIONS=-Xmx2g bash -c 'clojure -M:test'" false
           "JAVA_OPTS=-Dx=1 bash -c 'clojure -M:test'"         true
           "JAVA_TOOL_OPTIONS=-Xmx2g sh -c \"bash -c 'clj -M:test'\"" false
           ;; export carries forward; a plain assignment is not exported
           "export JAVA_TOOL_OPTIONS=-Xmx2g; clojure -M:test"  false
           "export JAVA_TOOL_OPTIONS=-Xmx2g && clojure -M:test" false
           "export JAVA_TOOL_OPTIONS=-Xmx2g\nclojure -M:test"  false
           "export JAVA_TOOL_OPTIONS=-Xmx2g; bash -c 'clojure -M:test'" false
           "declare -x JDK_JAVA_OPTIONS=-Xmx2g; clojure -M:test" false
           "JAVA_TOOL_OPTIONS=-Xmx2g; export JAVA_TOOL_OPTIONS; clojure -M:test" false
           "JAVA_TOOL_OPTIONS=-Xmx2g; clojure -M:test"         true
           "JAVA_TOOL_OPTIONS=-Xmx2g && clojure -M:test"       true
           "export JAVA_OPTS=-Dx=1; clojure -M:test"           true
           "export JAVA_TOOL_OPTIONS=-Xmx2g; unset JAVA_TOOL_OPTIONS; clojure -M:test" true
           "clojure -M:test; export JAVA_TOOL_OPTIONS=-Xmx2g"  true
           ;; hive-guard 0.0.14 expands NAME=value shells and nests deeper:
           ;; the env still reaches every nested payload
           "JAVA_TOOL_OPTIONS=-Xmx1g sh -c 'clojure -M:test'"  false
           "export JAVA_TOOL_OPTIONS=-Xmx1g; sh -c \"bash -c 'clojure -M:test'\"" false
           "export JAVA_TOOL_OPTIONS=-Xmx1g; sh -c \"bash -c 'clojure -M:test'\"; clojure -M:test" false
           "FOO=1 bash -c 'clojure -M:test'"                   true
           "JAVA_TOOL_OPTIONS=-Xmx1g FOO=1 bash -c 'sh -c \"clj -M:test\"'" false
           "JAVA_OPTS=-Dx=1 sh -c \"bash -c 'clojure -M:test'\"" true}})

(def heredoc-consumer-cases
  {:cases {;; a shell reading stdin, whatever its arguments or redirects
           "bash -euo pipefail <<'EOF'\nclojure -M:test-unit\nEOF"   true
           "bash --login <<EOF\nclojure -M:test\nEOF"                true
           "bash -s -- x <<EOF\nclojure -M:test\nEOF"                true
           "sudo bash -s arg <<EOF\nclojure -M:test\nEOF"            true
           "bash 2>&1 <<'EOF'\nclojure -M:test\nEOF"                 true
           "bash <<EOF 2>&1 | tee log\nclojure -M:test\nEOF"         true
           "cat <<EOF | bash 2>&1\nclojure -M:test\nEOF"             true
           "cat <<EOF | bash -s -- x\nclojure -M:test\nEOF"          true
           "bash -euo pipefail <<'EOF'\nclojure -J-Xmx1g -M:test\nEOF" false
           "bash <<EOF\nclojure -M:test"                             true
           ;; a quoted or arithmetic << is not an operator
           "git commit -m 'explain <<EOF'\nclojure -M:test\ncat > x <<EOF\nfoo\nEOF" true
           "echo '<<EOF'\nbash <<EOF\nclojure -M:test-unit\nEOF"     true
           "echo \"a << b\"\nclojure -M:test\nb"                     true
           "x=$((1 << 4)); echo $x\nclojure -M:test\n4"              true
           "echo '<<EOF' ; clojure -M:test"                          true
           ;; a body that is not on the text-sink allowlist is a command
           "bash -c \"$(cat <<'EOF'\nclojure -M:test\nEOF\n)\""      true
           "cat > /tmp/t.sh <<'EOF'\ncd repo && clojure -M:test-unit\nEOF\nchmod +x /tmp/t.sh && /tmp/t.sh" true
           "cat > run.sh <<'EOF'\nclojure -M:test\nEOF\nbash run.sh" true
           "cat <<EOF >run.sh && bash run.sh\nclojure -M:test\nEOF"  true
           "cat > ~/bin/x <<EOF\nclojure -M:test\nEOF\nsource ~/bin/x" true
           "cat > Makefile <<'EOF'\ntest:\n\tclojure -M:test\nEOF\nmake test" true
           "cat <<EOF | xargs -I{} sh -c '{}'\nclojure -M:test\nEOF" true
           "sudo tee notes.md <<EOF\nclojure -M:test\nEOF"           true
           "wc -l <<EOF\nclojure -M:test\nEOF"                       true
           "ssh host <<EOF\nclojure -M:test\nEOF"                    true
           "git commit <<EOF\nclojure -M:test\nEOF"                  true
           ;; a command body is checked on its own: an odd quote in it hides nothing
           "python3 <<EOF\n# it's\nEOF\nclojure -M:test"            true
           "node <<EOF\nconsole.log('x)\nEOF\nclojure -M:test"       true
           "psql <<SQL\nselect 'a;\nSQL\nclojure -M:test"           true
           "sudo tee /etc/motd <<EOF\nit's here\nEOF\nclojure -M:test" true
           "python3 <<EOF\n# it's\nEOF\nclojure -J-Xmx1g -M:test"   false
           "ssh h <<EOF\necho it's\nEOF\nls"                         false
           ;; a process substitution in the sink's pipeline runs the body
           "tee >(bash) <<EOF\nclojure -M:test\nEOF"                 true
           "cat <<EOF > >(bash)\nclojure -M:test\nEOF"               true
           "cat <<EOF >(bash)\nclojure -M:test\nEOF"                 true
           "cat <<EOF 2> >(bash)\nclojure -M:test\nEOF"              true
           "cat <<EOF | tee >(sh)\nclojure -M:test\nEOF"             true
           "tee /dev/fd/3 3> >(bash) <<EOF\nclojure -M:test\nEOF"    true
           "cat > notes.md <<'EOF'\nclojure -M:test\nEOF\ndiff <(sort a) b" false
           ;; a later command of the pipeline writes a file that runs later
           "cat <<EOF | tee out.sh\nclojure -M:test\nEOF\nbash out.sh" true
           "cat <<EOF | tee -a x.sh && bash x.sh\nclojure -M:test\nEOF" true
           "cat <<EOF | tee x.sh >/dev/null && bash x.sh\nclojure -M:test\nEOF" true
           "cat <<EOF | cat > x\nclojure -M:test\nEOF\nbash x"         true
           "cat <<EOF | cat > run.sh; bash run.sh\nclojure -M:test\nEOF" true
           "cat <<EOF | head -n 99 > run.sh\nclojure -M:test\nEOF\n./run.sh" true
           "cat <<EOF | head -n 99 > run\nclojure -M:test\nEOF\n./run" true
           "cat <<EOF | tee run\nclojure -M:test\nEOF\nsource ./run"   true
           "cat <<EOF | tee notes.md\nclojure -M:test\nEOF"            false
           "cat <<EOF | head -3 > out.txt\nclojure -M:test\nEOF"       false
           ;; the text-sink allowlist
           "cat > notes.md <<'EOF'\nRun clojure -M:test\nEOF"        false
           "cat >> notes.md <<'EOF'\nclojure -M:test\nEOF"           false
           "cat <<'EOF'\nclojure -M:test\nEOF"                       false
           "cat <<'EOF' | head -3\nclojure -M:test\nEOF"             false
           "cat <<EOF\nclojure -M:test"                              false
           "git commit -F - <<'EOF'\nrun clojure -M:test\nEOF"       false
           "git commit --file=- <<'EOF'\nrun clojure -M:test\nEOF"   false
           "git tag -a v1 -F - <<'EOF'\nclojure -M:test\nEOF"        false
           "git notes add -F - <<'EOF'\nclojure -M:test\nEOF"        false
           "gh pr create --title t --body-file - <<'EOF'\nclojure -M:test\nEOF" false
           "gh issue comment 3 -F - <<'EOF'\nclojure -M:test\nEOF"   false}
   })

(def git-sink-and-run-later-cases
  {:cases {;; git global options before the subcommand, every stdin spelling
           "git -C /tmp/wt commit -F - <<'EOF'\nrun clojure -M:test\nEOF"        false
           "git -c user.name=x commit -F - <<'EOF'\nclojure -M:test\nEOF"        false
           "git --git-dir=.git --work-tree=. commit -F - <<'EOF'\nclojure -M:test\nEOF" false
           "git -P --no-pager tag -a v1 -F - <<'EOF'\nclojure -M:test\nEOF"     false
           "git commit -F- <<'EOF'\nclojure -M:test\nEOF"                       false
           "git commit --file - <<'EOF'\nclojure -M:test\nEOF"                  false
           "git -C /tmp/wt commit --file=- <<'EOF'\nclojure -M:test\nEOF"       false
           "cat <<'EOF' | git commit -F -\nclojure -M:test\nEOF"                false
           "cat <<'EOF' | git -C x commit -F -\nclojure -M:test\nEOF"           false
           ;; ... and the other side: not reading stdin, or not a message sink
           "git -C /tmp/wt commit <<EOF\nclojure -M:test\nEOF"                  true
           "git -C /tmp/wt commit -F msg <<EOF\nclojure -M:test\nEOF"           true
           "git -c x=y push -F - <<EOF\nclojure -M:test\nEOF"                   true
           "git -C commit status <<EOF\nclojure -M:test\nEOF"                   true
           "cat <<'EOF' | git push\nclojure -M:test\nEOF"                       true
           "cat <<'EOF' | git commit -F msg\nclojure -M:test\nEOF"              true
           ;; a later mention of a written file is a run only when it executes it
           "cat > doc.md <<'EOF'\nclojure -M:test\nEOF\ngit add doc.md && git commit -m doc" false
           "cat > msg.txt <<'EOF'\nrun clojure -M:test\nEOF\ngit commit -F msg.txt" false
           "cat > notes <<'EOF'\nclojure -M:test\nEOF\ncat notes; less notes; wc -l notes" false
           "tee notes <<'EOF'\nclojure -M:test\nEOF\ngrep clojure notes"                 false
           "cat > run <<'EOF'\nclojure -M:test\nEOF\nchmod +x run && ./run"            true
           "cat > run <<'EOF'\nclojure -M:test\nEOF\nsudo ./run"                       true
           "cat > run <<'EOF'\nclojure -M:test\nEOF\nsh < run"                         true
           "cat > run <<'EOF'\nclojure -M:test\nEOF\nbash -e run"                      true
           "cat > run <<'EOF'\nclojure -M:test\nEOF\n. run"                            true
           "cat > run <<'EOF'\nclojure -M:test\nEOF\nsource run"                       true
           "cat > run <<'EOF'\nclojure -M:test\nEOF\ntimeout 60 bash run"              true}
   })

(def inline-shell-option-and-subshell-cases
  {:cases {;; shell options that take a value (-o/-O, a cluster ending in o)
           ;; before the -c
           "timeout 600 bash -euo pipefail -c 'clojure -M:test'" true
           "bash -o pipefail -c 'clj -M:test-unit'"            true
           "bash -O extglob -o pipefail -ec 'clojure -M:test'" true
           "sh +o errexit -c 'clojure -M:test'"                true
           "sh -o errexit -O extglob -c 'clojure -M:test'"     true
           "bash -euo pipefail -c 'clojure -J-Xmx1g -M:test'"  false
           "bash -o pipefail -c 'echo clojure -M:test'"        false
           "JAVA_TOOL_OPTIONS=-Xmx1g bash -o pipefail -c 'clojure -M:test'" false
           ;; a ( or { attached to the launcher token: subshells and groups
           "cd /x && (clojure -M:test-unit 2>&1 | tail -5)"   true
           "(clojure -M:test 2>&1) | tail"                     true
           "(clojure -J-Xmx1g -M:test 2>&1) | tail"            false
           "{clojure -M:test; }"                               true
           "{ clojure -M:test; }"                              true
           "(bash -o pipefail -c 'clojure -M:test')"           true
           "(cd /x && clojure -J-Xmx1g -M:test-unit)"          false
           "(echo clojure -M:test)"                            false
           "( echo clojure -M:test )"                          false
           ;; a heredoc owned by `(cat` is not text: the group may feed a shell
           "(cat <<'EOF'\nclojure -M:test\nEOF\n) | bash"      true
           "(cat <<'EOF' | bash\nclojure -M:test\nEOF\n)"      true
           "(cat <<'EOF' | sh -s -- x\nclojure -M:test\nEOF\n)" true
           "{cat <<'EOF'\nclojure -M:test\nEOF\n} | bash"      true
           "(cat <<'EOF'\nclojure -J-Xmx1g -M:test\nEOF\n) | bash" false
           "cat <<'EOF'\nclojure -M:test\nEOF"                 false}})

(deftest every-case-row-holds
  (doseq [[table-name table] [["uncapped-command-cases" uncapped-command-cases]
                              ["heredoc-consumer-cases" heredoc-consumer-cases]
                              ["git-sink-and-run-later-cases" git-sink-and-run-later-cases]
                              ["inline-shell-option-and-subshell-cases" inline-shell-option-and-subshell-cases]]
          [command expected] (:cases table)]
    (testing (str table-name ": " (pr-str command))
      (is (= expected (tj/uncapped-command? command))))))

(def ^:private gen-shell-text
  "Shell-ish text: words, quotes, separators, newlines, backslashes."
  (gen/fmap #(apply str %)
            (gen/vector (gen/elements ["clojure" "-M:test" " " "  " "\t" "'" "\"" ";" "|"
                                       "&" "\n" "\\" "a=b" "x" "$(" ")" "<<EOF"])
                        0 40)))

(defspec own-tokenizer-equals-the-engine-tokenizer 300
  (prop/for-all [s gen-shell-text]
    (= (match/tokenize s) (tj/tokenize s))))

(def ^:private budget-64kb-ms 300)

(defn- elapsed-ms [f]
  (let [t0 (System/nanoTime) v (f)]
    [v (/ (- (System/nanoTime) t0) 1e6)]))

(deftest a-64kb-word-answers-fast
  (let [word   (apply str (repeat 65000 "x"))
        json   (str "{" (apply str (repeat 3000 "\"key\":\"value-0123456\",")) "\"k\":1}")
        body   (subs (apply str (repeat 4 json)) 0 65000)
        inputs [["64 KB single word, below the size bound" (str "echo " word) false]
                ["64 KB single word, past the size bound" (str "echo " word word) false]
                ["64 KB word, then a launch" (str "echo " word "; clojure -M:test") true]
                ["64 KB minified JSON heredoc" (str "cat > data.json <<'EOF'\n" body "\nEOF") false]
                ["64 KB minified JSON heredoc fed to bash" (str "bash <<'EOF'\n" body "\nEOF") false]
                ["64 KB base64 echo" (str "echo " (apply str (repeat 16250 "QUJD")) " | base64 -d") false]]]
    (tj/uncapped-command? "clojure -M:test")            ; warm up
    (doseq [[label command want] inputs]
      (let [[got ms] (elapsed-ms #(tj/uncapped-command? command))]
        (testing label
          (is (= want got))
          (is (< ms budget-64kb-ms) (str label " took " ms " ms")))))))

(def pathological-inputs
  "`[label command want]`: inputs that were exponential or quadratic before the
   depth and size bounds. Each must answer in `pathological-budget-ms`."
  [["800 nested heredocs fed to bash"
    (str (apply str (repeat 800 "bash <<E\n")) "clojure -M:test\n")
    true]
   ["800 nested heredocs, capped"
    (str (apply str (repeat 800 "bash <<E\n")) "clojure -J-Xmx1g -M:test\n")
    false]
   ["2000 << on one line"
    (str "cat " (apply str (repeat 2000 "<<E ")) "\nE\nclojure -J-Xmx1g -M:test")
    false]
   ["2000 << on one line, then a launch"
    (str "cat " (apply str (repeat 2000 "<<E ")) "\nE\nclojure -M:test")
    true]])

(def nested-body-inputs
  "Bodies nested below the operator bound but past `max-shell-depth`: the
   innermost launch is still found, by the raw fallback."
  [["40 nested ssh heredocs"
    (str (apply str (repeat 40 "ssh h <<E\n")) "clojure -M:test\n")
    true]
   ["40 nested ssh heredocs, capped"
    (str (apply str (repeat 40 "ssh h <<E\n")) "clojure -J-Xmx1g -M:test\n")
    false]])

(def pathological-budget-ms 500)

(deftest pathological-inputs-answer-fast
  (doseq [[label command want] (concat pathological-inputs nested-body-inputs)]
    (let [t0  (System/nanoTime)
          got (tj/uncapped-command? command)
          ms  (/ (- (System/nanoTime) t0) 1e6)]
      (testing label
        (is (= want got))
        (is (< ms pathological-budget-ms) (str label " took " ms " ms"))))))

(def assignment-run-inputs
  "`[label command want]`: long runs of assignment-only segments, which once
   rebuilt the exported env per segment (quadratic), and a long run of shell
   tokens, whose option scan once walked the rest of the line per shell.
   Each must answer in `assignment-budget-ms`."
  [["7000 newline-separated NAME=value lines, then a launch"
    (str (apply str (map #(str "v" % "=1\n") (range 7000))) "clojure -M:test")
    true]
   ["6500 ;-joined NAME=value segments, then a launch"
    (str (apply str (map #(str "v" % "=1;") (range 6500))) "clojure -M:test")
    true]
   ["64 KB of `bash -o ` repeated"
    (apply str (repeat 8192 "bash -o "))
    false]])

(def assignment-budget-ms 200)

(deftest assignment-runs-answer-fast
  (tj/uncapped-command? "v=1; clojure -M:test")            ; warm up
  (doseq [[label command want] assignment-run-inputs]
    (let [t0  (System/nanoTime)
          got (tj/uncapped-command? command)
          ms  (/ (- (System/nanoTime) t0) 1e6)]
      (testing label
        (is (= want got))
        (is (< ms assignment-budget-ms) (str label " took " ms " ms"))))))

(defn- with-script-expander
  "Fixture: install hive-guard's script segment expander, as production does,
   and unregister it afterwards."
  [f]
  (let [{:keys [installed? key] :as r} (script/install!)]
    (try
      (is installed? (str "script expander not installed: " (pr-str r)))
      (f)
      (finally
        (when key (match/unregister-segment-expander! key))))))

(use-fixtures :once with-script-expander)

(deftest the-script-expander-is-not-consulted
  (let [dir    (doto (java.io.File/createTempFile "tj-script" "") (.delete) (.mkdirs))
        script (doto (java.io.File. dir "t.sh") (spit "clojure -M:test\n"))
        t-sh   (.getPath script)
        rows   {"JAVA_TOOL_OPTIONS=-Xmx1g bash -c 'clojure -M:test 2>&1'"           false
                "JAVA_TOOL_OPTIONS=-Xmx1g bash -c 'clojure -M:test' | tail"         false
                "JAVA_TOOL_OPTIONS=-Xmx1g bash -c 'clojure -M:test 2>&1' | tail"    false
                "JAVA_TOOL_OPTIONS=-Xmx1g bash -c 'clojure -M:test' > log 2>&1"     false
                "JAVA_TOOL_OPTIONS=-Xmx1g bash -c 'clojure -M:test' &> log"         false
                (str "export JAVA_TOOL_OPTIONS=-Xmx1g; bash " t-sh)                 false
                ;; Known miss (ns docstring): a launch inside a script file.
                (str "bash " t-sh)                                                  false
                ;; The walk's own findings still hold with the expander present.
                "bash -c 'clojure -M:test 2>&1'"                                    true}]
    (try
      (is (contains? (match/registered-segment-expanders) script/expander-key))
      (doseq [[command expected] rows]
        (testing (pr-str command)
          (is (= expected (tj/uncapped-command? command)))))
      (finally (.delete script) (.delete dir)))))

(def ^:private gen-consumer
  "`[owner-line text?]`: a heredoc owner and whether its body is text."
  (gen/elements [["cat <<'EOF'" true] ["cat > notes.md <<EOF" true]
                 ["tee out.txt <<-EOF" true] ["git commit -F - <<'EOF'" true]
                 ["gh pr create --body-file - <<EOF" true] ["cat <<EOF | head" true]
                 ["bash <<'EOF'" false] ["bash -euo pipefail <<EOF" false]
                 ["sudo bash -s -- x <<EOF" false] ["cat <<EOF | bash 2>&1" false]
                 ["bash <<EOF 2>&1 | tee log" false] ["python3 - <<EOF" false]
                 ["cat > run.sh <<EOF && bash run.sh" false] ["ssh h <<EOF" false]]))

(defspec heredoc-body-is-text-only-for-an-allowlisted-sink 200
  (prop/for-all [[owner text?] gen-consumer
                 capped?       gen/boolean
                 prefix        (gen/elements ["" "echo '<<EOF'\n" "cd /tmp && "])
                 suffix        (gen/elements ["" "\nls" "\necho done"])]
    (let [launch (if capped? "clojure -J-Xmx1g -M:test" "clojure -M:test")
          cmd    (str prefix owner "\n" launch "\nEOF" suffix)]
      (= (and (not text?) (not capped?))
         (tj/uncapped-command? cmd)))))

(deftest friction-repros-are-total-and-judged
  (testing "a `/` token (bwrap --dev-bind / /) no longer NPEs; a wrapped capped launch passes (friction 20261021231058-6e2da48e)"
    (is (false? (tj/uncapped-command? "bwrap --dev-bind / / --unshare-net clojure -J-Xmx1500m -M:test-unit")))
    (is (false? (tj/uncapped-command? "timeout 600 bwrap --dev-bind / / clojure -J-Xmx 1500m -M:test-unit")))
    (is (false? (tj/uncapped-command? "env FOO=1 clojure -Xmx1500m -M:test")))
    (is (false? (tj/uncapped-command? "sh -c 'bwrap --dev-bind / / clojure -J-Xmx1g -M:test'")))
    (is (true? (tj/uncapped-command? "bwrap --dev-bind / / --unshare-net clojure -M:test-unit")))
    (is (true? (tj/uncapped-command? "timeout 600 bwrap --ro-bind / / sh -c 'clojure -M:test'"))))
  (testing "a heredoc that only writes text naming -M:test is no launch, and does not NPE (friction 20261023190103-5fb52d14)"
    (is (false? (tj/uncapped-command?
                 (str "mkdir -p /tmp/x && cat > /tmp/x/README.md <<'EOF'\n"
                      "Run the suite with `clojure -M:test` or -M:test-unit.\n"
                      "Paths are under / and ./\n"
                      "EOF\n"
                      "cat > /tmp/x/notes.txt <<EOF\n/\nclojure -M:test\nEOF")))))
  (testing "the predicate fn itself answers on those events instead of throwing"
    (is (false? (tj/pred-uncapped-test-jvm
                 (event "bwrap --dev-bind / / --unshare-net clojure -J-Xmx1500m -M:test-unit")
                 {:match/pred :pred/uncapped-test-jvm :match/mem-available-below-mb 8192})))))

(deftest test-alias-token-reads-the-alias-list
  (is (tj/test-alias-token? "-M:test"))
  (is (tj/test-alias-token? "-A:dev:test-unit"))
  (is (not (tj/test-alias-token? "-M:dev")))
  (is (not (tj/test-alias-token? "-Mtest")))
  (is (not (tj/test-alias-token? nil))))

(deftest parse-mem-available-reads-meminfo
  (is (= 14267 (tj/parse-mem-available-mb
                "MemTotal:       64000000 kB\nMemFree:  100 kB\nMemAvailable:   14609964 kB\n")))
  (is (nil? (tj/parse-mem-available-mb "MemTotal: 1 kB\n")))
  (is (nil? (tj/parse-mem-available-mb "MemAvailable: lots\n")))
  (is (nil? (tj/parse-mem-available-mb nil))))

(deftest judge-consults-memory-only-when-the-spec-names-a-threshold
  (let [boom (fn [] (throw (ex-info "memory must not be read" {})))
        deny {:match/mem-available-below-mb 8192}]
    (testing "warn spec: uncapped launch matches, memory never read"
      (is (tj/judge "clojure -M:test" {} boom))
      (is (not (tj/judge "clojure -J-Xmx1g -M:test" {} boom))))
    (testing "deny spec: below the threshold matches, above does not"
      (is (tj/judge "clojure -M:test" deny (constantly 3000)))
      (is (not (tj/judge "clojure -M:test" deny (constantly 9000)))))
    (testing "an unknown reading matches nothing"
      (is (not (tj/judge "clojure -M:test" deny (constantly nil)))))
    (testing "a capped launch never matches, whatever the memory"
      (is (not (tj/judge "clojure -J-Xmx1g -M:test" deny (constantly 10)))))))

(deftest registering-is-a-registration-not-an-edit
  (is (= [:pred/uncapped-test-jvm] (tj/register-preds!)))
  (is (contains? (set (match/registered-preds)) :pred/uncapped-test-jvm))
  (let [rule {:rule/match {:match/tool ["Bash" "mcp__hive__bash"]
                           :match/pred :pred/uncapped-test-jvm}}]
    (is (match/matches? rule (event "clojure -M:test-unit")))
    (is (not (match/matches? rule (event "clojure -J-Xmx2g -M:test-unit"))))))
