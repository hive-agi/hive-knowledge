;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.eval-write-test
  "`:pred/eval-writes-path`: the write's TARGET is judged, not every path in the
   code (friction 20261120213554-3ac2a3ab)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.guard.pred.eval-write :as ew]))

(def ^:private src-re #"\.(clj[csx]?|cljel)$")

(defn- hits? [code] (ew/eval-writes-path? code ew/default-calls src-re))

(deftest a-write-to-a-source-is-seen
  (doseq [code ["(spit \"/r/src/a.clj\" \"x\")"
                "(spit (io/file dir \"a.clj\") body)"
                "(do (spit \"/r/src/a.cljc\" x) (spit \"/tmp/o.edn\" y))"
                "(def p \"/r/src/a.clj\") (spit p \"x\")"
                "(let [f \"/r/src/a.clj\"] (spit f body))"
                "(with-open [w (clojure.java.io/writer \"/r/src/a.clj\")] (.write w \"x\"))"
                "(spit\n \"/r/src/a.clj\"\n x)"]]
    (is (true? (hits? code)) code)))

(deftest a-source-named_elsewhere-in-the-code-is-not-a-write-to-it
  (testing "the friction: load-file of sources, results spit to an edn"
    (doseq [code ["(load-file \"/r/src/a.clj\") (spit \"/tmp/job/out.edn\" (pr-str @r))"
                  "(require 'a.b) (doseq [f [\"/r/src/a.clj\" \"/r/src/b.clj\"]] (load-file f)) (spit \"/tmp/o.edn\" x)"
                  "(spit \"/tmp/o.edn\" (slurp-count \"/r/src/a.clj\"))"
                  "(spit out-file x)"
                  "(println \"a.clj\")"]]
      (is (false? (hits? code)) code))))

(deftest the-predicate-reads-the-spec-and-never-throws
  (let [ev (fn [c] {:tool/name "mcp__hive__clojure_eval" :tool/input {:code c}})]
    (is (true? (ew/pred-eval-writes-path (ev "(spit \"/r/src/a.clj\" 1)") {:match/writes-path "\\.clj$"})))
    (is (false? (ew/pred-eval-writes-path (ev "(spit \"/tmp/a.edn\" 1)") {:match/writes-path "\\.clj$"})))
    (is (false? (ew/pred-eval-writes-path (ev "(spit \"/r/src/a.clj\" 1)") {})))
    (is (false? (ew/pred-eval-writes-path {} {:match/writes-path "("})))))
