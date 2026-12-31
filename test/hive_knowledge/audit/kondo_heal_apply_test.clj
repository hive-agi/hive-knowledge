(ns hive-knowledge.audit.kondo-heal-apply-test
  "kondo-heal-apply over a stub IKondoRunner: no clj-kondo binary is needed,
   so the suite runs the same on a host or CI runner without one."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-knowledge.audit.kondo-heal-apply :as a]
            [hive-system.shell.binary :as binary]))

(deftest regressions-are-new-findings
  (let [before [{:filename "a" :row 1 :type :unresolved-symbol}]
        after  [{:filename "a" :row 1 :type :unresolved-symbol}
                {:filename "b" :row 5 :type :syntax}]]
    (is (= [{:filename "b" :row 5 :type :syntax}] (a/regressions before after)))))

(deftest verify-flags-dangerous-regressions
  (testing "a syntax regression -> regressed?"
    (let [v (a/verify-apply [{:filename "a" :row 1 :type :unresolved-symbol}]
                            [{:filename "a" :row 1 :type :unresolved-symbol}
                             {:filename "b" :row 5 :type :syntax}])]
      (is (:regressed? v))
      (is (= #{:syntax} (:introduced-types v)))))
  (testing "fixed FPs, nothing new -> not regressed"
    (is (false? (:regressed?
                 (a/verify-apply [{:filename "a" :row 1 :type :unresolved-symbol}
                                  {:filename "a" :row 2 :type :unresolved-symbol}]
                                 [{:filename "a" :row 1 :type :unresolved-symbol}])))))
  (testing "a new non-dangerous finding is not a regression to roll back"
    (is (false? (:regressed?
                 (a/verify-apply [] [{:filename "c" :row 9 :type :unresolved-symbol}]))))))

(deftest merge-lint-as-is-additive-and-idempotent
  (testing "new entries are added"
    (is (= '{:lint-as {a l, b k}}
           (a/merge-lint-as '{:lint-as {a l}} '{b k}))))
  (testing "an existing mapping is never clobbered — manual config wins"
    (is (= '{:lint-as {a l}}
           (a/merge-lint-as '{:lint-as {a l}} '{a other}))))
  (testing "merging an already-present fragment is a fixpoint"
    (let [cfg '{:lint-as {a l}}]
      (is (= cfg (a/merge-lint-as cfg '{a l}))))))

;; =============================================================================
;; The clj-kondo run, through its port
;; =============================================================================

(defmacro let-ish
  "A binding macro the live oracle classifies as clojure.core/let: its first
   argument is a binding vector."
  [[sym val] & body]
  `(let [~sym ~val] ~@body))

(def ^:private config-text "{:lint-as {}}\n")

(defn- temp-root
  "A project root with an empty clj-kondo config and one source file whose
   line 2 calls `let-ish`, so a finding there resolves to a known macro."
  []
  (let [root (str (java.nio.file.Files/createTempDirectory
                   "kondo-heal-apply" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (.mkdirs (java.io.File. (str root "/.clj-kondo")))
    (.mkdirs (java.io.File. (str root "/src")))
    (spit (a/config-path root) config-text)
    (spit (str root "/src/x.clj")
          "(ns hive-knowledge.audit.kondo-heal-apply-test)\n(let-ish [a 1] a)\n")
    root))

(defn- stub-runner
  "An IKondoRunner answering `findings` as clj-kondo's EDN output, recording
   every call into `calls`."
  [findings calls]
  (reify a/IKondoRunner
    (-run [_ root args]
      (swap! calls conj {:root root :args (vec args)})
      {:exit 2 :out (pr-str {:findings findings}) :err ""})))

(def ^:private macro-fp
  "An unresolved symbol inside the `let-ish` call of src/x.clj."
  {:filename "src/x.clj" :row 2 :col 16 :type :unresolved-symbol :level :error
   :message "Unresolved symbol: a"})

(deftest strict-findings-runs-kondo-through-the-port
  (let [calls (atom [])
        root  "/r"]
    (binding [a/*kondo-runner*
              (stub-runner [macro-fp
                            {:filename "/abs/y.clj" :row 1 :col 1 :type :invalid-arity
                             :level :error}
                            {:filename "z.clj" :row 1 :col 1 :type :unused-binding
                             :level :warning}]
                           calls)]
      (let [found (a/strict-findings root ["src" "test"])]
        (testing "the runner gets the lint args and the root"
          (is (= [{:root root :args ["--lint" "src" "test"
                                     "--config" "{:output {:format :edn}}"]}]
                 @calls)))
        (testing "errors only, with absolute filenames"
          (is (= ["/r/src/x.clj" "/abs/y.clj"] (mapv :filename found))))))))

(deftest dry-run-classifies-without-writing
  (let [root  (temp-root)
        path  (a/config-path root)
        calls (atom [])]
    (binding [a/*kondo-runner* (stub-runner [macro-fp] calls)]
      (let [result (a/apply-heal! root ["src"] :dry-run? true)]
        (testing "dry-run never mutates config.edn"
          (is (= config-text (slurp path))))
        (testing "the macro false positive is classified and previewed, not written"
          (is (= :preview (:status result)))
          (is (= '{hive-knowledge.audit.kondo-heal-apply-test/let-ish clojure.core/let}
                 (:would-add result))))
        (testing "clj-kondo ran once, through the port"
          (is (= 1 (count @calls))))))))

(deftest dry-run-with-only-genuine-errors-is-a-noop
  (let [root (temp-root)]
    (binding [a/*kondo-runner*
              (stub-runner [{:filename "src/x.clj" :row 2 :col 1 :type :invalid-arity
                             :level :error}]
                           (atom []))]
      (is (= :noop (:status (a/apply-heal! root ["src"] :dry-run? true))))
      (is (= config-text (slurp (a/config-path root)))))))

(deftest default-runner-refuses-when-clj-kondo-is-absent
  (binding [binary/*probe* (reify binary/IProgramProbe
                             (-probe [_ program]
                               (r/err :shell/not-found {:program program})))]
    (let [e (try (a/kondo-run "/r" ["--version"]) nil
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (= :kondo/not-installed (:type (ex-data e))))
      (is (= :binary/not-installed (get-in (ex-data e) [:locate :error]))))))

(deftest heal-check-decides-when-to-heal
  (testing "dirty, not already healing, with paths -> emit :kondo/heal (dry-run)"
    (is (= {:kondo/heal {:root "/r" :paths ["src"] :dry-run? true}}
           (a/heal-check {:root "/r" :paths ["src"] :dirty? true :healing? false}))))
  (testing "clean tree -> no effect"
    (is (= {} (a/heal-check {:root "/r" :paths ["src"] :dirty? false :healing? false}))))
  (testing "already healing -> no effect (no re-entrancy)"
    (is (= {} (a/heal-check {:root "/r" :paths ["src"] :dirty? true :healing? true}))))
  (testing "no paths -> no effect"
    (is (= {} (a/heal-check {:root "/r" :paths [] :dirty? true :healing? false})))))