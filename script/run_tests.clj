;; clojure -M:test script/run_tests.clj <ns> ...
;; The script path is the main argument, so every <ns> after it reaches
;; *command-line-args*. (With `-i script/run_tests.clj <ns> ...` clojure.main
;; takes the first <ns> as the main script and it is never selected.)
;; Runs the clojure.test vars of each named namespace, skipping ^:slow ones as
;; tests.edn does. Exits 1 when a named namespace cannot be loaded, when one
;; runs zero tests, or on any failure or error; exits 2 with no namespace named.
(require 'clojure.test)

(defn- load-ns [n]
  (try
    (require n)
    nil
    (catch Throwable t
      (str "could not load " n ": " (.getMessage t)))))

(defn- run-ns [n]
  (let [vars (->> (vals (ns-interns n))
                  (filter #(and (:test (meta %)) (not (:slow (meta %)))))
                  (sort-by #(str (:name (meta %)))))]
    (println "Testing" n)
    (binding [clojure.test/*report-counters*
              (ref clojure.test/*initial-report-counters*)]
      (clojure.test/test-vars vars)
      @clojure.test/*report-counters*)))

(let [nses (map symbol *command-line-args*)]
  (when (empty? nses)
    (println "usage: clojure -M:test script/run_tests.clj <ns> ...")
    (shutdown-agents)
    (System/exit 2))
  (let [load-errors (keep load-ns nses)
        _ (run! println load-errors)
        results (when (empty? load-errors)
                  (doall
                   (for [n nses
                         :let [r (run-ns n)
                               problems (+ (:fail r) (:error r))]]
                     (do (println n "ran" (:test r) "tests containing"
                                  (+ (:pass r) problems) "assertions,"
                                  (:fail r) "failures," (:error r) "errors.")
                         (when (zero? (:test r))
                           (println "ERROR:" n "ran zero tests"))
                         (assoc r :ns n)))))
        total (fn [k] (reduce + (map k results)))
        ok? (and (empty? load-errors)
                 (every? #(pos? (:test %)) results)
                 (zero? (+ (total :fail) (total :error))))]
    (println "Namespaces run:" (count results) "of" (count nses))
    (println "Ran" (total :test) "tests containing"
             (+ (total :pass) (total :fail) (total :error)) "assertions.")
    (println (total :fail) "failures," (total :error) "errors.")
    (println (if ok? "RESULT ok" "RESULT FAILED"))
    (shutdown-agents)
    (System/exit (if ok? 0 1))))
