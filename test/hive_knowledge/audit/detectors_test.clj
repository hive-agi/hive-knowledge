(ns hive-knowledge.audit.detectors-test
  "Unit tests for all 9 pure detector functions.
   Each detector: structured-data -> [Finding]
   Finding ADT: {:category kw :severity kw :location map :message str :metric map?}"
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.audit.detectors :as det]))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- finding-categories [findings]
  (mapv :category findings))

(defn- finding-severities [findings]
  (mapv :severity findings))

(defn- valid-finding?
  "Every Finding must have :category, :severity, :location (with :file :line :fn :ns), :message."
  [{:keys [category severity location message]}]
  (and (keyword? category)
       (#{:error :warning :info} severity)
       (map? location)
       (contains? location :file)
       (contains? location :line)
       (contains? location :fn)
       (contains? location :ns)
       (string? message)
       (pos? (count message))))

;; =============================================================================
;; make-finding
;; =============================================================================

(deftest make-finding-test
  (testing "required fields only"
    (let [f (det/make-finding {:category :complexity
                               :severity :warning
                               :location {:file "a.clj" :line 1 :fn "foo" :ns "my.ns"}
                               :message "too complex"})]
      (is (= :complexity (:category f)))
      (is (= :warning (:severity f)))
      (is (= "too complex" (:message f)))
      (is (nil? (:metric f)))))

  (testing "with optional metric"
    (let [f (det/make-finding {:category :smell
                               :severity :error
                               :location {:file "b.clj" :line 5 :fn "bar" :ns "x.y"}
                               :message "big"
                               :metric {:name "loc" :value 500 :threshold 300}})]
      (is (= {:name "loc" :value 500 :threshold 300} (:metric f))))))

;; =============================================================================
;; detect-complexity
;; =============================================================================

(deftest detect-complexity-empty-input-test
  (testing "empty input produces no findings"
    (is (= [] (det/detect-complexity [])))))

(deftest detect-complexity-below-threshold-test
  (testing "values at or below thresholds produce no findings"
    (is (= [] (det/detect-complexity
               [{:name "foo" :ns "my.ns" :file "a.clj" :line 1
                 :nesting-depth 5 :let-bindings 10 :cond-branches 8}])))))

(deftest detect-complexity-nesting-test
  (testing "nesting above threshold triggers warning"
    (let [findings (det/detect-complexity
                    [{:name "deep-fn" :ns "my.ns" :file "a.clj" :line 10
                      :nesting-depth 7 :let-bindings 2 :cond-branches 1}])]
      (is (= 1 (count findings)))
      (is (valid-finding? (first findings)))
      (is (= :complexity (:category (first findings))))
      (is (= :warning (:severity (first findings))))
      (is (= 7 (get-in (first findings) [:metric :value])))
      (is (= 5 (get-in (first findings) [:metric :threshold])))))

  (testing "nesting > 2x threshold triggers error"
    (let [findings (det/detect-complexity
                    [{:name "very-deep" :ns "my.ns" :file "a.clj" :line 1
                      :nesting-depth 11 :let-bindings 1 :cond-branches 1}])]
      (is (= :error (:severity (first findings)))))))

(deftest detect-complexity-let-bindings-test
  (testing "let-bindings above threshold"
    (let [findings (det/detect-complexity
                    [{:name "big-let" :ns "my.ns" :file "a.clj" :line 5
                      :nesting-depth 1 :let-bindings 15 :cond-branches 1}])]
      (is (= 1 (count findings)))
      (is (= :warning (:severity (first findings))))
      (is (= "let-bindings" (get-in (first findings) [:metric :name]))))))

(deftest detect-complexity-cond-branches-test
  (testing "cond-branches above threshold"
    (let [findings (det/detect-complexity
                    [{:name "big-cond" :ns "my.ns" :file "a.clj" :line 20
                      :nesting-depth 1 :let-bindings 1 :cond-branches 12}])]
      (is (= 1 (count findings)))
      (is (= :warning (:severity (first findings))))
      (is (= "cond-branches" (get-in (first findings) [:metric :name]))))))

(deftest detect-complexity-multiple-violations-test
  (testing "one form can trigger multiple findings"
    (let [findings (det/detect-complexity
                    [{:name "monster" :ns "my.ns" :file "a.clj" :line 1
                      :nesting-depth 8 :let-bindings 15 :cond-branches 12}])]
      (is (= 3 (count findings)))
      (is (every? valid-finding? findings))
      (is (every? #(= :complexity (:category %)) findings))
      (is (= #{"nesting-depth" "let-bindings" "cond-branches"}
             (set (map #(get-in % [:metric :name]) findings)))))))

(deftest detect-complexity-custom-thresholds-test
  (testing "custom thresholds override defaults"
    ;; nesting 3 with max 2 should trigger
    (let [findings (det/detect-complexity
                    [{:name "fn1" :ns "ns1" :file "a.clj" :line 1
                      :nesting-depth 3 :let-bindings 1 :cond-branches 1}]
                    {:max-nesting 2})]
      (is (= 1 (count findings))))
    ;; nesting 3 with max 5 (default) should not trigger
    (is (= [] (det/detect-complexity
               [{:name "fn1" :ns "ns1" :file "a.clj" :line 1
                 :nesting-depth 3 :let-bindings 1 :cond-branches 1}])))))

(deftest detect-complexity-nil-metrics-test
  (testing "nil metric values are tolerated (no finding)"
    (is (= [] (det/detect-complexity
               [{:name "fn1" :ns "ns1" :file "a.clj" :line 1
                 :nesting-depth nil :let-bindings nil :cond-branches nil}])))))

(deftest detect-complexity-multiple-forms-test
  (testing "multiple form entries processed"
    (let [findings (det/detect-complexity
                    [{:name "ok" :ns "ns1" :file "a.clj" :line 1
                      :nesting-depth 2 :let-bindings 3 :cond-branches 2}
                     {:name "bad" :ns "ns1" :file "a.clj" :line 10
                      :nesting-depth 9 :let-bindings 3 :cond-branches 2}])]
      (is (= 1 (count findings)))
      (is (re-find #"bad" (:message (first findings)))))))

;; =============================================================================
;; detect-big-files
;; =============================================================================

(deftest detect-big-files-empty-test
  (testing "empty input produces no findings"
    (is (= [] (det/detect-big-files {})))))

(deftest detect-big-files-below-threshold-test
  (testing "files within limits produce no findings"
    (is (= [] (det/detect-big-files
               {"src/a.clj" {:fns 10 :max-row 200 :ns 'my.ns :public 5}})))))

(deftest detect-big-files-loc-exceeded-test
  (testing "file exceeding LOC threshold"
    (let [findings (det/detect-big-files
                    {"src/big.clj" {:fns 5 :max-row 500 :ns 'my.ns :public 3}})]
      (is (= 1 (count findings)))
      (is (valid-finding? (first findings)))
      (is (= :smell (:category (first findings))))
      (is (= :warning (:severity (first findings))))
      (is (= "loc" (get-in (first findings) [:metric :name])))
      (is (= 500 (get-in (first findings) [:metric :value]))))))

(deftest detect-big-files-forms-exceeded-test
  (testing "file exceeding form count threshold"
    (let [findings (det/detect-big-files
                    {"src/many.clj" {:fns 25 :max-row 100 :ns 'my.ns :public 10}})]
      (is (= 1 (count findings)))
      (is (= "form-count" (get-in (first findings) [:metric :name])))
      (is (= 25 (get-in (first findings) [:metric :value]))))))

(deftest detect-big-files-both-exceeded-test
  (testing "file exceeding both thresholds produces 2 findings"
    (let [findings (det/detect-big-files
                    {"src/god.clj" {:fns 30 :max-row 500 :ns 'my.ns :public 20}})]
      (is (= 2 (count findings)))
      (is (every? valid-finding? findings))
      (is (= #{:smell} (set (finding-categories findings))))
      (is (= #{"loc" "form-count"}
             (set (map #(get-in % [:metric :name]) findings)))))))

(deftest detect-big-files-custom-thresholds-test
  (testing "custom thresholds override defaults"
    ;; max-loc 100 — 150 LOC should trigger
    (let [findings (det/detect-big-files
                    {"src/a.clj" {:fns 5 :max-row 150 :ns 'my.ns :public 3}}
                    {:max-loc 100})]
      (is (= 1 (count findings))))
    ;; max-forms 5 — 8 forms should trigger
    (let [findings (det/detect-big-files
                    {"src/b.clj" {:fns 8 :max-row 50 :ns 'my.ns :public 3}}
                    {:max-forms 5})]
      (is (= 1 (count findings))))))

(deftest detect-big-files-location-shape-test
  (testing "location has correct file and line 1"
    (let [findings (det/detect-big-files
                    {"src/big.clj" {:fns 5 :max-row 500 :ns 'my.ns :public 3}})]
      (is (= "src/big.clj" (get-in (first findings) [:location :file])))
      (is (= 1 (get-in (first findings) [:location :line]))))))

;; =============================================================================
;; detect-fan-anomalies
;; =============================================================================

(deftest detect-fan-anomalies-empty-test
  (testing "empty classified input"
    (is (= [] (det/detect-fan-anomalies {:hotspots [] :hubs [] :complex []})))))

(deftest detect-fan-anomalies-hotspot-test
  (testing "hotspot produces :error severity :coupling finding"
    (let [findings (det/detect-fan-anomalies
                    {:hotspots [{:key "ns:my.ns/hot-fn" :fan-in 10 :fan-out 8}]
                     :hubs [] :complex []})]
      (is (= 1 (count findings)))
      (is (valid-finding? (first findings)))
      (is (= :coupling (:category (first findings))))
      (is (= :error (:severity (first findings))))
      (is (= "hot-fn" (get-in (first findings) [:location :fn])))
      (is (= "my.ns" (get-in (first findings) [:location :ns])))
      (is (= 18 (get-in (first findings) [:metric :value])))
      (is (= "fan-in+fan-out" (get-in (first findings) [:metric :name]))))))

(deftest detect-fan-anomalies-hub-test
  (testing "hub produces :warning"
    (let [findings (det/detect-fan-anomalies
                    {:hotspots [] :hubs [{:key "ns:my.ns/hub-fn" :fan-in 12 :fan-out 2}]
                     :complex []})]
      (is (= 1 (count findings)))
      (is (= :warning (:severity (first findings))))
      (is (= "fan-in" (get-in (first findings) [:metric :name])))
      (is (= 12 (get-in (first findings) [:metric :value]))))))

(deftest detect-fan-anomalies-complex-test
  (testing "complex produces :warning with fan-out metric"
    (let [findings (det/detect-fan-anomalies
                    {:hotspots [] :hubs []
                     :complex [{:key "ns:core.util/complex-fn" :fan-in 2 :fan-out 15}]})]
      (is (= 1 (count findings)))
      (is (= :warning (:severity (first findings))))
      (is (= "fan-out" (get-in (first findings) [:metric :name])))
      (is (= 15 (get-in (first findings) [:metric :value])))
      (is (= "core.util" (get-in (first findings) [:location :ns])))
      (is (= "complex-fn" (get-in (first findings) [:location :fn]))))))

(deftest detect-fan-anomalies-mixed-test
  (testing "all three types combined"
    (let [findings (det/detect-fan-anomalies
                    {:hotspots [{:key "ns:a/h" :fan-in 10 :fan-out 10}]
                     :hubs [{:key "ns:b/hub1" :fan-in 8 :fan-out 1}
                            {:key "ns:b/hub2" :fan-in 9 :fan-out 1}]
                     :complex [{:key "ns:c/cpx" :fan-in 1 :fan-out 12}]})]
      (is (= 4 (count findings)))
      (is (every? valid-finding? findings))
      (is (= [:error :warning :warning :warning] (finding-severities findings))))))

(deftest detect-fan-anomalies-key-parsing-test
  (testing "key without ns: prefix"
    (let [findings (det/detect-fan-anomalies
                    {:hotspots [{:key "my.ns/fn-name" :fan-in 10 :fan-out 10}]
                     :hubs [] :complex []})]
      (is (= "my.ns" (get-in (first findings) [:location :ns])))
      (is (= "fn-name" (get-in (first findings) [:location :fn])))))

  (testing "key without slash (no fn part)"
    (let [findings (det/detect-fan-anomalies
                    {:hotspots [{:key "ns:just-a-name" :fan-in 10 :fan-out 10}]
                     :hubs [] :complex []})]
      (is (= "just-a-name" (get-in (first findings) [:location :fn]))))))

;; =============================================================================
;; detect-dead-code
;; =============================================================================

(deftest detect-dead-code-empty-test
  (testing "no dead vars"
    (is (= [] (det/detect-dead-code {:dead-vars [] :dead-count 0})))))

(deftest detect-dead-code-single-test
  (testing "single dead var"
    (let [findings (det/detect-dead-code
                    {:dead-vars [{:ns 'my.ns :name 'unused-fn :file "src/my/ns.clj" :row 42}]
                     :dead-count 1})]
      (is (= 1 (count findings)))
      (is (valid-finding? (first findings)))
      (is (= :dead-code (:category (first findings))))
      (is (= :info (:severity (first findings))))
      (is (= "src/my/ns.clj" (get-in (first findings) [:location :file])))
      (is (= 42 (get-in (first findings) [:location :line])))
      (is (= "unused-fn" (get-in (first findings) [:location :fn])))
      (is (= "my.ns" (get-in (first findings) [:location :ns])))
      (is (re-find #"unused public var" (:message (first findings)))))))

(deftest detect-dead-code-multiple-test
  (testing "multiple dead vars"
    (let [findings (det/detect-dead-code
                    {:dead-vars [{:ns 'a.b :name 'x :file "a.clj" :row 1}
                                 {:ns 'c.d :name 'y :file "c.clj" :row 5}
                                 {:ns 'e.f :name 'z :file "e.clj" :row 10}]
                     :dead-count 3})]
      (is (= 3 (count findings)))
      (is (every? valid-finding? findings))
      (is (every? #(= :dead-code (:category %)) findings))
      (is (every? #(= :info (:severity %)) findings)))))

(deftest detect-dead-code-no-metric-test
  (testing "dead code findings have no :metric key"
    (let [findings (det/detect-dead-code
                    {:dead-vars [{:ns 'x :name 'y :file "x.clj" :row 1}]
                     :dead-count 1})]
      (is (nil? (:metric (first findings)))))))

;; =============================================================================
;; detect-lint-issues
;; =============================================================================

(deftest detect-lint-issues-empty-test
  (testing "empty input"
    (is (= [] (det/detect-lint-issues [])))))

(deftest detect-lint-issues-filters-info-test
  (testing "info-level findings are filtered out"
    (is (= [] (det/detect-lint-issues
               [{:type "unused-binding" :message "unused x"
                 :filename "a.clj" :row 1 :col 5 :level :info}])))))

(deftest detect-lint-issues-error-test
  (testing "error level maps to :error severity"
    (let [findings (det/detect-lint-issues
                    [{:type "unresolved-symbol" :message "unresolved sym foo"
                      :filename "src/my/ns.clj" :row 10 :col 3 :level :error}])]
      (is (= 1 (count findings)))
      (is (valid-finding? (first findings)))
      (is (= :lint (:category (first findings))))
      (is (= :error (:severity (first findings))))
      (is (= "src/my/ns.clj" (get-in (first findings) [:location :file])))
      (is (= 10 (get-in (first findings) [:location :line]))))))

(deftest detect-lint-issues-warning-test
  (testing "warning level maps to :warning severity"
    (let [findings (det/detect-lint-issues
                    [{:type "unused-binding" :message "unused x"
                      :filename "a.clj" :row 5 :col 1 :level :warning}])]
      (is (= 1 (count findings)))
      (is (= :warning (:severity (first findings)))))))

(deftest detect-lint-issues-string-levels-test
  (testing "string level values (\"error\" \"warning\") also accepted"
    (let [findings (det/detect-lint-issues
                    [{:type "x" :message "err" :filename "a.clj" :row 1 :col 1 :level "error"}
                     {:type "y" :message "warn" :filename "b.clj" :row 2 :col 1 :level "warning"}
                     {:type "z" :message "inf" :filename "c.clj" :row 3 :col 1 :level "info"}])]
      (is (= 2 (count findings)))
      (is (= :error (:severity (first findings))))
      (is (= :warning (:severity (second findings)))))))

(deftest detect-lint-issues-message-format-test
  (testing "message includes filename:row and original message"
    (let [findings (det/detect-lint-issues
                    [{:type "x" :message "bad thing"
                      :filename "src/deep/path/file.clj" :row 42 :col 1 :level :error}])]
      (is (re-find #"file\.clj:42" (:message (first findings))))
      (is (re-find #"bad thing" (:message (first findings)))))))

;; =============================================================================
;; detect-cycles
;; =============================================================================

(deftest detect-cycles-empty-test
  (testing "no cycles"
    (is (= [] (det/detect-cycles {:cycles [] :cycle-edges []})))))

(deftest detect-cycles-single-test
  (testing "single cycle with 2 namespaces"
    (let [findings (det/detect-cycles
                    {:cycles [#{'my.ns.a 'my.ns.b}]
                     :cycle-edges []})]
      (is (= 1 (count findings)))
      (is (valid-finding? (first findings)))
      (is (= :cycle (:category (first findings))))
      (is (= :error (:severity (first findings))))
      (is (= 2 (get-in (first findings) [:metric :value])))
      (is (= 1 (get-in (first findings) [:metric :threshold])))
      (is (re-find #"circular dependency" (:message (first findings)))))))

(deftest detect-cycles-display-truncation-test
  (testing "cycles with >3 namespaces show +N more"
    (let [findings (det/detect-cycles
                    {:cycles [#{'a 'b 'c 'd 'e}]
                     :cycle-edges []})]
      (is (re-find #"\+\(2 more\)" (:message (first findings))))
      (is (= 5 (get-in (first findings) [:metric :value])))))

  (testing "cycles with exactly 3 namespaces show all"
    (let [findings (det/detect-cycles
                    {:cycles [#{'ns.a 'ns.b 'ns.c}]
                     :cycle-edges []})]
      (is (not (re-find #"more" (:message (first findings))))))))

(deftest detect-cycles-multiple-test
  (testing "multiple cycles produce multiple findings"
    (let [findings (det/detect-cycles
                    {:cycles [#{'a 'b} #{'c 'd 'e}]
                     :cycle-edges []})]
      (is (= 2 (count findings)))
      (is (every? valid-finding? findings))
      (is (every? #(= :cycle (:category %)) findings)))))

(deftest detect-cycles-location-ns-test
  (testing "location :ns is first sorted namespace"
    (let [findings (det/detect-cycles
                    {:cycles [#{'z.ns 'a.ns}]
                     :cycle-edges []})]
      (is (= "a.ns" (get-in (first findings) [:location :ns]))))))

;; =============================================================================
;; detect-layering-violations
;; =============================================================================

(deftest detect-layering-violations-empty-test
  (testing "no violations"
    (is (= [] (det/detect-layering-violations
               {:violations [] :conformant? true})))))

(deftest detect-layering-violations-single-test
  (testing "single violation"
    (let [findings (det/detect-layering-violations
                    {:violations [{:rule "tools->core"
                                   :from 'my.tools.handler
                                   :to 'my.core.domain}]
                     :conformant? false})]
      (is (= 1 (count findings)))
      (is (valid-finding? (first findings)))
      (is (= :layering (:category (first findings))))
      (is (= :error (:severity (first findings))))
      (is (= "my.tools.handler" (get-in (first findings) [:location :ns])))
      (is (re-find #"tools->core" (:message (first findings))))
      (is (re-find #"my\.tools\.handler" (:message (first findings))))
      (is (re-find #"my\.core\.domain" (:message (first findings)))))))

(deftest detect-layering-violations-multiple-test
  (testing "multiple violations"
    (let [findings (det/detect-layering-violations
                    {:violations [{:rule "a->b" :from 'ns.a :to 'ns.b}
                                  {:rule "c->d" :from 'ns.c :to 'ns.d}]
                     :conformant? false})]
      (is (= 2 (count findings)))
      (is (every? valid-finding? findings))
      (is (every? #(= :error (:severity %)) findings)))))

(deftest detect-layering-violations-no-metric-test
  (testing "layering findings have no :metric"
    (let [findings (det/detect-layering-violations
                    {:violations [{:rule "r" :from 'a :to 'b}]
                     :conformant? false})]
      (is (nil? (:metric (first findings)))))))

;; =============================================================================
;; detect-unmarked-impurity
;; =============================================================================

(deftest detect-unmarked-impurity-empty-test
  (testing "empty purity map"
    (is (= [] (det/detect-unmarked-impurity {})))))

(deftest detect-unmarked-impurity-pure-functions-test
  (testing "pure functions produce no findings"
    (is (= [] (det/detect-unmarked-impurity
               {"ns:my.ns/pure-fn" {:purity :pure :reason nil}})))))

(deftest detect-unmarked-impurity-bang-suffix-test
  (testing "impure functions with ! suffix produce no findings"
    (is (= [] (det/detect-unmarked-impurity
               {"ns:my.ns/save!" {:purity :impure :reason "IO"}})))))

(deftest detect-unmarked-impurity-unmarked-test
  (testing "impure function without ! suffix triggers finding"
    (let [findings (det/detect-unmarked-impurity
                    {"ns:my.ns/save-data" {:purity :impure :reason "disk IO"}})]
      (is (= 1 (count findings)))
      (is (valid-finding? (first findings)))
      (is (= :impurity (:category (first findings))))
      (is (= :info (:severity (first findings))))
      (is (= "my.ns" (get-in (first findings) [:location :ns])))
      (is (= "save-data" (get-in (first findings) [:location :fn])))
      (is (re-find #"impure but no ! suffix" (:message (first findings))))
      (is (re-find #"disk IO" (:message (first findings)))))))

(deftest detect-unmarked-impurity-no-reason-test
  (testing "impure without reason still produces finding"
    (let [findings (det/detect-unmarked-impurity
                    {"ns:my.ns/do-thing" {:purity :impure :reason nil}})]
      (is (= 1 (count findings)))
      (is (not (re-find #"null" (:message (first findings))))))))

(deftest detect-unmarked-impurity-mixed-test
  (testing "mix of pure, impure-bang, impure-no-bang"
    (let [findings (det/detect-unmarked-impurity
                    {"ns:a/pure-fn"     {:purity :pure :reason nil}
                     "ns:a/save!"       {:purity :impure :reason "IO"}
                     "ns:a/fetch-data"  {:purity :impure :reason "HTTP"}
                     "ns:a/write-log"   {:purity :impure :reason "file"}})]
      (is (= 2 (count findings)))
      (is (every? valid-finding? findings))
      (is (every? #(= :impurity (:category %)) findings)))))

;; =============================================================================
;; detect-god-namespaces
;; =============================================================================

(deftest detect-god-namespaces-empty-test
  (testing "empty input"
    (is (= [] (det/detect-god-namespaces [])))))

(deftest detect-god-namespaces-below-threshold-test
  (testing "namespaces at or below threshold"
    (is (= [] (det/detect-god-namespaces
               [{:ns "my.ns" :var-count 30 :fan-in 5 :fan-out 3 :purity-ratio 0.9}])))))

(deftest detect-god-namespaces-above-threshold-test
  (testing "namespace exceeding default threshold (30)"
    (let [findings (det/detect-god-namespaces
                    [{:ns "my.god.ns" :var-count 45 :fan-in 10 :fan-out 20 :purity-ratio 0.5}])]
      (is (= 1 (count findings)))
      (is (valid-finding? (first findings)))
      (is (= :god-ns (:category (first findings))))
      (is (= :warning (:severity (first findings))))
      (is (= "my.god.ns" (get-in (first findings) [:location :ns])))
      (is (= 45 (get-in (first findings) [:metric :value])))
      (is (= 30 (get-in (first findings) [:metric :threshold])))
      (is (re-find #"45 public vars" (:message (first findings)))))))

(deftest detect-god-namespaces-custom-threshold-test
  (testing "custom max-public-vars"
    ;; var-count 15 with max 10 should trigger
    (let [findings (det/detect-god-namespaces
                    [{:ns "small.ns" :var-count 15 :fan-in 2 :fan-out 2 :purity-ratio 1.0}]
                    {:max-public-vars 10})]
      (is (= 1 (count findings)))
      (is (= 10 (get-in (first findings) [:metric :threshold]))))
    ;; var-count 15 with default 30 should not trigger
    (is (= [] (det/detect-god-namespaces
               [{:ns "small.ns" :var-count 15 :fan-in 2 :fan-out 2 :purity-ratio 1.0}])))))

(deftest detect-god-namespaces-multiple-test
  (testing "only god namespaces appear in results"
    (let [findings (det/detect-god-namespaces
                    [{:ns "ok.ns" :var-count 10 :fan-in 2 :fan-out 2 :purity-ratio 1.0}
                     {:ns "god1" :var-count 50 :fan-in 5 :fan-out 5 :purity-ratio 0.5}
                     {:ns "god2" :var-count 40 :fan-in 3 :fan-out 8 :purity-ratio 0.6}])]
      (is (= 2 (count findings)))
      (is (every? valid-finding? findings))
      (is (= #{"god1" "god2"}
             (set (map #(get-in % [:location :ns]) findings)))))))
