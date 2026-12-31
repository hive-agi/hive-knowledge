(ns hive-knowledge.basic-tools.overload-test
  "Unit tests for overload handlers — smart fallback, basic fallback, error paths.

   Strategy: with-redefs for public smart/* functions, alter-var-root on
   overload's private try-resolve to control basic-* fallback chain."
  (:require [clojure.java.shell]   ;; pre-load for smart.clj (uses sh without require)
            [clojure.test :refer [deftest testing is]]
            [hive-knowledge.basic-tools.overload :as overload]
            [hive-knowledge.basic-tools.smart :as smart]))

;; =============================================================================
;; Test Helpers — mock basic-* fallback via private try-resolve override
;; =============================================================================

(def ^:private overload-try-resolve
  "Var reference to overload's private try-resolve for mocking basic fallbacks."
  #'hive-knowledge.basic-tools.overload/try-resolve)

(defn- with-basic-resolve
  "Temporarily override overload/try-resolve so basic-* functions return
   controlled values.  resolve-map: {qualified-sym -> value-to-return}."
  [resolve-map f]
  (let [orig @overload-try-resolve]
    (alter-var-root overload-try-resolve
                    (constantly (fn [sym] (get resolve-map sym))))
    (try (f)
         (finally
           (alter-var-root overload-try-resolve (constantly orig))))))

(defn- basic-ok-resolve
  "Build a resolve-map wiring basic-tools-mcp mock fns + hive-dsl.result/ok?.
   mock-fn-map keys: :read-file, :grep-files, :glob-files (each fn [params]->result)."
  [mock-fn-map]
  (let [ok? (fn [r] (contains? r :ok))]
    (cond-> {'hive-dsl.result/ok? ok?}
      (:read-file mock-fn-map)
      (assoc 'basic-tools-mcp.file-core/read-file (:read-file mock-fn-map))
      (:grep-files mock-fn-map)
      (assoc 'basic-tools-mcp.file-core/grep-files (:grep-files mock-fn-map))
      (:glob-files mock-fn-map)
      (assoc 'basic-tools-mcp.file-core/glob-files (:glob-files mock-fn-map)))))

;; Private fn access for normalize-params
(def ^:private normalize #'hive-knowledge.basic-tools.overload/normalize-params)

;; =============================================================================
;; normalize-params
;; =============================================================================

(deftest normalize-params-test
  (testing "converts string keys to keywords"
    (is (= {:path "/foo" :limit 100}
           (normalize {"path" "/foo" "limit" 100}))))

  (testing "preserves existing keyword keys"
    (is (= {:path "/foo"} (normalize {:path "/foo"}))))

  (testing "handles mixed string and keyword keys"
    (is (= {:path "/foo" :limit 10}
           (normalize {"path" "/foo" :limit 10}))))

  (testing "handles empty map"
    (is (= {} (normalize {})))))

;; =============================================================================
;; handle-read-file
;; =============================================================================

(deftest handle-read-file-smart-success-test
  (testing "smart read succeeds → returns text-content with enriched result"
    (with-redefs [smart/smart-read-file (fn [_] "enriched file content")]
      (let [result (overload/handle-read-file {"path" "/test/file.clj"})]
        (is (map? result))
        (is (nil? (:isError result)))
        (is (= 1 (count (:content result))))
        (is (= "text" (-> result :content first :type)))
        (is (= "enriched file content" (-> result :content first :text)))))))

(deftest handle-read-file-smart-fail-basic-fallback-test
  (testing "smart throws → falls back to basic → text-content"
    (with-redefs [smart/smart-read-file (fn [_] (throw (Exception. "smart broke")))]
      (with-basic-resolve
        (basic-ok-resolve {:read-file (fn [_] {:ok "basic file content"})})
        #(let [result (overload/handle-read-file {"path" "/test/file.clj"})]
           (is (nil? (:isError result)))
           (is (= "basic file content" (-> result :content first :text))))))))

(deftest handle-read-file-both-fail-test
  (testing "smart throws + basic returns nil → error-content"
    (with-redefs [smart/smart-read-file (fn [_] (throw (Exception. "smart broke")))]
      ;; No basic mock → try-resolve returns nil → basic-read-file returns nil
      (let [result (overload/handle-read-file {"path" "/test/file.clj"})]
        (is (true? (:isError result)))
        (is (re-find #"read_file failed" (-> result :content first :text)))))))

(deftest handle-read-file-smart-blank-fallback-test
  (testing "smart returns blank string → falls back to basic"
    (with-redefs [smart/smart-read-file (fn [_] "")]
      (with-basic-resolve
        (basic-ok-resolve {:read-file (fn [_] {:ok "basic from blank"})})
        #(let [result (overload/handle-read-file {"path" "/test/file.clj"})]
           (is (nil? (:isError result)))
           (is (= "basic from blank" (-> result :content first :text)))))))

  (testing "smart returns blank + no basic → error with file path"
    (with-redefs [smart/smart-read-file (fn [_] "")]
      (let [result (overload/handle-read-file {"path" "/test/missing.clj"})]
        (is (true? (:isError result)))
        (is (re-find #"/test/missing.clj" (-> result :content first :text)))))))

(deftest handle-read-file-normalizes-string-keys-test
  (testing "string keys in params are normalized before reaching smart"
    (let [captured (atom nil)]
      (with-redefs [smart/smart-read-file (fn [params]
                                            (reset! captured params)
                                            "ok")]
        (overload/handle-read-file {"path" "/x.clj" "offset" 5})
        (is (= :path (first (keys @captured))))
        (is (contains? @captured :offset))))))

;; =============================================================================
;; handle-grep
;; =============================================================================

(deftest handle-grep-enrichment-success-test
  (testing "basic grep + enrichment succeed → enriched text-content"
    (with-basic-resolve
      (basic-ok-resolve {:grep-files (fn [_] {:ok "src/foo.clj:10:defn bar"})})
      #(with-redefs [smart/parse-grep-file-paths (fn [_] ["src/foo.clj"])
                     smart/enrich-grep-results   (fn [_] "src/foo.clj:10:defn bar\n=== ENRICHED ===")]
         (let [result (overload/handle-grep {"pattern" "bar"})]
           (is (nil? (:isError result)))
           (is (re-find #"ENRICHED" (-> result :content first :text))))))))

(deftest handle-grep-enrichment-fallback-test
  (testing "basic grep works + enrichment throws → returns basic output unchanged"
    (with-basic-resolve
      (basic-ok-resolve {:grep-files (fn [_] {:ok "src/foo.clj:10:defn bar"})})
      #(with-redefs [smart/parse-grep-file-paths (fn [_] ["src/foo.clj"])
                     smart/enrich-grep-results   (fn [_] (throw (Exception. "enrich broke")))]
         (let [result (overload/handle-grep {"pattern" "bar"})]
           (is (nil? (:isError result)))
           (is (= "src/foo.clj:10:defn bar" (-> result :content first :text))))))))

(deftest handle-grep-basic-fails-test
  (testing "basic grep returns nil → error-content with pattern"
    ;; No basic mock → basic-grep-files returns nil
    (let [result (overload/handle-grep {"pattern" "nonexistent"})]
      (is (true? (:isError result)))
      (is (re-find #"grep failed for pattern" (-> result :content first :text)))
      (is (re-find #"nonexistent" (-> result :content first :text))))))

;; =============================================================================
;; handle-glob-files
;; =============================================================================

(deftest handle-glob-files-enrichment-success-test
  (testing "basic glob + enrichment succeed → enriched text-content"
    (with-basic-resolve
      (basic-ok-resolve {:glob-files (fn [_] {:ok "src/foo.clj\nsrc/bar.clj"})})
      #(with-redefs [smart/enrich-glob-results (fn [_] "src/foo.clj\nsrc/bar.clj\n=== METADATA ===")]
         (let [result (overload/handle-glob-files {"pattern" "**/*.clj"})]
           (is (nil? (:isError result)))
           (is (re-find #"METADATA" (-> result :content first :text))))))))

(deftest handle-glob-files-enrichment-fallback-test
  (testing "basic glob works + enrichment throws → returns basic output"
    (with-basic-resolve
      (basic-ok-resolve {:glob-files (fn [_] {:ok "src/foo.clj\nsrc/bar.clj"})})
      #(with-redefs [smart/enrich-glob-results (fn [_] (throw (Exception. "enrich broke")))]
         (let [result (overload/handle-glob-files {"pattern" "**/*.clj"})]
           (is (nil? (:isError result)))
           (is (= "src/foo.clj\nsrc/bar.clj" (-> result :content first :text))))))))

(deftest handle-glob-files-basic-fails-test
  (testing "basic glob returns nil → error-content with pattern"
    ;; No basic mock → basic-glob-files returns nil
    (let [result (overload/handle-glob-files {"pattern" "**/*.nope"})]
      (is (true? (:isError result)))
      (is (re-find #"No matches for pattern" (-> result :content first :text))))))

;; =============================================================================
;; tool-defs structure validation
;; =============================================================================

(deftest tool-defs-count-and-names-test
  (testing "exactly 5 tool definitions"
    (is (= 5 (count overload/tool-defs))))

  (testing "expected tool names"
    (is (= #{"read_file" "file_write" "edit" "grep" "glob_files"}
           (set (map :name overload/tool-defs))))))

(deftest tool-defs-required-keys-test
  (testing "every tool has :name :description :inputSchema :handler"
    (doseq [tool overload/tool-defs]
      (is (string? (:name tool))        (str "bad :name in " (:name tool)))
      (is (string? (:description tool)) (str "bad :description in " (:name tool)))
      (is (map? (:inputSchema tool))    (str "bad :inputSchema in " (:name tool)))
      (is (fn? (:handler tool))         (str "bad :handler in " (:name tool))))))

(deftest tool-defs-schema-structure-test
  (testing "each inputSchema has type=object, properties map, required vector"
    (doseq [tool overload/tool-defs]
      (let [schema (:inputSchema tool)]
        (is (= "object" (:type schema))  (str (:name tool) " schema type"))
        (is (map? (:properties schema))  (str (:name tool) " properties"))
        (is (vector? (:required schema)) (str (:name tool) " required"))))))

(deftest tool-defs-required-params-test
  (testing "read_file requires [\"path\"]"
    (let [tool (first (filter #(= "read_file" (:name %)) overload/tool-defs))]
      (is (= ["path"] (:required (:inputSchema tool))))))

  (testing "grep requires [\"pattern\"]"
    (let [tool (first (filter #(= "grep" (:name %)) overload/tool-defs))]
      (is (= ["pattern"] (:required (:inputSchema tool))))))

  (testing "glob_files requires [\"pattern\"]"
    (let [tool (first (filter #(= "glob_files" (:name %)) overload/tool-defs))]
      (is (= ["pattern"] (:required (:inputSchema tool)))))))

(deftest tool-defs-handlers-wired-test
  (testing "handlers point to the correct public functions"
    (let [by-name (into {} (map (juxt :name :handler) overload/tool-defs))]
      (is (= overload/handle-read-file  (get by-name "read_file")))
      (is (= overload/handle-grep       (get by-name "grep")))
      (is (= overload/handle-glob-files (get by-name "glob_files"))))))
