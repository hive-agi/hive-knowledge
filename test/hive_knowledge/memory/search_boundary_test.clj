(ns hive-knowledge.memory.search-boundary-test
  "Regression fences for compound-tag recall and scoped smart enrichment."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.memory.search-tags :as search-tags]
            [hive-knowledge.memory.smart-search]
            [hive-knowledge.vector.metadata-store :as metadata-store]))

(defn- private-fn [sym]
  (deref (ns-resolve 'hive-knowledge.memory.smart-search sym)))

(deftest natural-language-phrase-produces-compound-tag
  (testing "two-word concept query can hit canonical hyphenated memory tag"
    (let [tags (search-tags/extract-search-tags "Stratified Design")]
      (is (some #{"stratified-design"} tags))
      (is (some #{"stratified"} tags))
      (is (some #{"design"} tags)))))

(deftest scoped-tag-lookups-never-run-unscoped
  (testing "each tag lookup carries one allowed project-id"
    (let [calls (atom [])
          query-tags (private-fn 'query-entries-by-tags)]
      (with-redefs [metadata-store/find-by-tags
                    (fn [_tags & [opts]]
                      (swap! calls conj opts)
                      [(str "id-" (:project-id opts))])]
        (let [result (query-tags ["stratified-design"] #{"hive" "global"})]
          (is (= #{"hive" "global"} (set (map :project-id @calls))))
          (is (every? :project-id @calls))
          (is (= #{"id-hive" "id-global"} (set (keys result)))))))))

(deftest empty-project-scope-performs-no-tag-lookup
  (let [calls (atom 0)
        query-tags (private-fn 'query-entries-by-tags)]
    (with-redefs [metadata-store/find-by-tags
                  (fn [& _] (swap! calls inc) ["leak"])]
      (is (= {} (query-tags ["design"] #{})))
      (is (zero? @calls)))))

(deftest merge-drops-cross-project-and-wrong-type-enrichment
  (let [merge-results (private-fn 'merge-results)
        fetch-var (ns-resolve 'hive-knowledge.memory.smart-search
                              'fetch-entry-preview)
        entries {"good-tag" {:id "good-tag" :type "convention" :project-id "hive"
                              :preview "Stratified Design"}
                 "good-kg" {:id "good-kg" :type "convention" :project-id "hive"
                             :preview "Abstraction barriers"}
                 "wrong-type" {:id "wrong-type" :type "note" :project-id "hive"
                                :preview "Design note"}
                 "foreign" {:id "foreign" :type "convention" :project-id "other"
                             :preview "Foreign design"}}
        run #(merge-results [{:id "vanilla" :type "convention"}]
                            {"good-tag" #{"stratified-design"}
                             "wrong-type" #{"design"}
                             "foreign" #{"design"}}
                            #{"good-kg" "foreign"}
                            10
                            {:type "convention" :project-ids #{"hive"}})
        result (with-redefs-fn {fetch-var #(get entries %)} run)]
    (is (= #{"vanilla" "good-tag" "good-kg"}
           (set (map :id result))))))

(deftest compound-tag-hit-can-displace-filled-vector-tail
  (let [merge-results (private-fn 'merge-results)
        fetch-var (ns-resolve 'hive-knowledge.memory.smart-search
                              'fetch-entry-preview)
        exact {:id "exact" :type "convention" :project-id "hive"
               :preview "Stratified Design"}
        rows (mapv (fn [i] {:id (str "v" i) :type "convention" :distance (* 0.1 i)}) (range 5))
        run #(merge-results rows
                            {"exact" #{"stratified-design"}}
                            #{}
                            5
                            {:type "convention" :project-ids #{"hive"}})
        result (with-redefs-fn {fetch-var (constantly exact)} run)]
    (is (= ["v0" "v1" "v2" "v3" "exact"] (mapv :id result))
        "the weakest row makes room; the better ones keep their places")))

(deftest explicit-scope-all-keeps-unscoped-opt-in
  (let [allowed? (private-fn 'candidate-allowed?)]
    (is (allowed? {:type nil :project-ids nil}
                  {:id "foreign" :type "note" :project-id "other"}))))

(deftest requested-limit-is-an-invariant
  (let [limit-of (private-fn 'requested-limit)]
    (is (= 10 (limit-of {})))
    (is (= 3 (limit-of {:limit 3})))
    (is (= 4 (limit-of {"limit" "4"})))
    (is (= 0 (limit-of {:limit -2})))))
