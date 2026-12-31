;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.agent.memory-interceptors-test
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.agent.memory-interceptors :as mi]
            [clojure.data.json :as json]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn- excludes-after-before
  "Run the carto-filter :before over `params` and return the resulting
   :exclude_tags."
  [params]
  (-> {:coeffects {:event [:memory/query params]}}
      ((:before (mi/carto-filter-interceptor)))
      (get-in [:coeffects :event 1])
      :exclude_tags))

(defn- before-ctx [params]
  ((:before (mi/carto-filter-interceptor))
   {:coeffects {:event [:memory/query params]}}))

(deftest carto-filter-suppresses-generated-forms
  (testing "an untyped read over-fetches instead of excluding the carto tag"
    (let [ctx (before-ctx {:limit 50})]
      (is (nil? (get-in ctx [:coeffects :event 1 :exclude_tags])))
      (is (= (* 50 mi/over-fetch-factor) (get-in ctx [:coeffects :event 1 :limit])))))

  (testing "a snippet-scoped read excludes the carto tag, string or keyword type"
    (is (= ["carto"] (excludes-after-before {:type "snippet"})))
    (is (= ["carto"] (excludes-after-before {:type :snippet}))))

  (testing "caller-supplied exclusions are preserved, not replaced"
    (is (= ["x" "carto"] (excludes-after-before {:type "snippet" :exclude_tags ["x"]})))
    (is (= ["x"] (excludes-after-before {:exclude_tags ["x"]})))))

(deftest carto-filter-spares-hand-authored-entries
  (testing "a read narrowed to a non-snippet type is left untouched"
    (doseq [t ["axiom" "principle" "convention" "decision" "note" "knowledge" "plan"]]
      (is (nil? (excludes-after-before {:type t :scope "all"}))
          (str "type " t " must not be tag-filtered"))
      (is (nil? (excludes-after-before {:type (keyword t)}))
          (str "type :" t " must not be tag-filtered"))))

  (testing "a caller asking for carto explicitly is left untouched"
    (is (nil? (excludes-after-before {:tags ["carto" "ns:foo"]})))))

(deftest carto-filter-reads-string-keyed-params
  (testing "type and tags are honoured under string keys"
    (is (nil? (excludes-after-before {"type" "axiom"})))
    (is (nil? (excludes-after-before {"tags" ["carto"]})))
    (is (= ["carto"] (excludes-after-before {"type" "snippet"})))
    (is (= (* 7 mi/over-fetch-factor)
           (get-in (before-ctx {"limit" 7}) [:coeffects :event 1 "limit"])))))

(defn- roundtrip
  "Run the full carto-filter (:before then :after) for an untyped read with
   LIMIT whose handler answers ROWS in SHAPE (:query array or :search map).
   Returns the rows the caller finally sees."
  [{:keys [shape limit rows]}]
  (let [icpt (mi/carto-filter-interceptor)
        event (if (= shape :query) :memory/query :memory/search)
        ctx ((:before icpt) {:coeffects {:event [event {:limit limit}]}})
        text (json/write-str (if (= shape :query) rows {:results rows}))
        out ((:after icpt) (assoc-in ctx [:effects :mcp-response] {:type "text" :text text}))
        parsed (json/read-str (get-in out [:effects :mcp-response :text]))]
    (if (= shape :query) parsed (get parsed "results"))))

(def ^:private gen-row
  (gen/let [id gen/nat
            t (gen/elements ["snippet" "axiom" "note" "decision"])]
    {"id" (str "e" id) "type" t}))

(deftrifecta post-filter-drops-snippets-and-truncates
  hive-knowledge.agent.memory-interceptors-test/roundtrip
  {:golden-path "test/golden/agent/carto-filter-post-filter.edn"
   :cases {:query-truncates  {:shape :query :limit 2
                              :rows [{"id" "a" "type" "snippet"} {"id" "b" "type" "axiom"}
                                     {"id" "c" "type" "note"} {"id" "d" "type" "decision"}]}
           :search-truncates {:shape :search :limit 2
                              :rows [{"id" "a" "type" "snippet"} {"id" "b" "type" "axiom"}
                                     {"id" "c" "type" "note"} {"id" "d" "type" "decision"}]}
           :all-snippets     {:shape :query :limit 3
                              :rows [{"id" "a" "type" "snippet"} {"id" "b" "type" "snippet"}]}
           :empty            {:shape :search :limit 1 :rows []}}
   :gen (gen/hash-map :shape (gen/elements [:query :search])
                      :limit (gen/choose 1 6)
                      :rows (gen/vector gen-row 0 20))
   :pred #(and (vector? %) (not-any? (fn [r] (= "snippet" (get r "type"))) %))
   :num-tests 50
   :mutations [["keeps-snippets" (fn [{:keys [rows]}] (vec (cons {"id" "s" "type" "snippet"} rows)))]
               ["not-a-vector" (fn [_] nil)]]
   :assert (fn []
             (let [rows [{"id" "a" "type" "snippet"} {"id" "b" "type" "axiom"}
                         {"id" "c" "type" "note"} {"id" "d" "type" "snippet"}
                         {"id" "e" "type" "decision"}]]
               (doseq [shape [:query :search]]
                 (is (= ["b" "c"] (map #(get % "id") (roundtrip {:shape shape :limit 2 :rows rows})))
                     (str shape " drops snippets then truncates to the caller's limit"))
                 (is (= ["b" "c" "e"] (map #(get % "id") (roundtrip {:shape shape :limit 10 :rows rows})))))))})

(deftest post-filter-is-skipped-when-not-marked
  (testing "a snippet-typed read keeps its snippet rows"
    (let [icpt (mi/carto-filter-interceptor)
          ctx ((:before icpt) {:coeffects {:event [:memory/query {:type "snippet" :limit 2}]}})
          text (json/write-str [{"id" "a" "type" "snippet"}])
          out ((:after icpt) (assoc-in ctx [:effects :mcp-response] {:type "text" :text text}))]
      (is (= text (get-in out [:effects :mcp-response :text])))))
  (testing "error responses and non-JSON text pass through"
    (let [icpt (mi/carto-filter-interceptor)
          ctx ((:before icpt) {:coeffects {:event [:memory/query {:limit 2}]}})]
      (doseq [resp [{:type "text" :text "{\"error\":1}" :isError true}
                    {:type "text" :text "not json"}]]
        (is (= resp (get-in ((:after icpt) (assoc-in ctx [:effects :mcp-response] resp))
                            [:effects :mcp-response])))))))

(deftest drop-snippet-rows-shapes
  (is (= "[{\"type\":\"axiom\"}]" (mi/drop-snippet-rows "[{\"type\":\"snippet\"},{\"type\":\"axiom\"}]" nil)))
  (is (= {"results" [] "count" 1}
         (json/read-str (mi/drop-snippet-rows "{\"results\":[{\"type\":\"snippet\"}],\"count\":1}" 3))))
  (is (nil? (mi/drop-snippet-rows "{\"x\":1}" 3))))
