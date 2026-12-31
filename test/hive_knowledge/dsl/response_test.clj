(ns hive-knowledge.dsl.response-test
  "Facets for the hive-knowledge.dsl.response impl (the :dr/* extension the
   dsl-response-compact delegates call) over its `m/=>` contracts."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.dsl.response :as dr]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]
            [hive-test.mutation :as mut]))

(def ^:private Flat
  [:map-of [:enum :id :content :tags :content-hash :staleness-alpha :x :document :query]
   [:or :nil :int :string [:vector :int] :boolean]])

(defn- sized
  "defspec options for a law here: `n` trials with test.check's size capped at
   30. The default ramp reaches size 200, where one BatchEnvelope draw is ~50k
   nodes and ~900 MB of allocation, which made the staging gate run out of heap
   (run 81672). The laws are per entry and per wave, so 30 entries still state
   them. deftrifecta-from-schema hands :num-tests to tc/defspec unchanged."
  [n]
  {:num-tests n :max-size 30})

(defn- default? [v]
  (or (nil? v) (and (coll? v) (empty? v)) (and (number? v) (zero? v)) (= "" v) (false? v)))

(hst/deftrifecta-from-schema omit-defaults-law
  hive-knowledge.dsl.response/omit-defaults
  {:in [:cat Flat] :out [:maybe :map]
   :rel (fn [[m] out] (= out (into {} (remove (comp default? val)) m)))
   :num-tests (sized 150)})

(hst/deftrifecta-from-schema strip-verbose-law
  hive-knowledge.dsl.response/strip-verbose
  {:in [:cat Flat] :out [:maybe :map]
   :rel (fn [[m] out] (= out (apply dissoc m dr/verbose-fields)))
   :num-tests (sized 150)})

(hst/deftrifecta-from-schema abbreviate-keys-law
  hive-knowledge.dsl.response/abbreviate-keys
  {:in [:cat Flat] :out [:maybe :map]
   :rel (fn [[m] out] (= (set (vals m)) (set (vals out))))
   :num-tests (sized 150)})

(hst/deftrifecta-from-schema minimal-entry-law
  hive-knowledge.dsl.response/minimal-entry
  {:in [:cat dr/EntryIn] :out dr/MinimalEntry
   :rel (fn [[m] out] (and (= (:id m) (:id out))
                           (<= (count (:pv out "")) (max 80 (count (:preview m ""))))))
   :num-tests (sized 200)})

(hst/deftrifecta-from-schema compress-batch-op-law
  hive-knowledge.dsl.response/compress-batch-op
  {:in [:cat [:map [:id :string] [:success :boolean] [:result {:optional true} :string]
              [:error {:optional true} :string]]]
   :out dr/CompressedOp
   :rel (fn [[op] out] (= (contains? out :ok) (not (:success op))))
   :num-tests (sized 150)})

(hst/deftrifecta-from-schema compress-batch-envelope-law
  hive-knowledge.dsl.response/compress-batch-envelope
  {:in [:cat dr/BatchEnvelope] :out :map
   :num-tests (sized 100)})

(defn- same-kind? [in out]
  (cond (map? in) (map? out) (sequential? in) (vector? out) :else (= in out)))

(def ^:private Nested
  ;; :tags is a vector of strings, as on every real entry: minimal-entry calls
  ;; (seq (:tags m)) and throws on a scalar there (facet finding, an earlier bug report).
  [:or :int :string
   [:vector [:map [:id :string] [:content {:optional true} :string]
             [:count {:optional true} :int] [:tags {:optional true} [:vector :string]]]]
   [:map-of [:enum :results :content :document :count] [:or :int :string [:vector :int]]]])

(def ^:private NestedOut
  "What the recursive passes answer for a Nested input: the same kind back,
   map keys possibly stripped or abbreviated."
  [:or :int :string [:vector :map] :map])

(hst/deftrifecta-from-schema compact-response-law
  hive-knowledge.dsl.response/compact-response
  {:in [:cat Nested] :out NestedOut
   :rel (fn [[x] out] (same-kind? x out))
   :mutation false
   :num-tests (sized 100)})

(hst/deftrifecta-from-schema minimal-response-law
  hive-knowledge.dsl.response/minimal-response
  {:in [:cat Nested] :out NestedOut
   :rel (fn [[x] out] (same-kind? x out))
   :mutation false
   :num-tests (sized 100)})

(hst/deftrifecta-from-schema compress-law
  hive-knowledge.dsl.response/compress
  {:in [:cat Nested dr/ModeArg] :out NestedOut
   :rel (fn [[x mode] out] (if (contains? #{nil :full "full"} mode) (= x out) (same-kind? x out)))
   :mutation false
   :num-tests (sized 100)})

(hst/deftrifecta-from-schema compress-mcp-text-law
  hive-knowledge.dsl.response/compress-mcp-text
  {:in [:cat dr/McpItem dr/ModeArg] :out dr/McpItem
   :rel (fn [[item mode] out] (or (not= item out) (= (:type item) (:type out))))
   :num-tests (sized 150)})

(hst/deftrifecta-from-schema compress-content-law
  hive-knowledge.dsl.response/compress-content
  {:in [:cat [:maybe [:vector dr/McpItem]] dr/ModeArg] :out [:maybe [:sequential dr/McpItem]]
   :rel (fn [[c mode] out] (if (contains? #{nil :full "full"} mode) (= c out) (= (count c) (count out))))
   :num-tests (sized 100)})

(deftest-golden compression-surface-golden
  "test/golden/dsl/response-surface.edn"
  (let [entry {:id "e1" :type "note" :content "spreading activation over the KG"
               :tags ["kg"] :content-hash "abc" :access-count 0 :created "2026-11-08"}
        item  {:type "text" :text (json/write-str {:results [entry] :count 1})}]
    {:compact  (dr/compact-response {:results [entry] :count 1 :empty []})
     :minimal  (dr/minimal-response {:results [entry] :count 1})
     :text     (dr/compress-mcp-text item :minimal)
     :envelope (dr/compress-batch-envelope
                {:success true :summary {:total 2 :success 1 :failed 1 :waves 1}
                 :waves {"wave_1" [{:id "a" :success true :result "r"}
                                   {:id "b" :success false :error "boom"}]}})
     :single   (dr/compress-batch-envelope
                {:success true :summary {:total 1 :success 1}
                 :waves {"wave_1" [{:id "a" :success true :result "r"}]}})}))

(deftest unknown-mode-compresses-as-compact
  (is (= (dr/compact-response {:a 1 :content-hash "x"})
         (dr/compress {:a 1 :content-hash "x"} :bogus))))

(mut/deftest-mutations strip-verbose-mutants-are-caught
  hive-knowledge.dsl.response/strip-verbose
  [["identity" identity]
   ["drops everything" (fn [m] (when (map? m) {}))]]
  (fn []
    (testing "verbose keys go, others stay"
      (is (= {:id "x"} (dr/strip-verbose {:id "x" :content-hash "h" :document "d"}))))))
