(ns hive-knowledge.agent.multi-batch-contract-test
  "Schema-driven facets for `agent.multi-batch`: $ref parsing and
   resolution, dependency validation, cycle detection and wave assignment."
  (:require [clojure.string :as str]
            [hive-knowledge.agent.multi-batch :as mb]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]))

(def ^:private RefString
  [:or [:enum "$ref:a" "$ref:a.data.id" "$ref:b.success" "not-a-ref" "$ref:"]
   [:string {:gen/max 12}]])

(hst/deftrifecta-from-schema parse-ref-law
  hive-knowledge.agent.multi-batch/parse-ref
  {:in          RefString
   :out         [:maybe mb/ParsedRef]
   ;; nil for a non-ref; otherwise op-id and path re-join to the body
   :rel         (fn [s out]
                  (if (str/starts-with? s "$ref:")
                    (= (subs s 5) (str/join "." (cons (:op-id out) (:path out))))
                    (nil? out)))
   :golden-path "test/golden/agent/multi-batch-parse-ref.edn"
   :num-tests   200})

(def ^:private Results {"a" {:data {:id "A1"} :success true} "b" {:success false}})

(def ^:private ResultsIn
  ;; the map literal goes after an empty property map, or malli reads it as
  ;; the :='s properties
  [:= {} Results])

(hst/deftrifecta-from-schema resolve-refs-in-value-law
  hive-knowledge.agent.multi-batch/resolve-refs-in-value
  {:in          [:cat [:or [:enum "$ref:a.data.id" "$ref:b.success" "$ref:zz" "$ref:a" "plain"]
                       [:vector [:enum "$ref:a.data.id" "x"]]
                       [:map-of [:enum :k] [:enum "$ref:b.success" 1]]]
                 ResultsIn]
   :out         :any
   :rel         (fn [[v results] out]
                  (letfn [(res [x] (if-let [{:keys [op-id path]} (mb/parse-ref x)]
                                     (if (contains? results op-id)
                                       (get-in (results op-id) (map keyword path))
                                       x)
                                     x))]
                    (= out (cond (string? v) (res v)
                                 (map? v) (update-vals v res)
                                 :else (mapv res v)))))
   ;; :out is :any: there is no schema-derived mutant to run
   :mutation    false
   :golden-path "test/golden/agent/multi-batch-resolve-refs.edn"
   :num-tests   200})

(def ^:private OpsIn
  ;; ids drawn from a small set, deps from the same set, so cycles and
  ;; missing deps both occur
  [:vector {:gen/max 4}
   [:map [:id [:enum "a" "b" "c" "d"]]
    [:depends_on [:vector {:gen/max 2} [:enum "a" "b" "c"]]]
    [:from {:optional true} [:enum "$ref:a.data.id" "$ref:c" "x"]]]])

(defn- distinct-ids [ops] (vec (vals (into {} (map (juxt :id identity)) ops))))

(hst/deftrifecta-from-schema validate-ref-deps-law
  hive-knowledge.agent.multi-batch/validate-ref-deps
  {:in          OpsIn
   :out         [:vector :string]
   ;; one error per $ref op-id not in depends_on
   :rel         (fn [ops out]
                  (= (count out)
                     (reduce + (map (fn [{:keys [from depends_on]}]
                                      (if-let [{:keys [op-id]} (mb/parse-ref from)]
                                        (if (some #{op-id} depends_on) 0 1)
                                        0))
                                    ops))))
   :golden-path "test/golden/agent/multi-batch-validate-ref-deps.edn"
   :num-tests   200})

(hst/deftrifecta-from-schema assign-waves-law
  hive-knowledge.agent.multi-batch/assign-waves
  {:in          [:and OpsIn [:fn {:gen/fmap distinct-ids} #(apply distinct? nil (map :id %))]]
   :out         [:vector [:map [:wave pos-int?]]]
   ;; every op placed is after each of its deps that was also placed, and
   ;; acyclic batches place every op
   :rel         (fn [ops out]
                  (let [wave (into {} (map (juxt :id :wave)) out)]
                    (and (every? (fn [{:keys [id depends_on]}]
                                   (every? #(or (not (wave %)) (< (wave %) (wave id)))
                                           (when (wave id) depends_on)))
                                 ops)
                         (or (seq (mb/detect-cycles ops))
                             (some #(not-any? #{(:id %)} (map :id ops)) (mapcat :depends_on ops))
                             (= (count out) (count ops))))))
   :golden-path "test/golden/agent/multi-batch-assign-waves.edn"
   :num-tests   200})

(deftest-golden multi-batch-golden
  "test/golden/agent/multi-batch.edn"
  {:ref?            (mapv mb/ref? ["$ref:a" "a" nil 3])
   :resolve-ref     [(mb/resolve-ref {:op-id "a" :path ["data" "id"]} Results)
                     (mb/resolve-ref {:op-id "a" :path []} Results)
                     (keyword (name (mb/resolve-ref {:op-id "zz" :path []} Results)))]
   :extract         [(mb/extract-result-data nil)
                     (mb/extract-result-data {:content [{:type "text" :text "{\"id\":\"x\"}"}]})
                     (mb/extract-result-data {:type "text" :text "{\"ok\":true}"})
                     (mb/extract-result-data {:type "text" :text "not json"})
                     (mb/extract-result-data {:already :data})]
   :resolve-op-refs (mb/resolve-op-refs {:id "b" :from "$ref:a.data.id" :content "$ref:a.data.id"
                                         :depends_on ["a"]} Results)
   :collect         (vec (sort (mb/collect-ref-op-ids {:id "c" :from "$ref:a" :to ["$ref:b.x"]
                                                       :content "$ref:z"})))
   :cycles          [(mb/detect-cycles [{:id "a" :depends_on ["b"]} {:id "b" :depends_on ["a"]}])
                     (mb/detect-cycles [{:id "a"} {:id "b" :depends_on ["a"]}])]
   :waves           (mapv (juxt :id :wave) (mb/assign-waves [{:id "a"} {:id "b" :depends_on ["a"]}
                                                             {:id "c"} {:id "d" :depends_on ["b" "c"]}]))
   :execute         [(mb/execute-wave [] inc) (mb/execute-wave [1] inc)
                     (vec (sort (mb/execute-wave [1 2 3] inc)))]})
